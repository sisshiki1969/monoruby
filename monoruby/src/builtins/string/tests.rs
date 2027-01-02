use crate::tests::*;

/// Compile-time String folds riding `LinkMode::C` literals: `case`
/// `when` string clauses (now emitted frozen, like Hash-literal
/// keys) and `==`/`!=` against frozen literals / constants go
/// through the frame-free leaf or fold outright; `length`/`size`,
/// `bytesize`, `empty?` and `to_sym` on constant receivers fold to
/// constants. Pins the encoding edge (same bytes, incompatible
/// encoding → unequal) and a String-subclass receiver.
#[test]
fn string_literal_folds() {
    run_test_with_prelude(
        r#"
        acc = []
        strs = ["GET", "POST", "PUT", "zzz"]
        40.times do |i|
          m = strs[i % 4]
          acc << case m
                 when "GET" then 1
                 when "POST" then 2
                 when "PUT" then 3
                 else 0
                 end
          acc << (m == "GET".freeze) << ("POST".freeze == m) << (m != KEYC)
        end
        b = "xy".dup.force_encoding("ASCII-8BIT")
        u = "αβ".dup.force_encoding("ASCII-8BIT")
        40.times do
          acc << ("xy".freeze == b) << ("αβ".freeze == u)
          acc << (MS == MS2) << (MS == "GET".freeze)
        end
        acc << "hello".freeze.size << "αβγ".freeze.length << "αβγ".freeze.bytesize
        acc << "".freeze.empty? << "x".freeze.empty?
        acc << "foo_bar".freeze.to_sym << "a".freeze.intern
        acc << ("a".freeze == "a".freeze) << ("a".freeze == "b".freeze) << ("a".freeze != "b".freeze)
        acc
        "#,
        r#"
        KEYC = "PUT"
        class MyS < String; end
        MS = MyS.new("GET")
        MS2 = MyS.new("GET")
        "#,
    );
}

#[test]
fn utf16_32_inspect_writes_a_unit_that_is_no_character_as_its_bytes() {
    // `rb_str_inspect`: where no character starts, `mbminlen` bytes
    // (or what is left) go out as `\xHH`; a UTF-32 unit is a
    // character when it is negative as a signed value, or a scalar
    // value that is not a surrogate. `dump` carries BINARY where it
    // appends the `force_encoding` call.
    run_test_once(
        r##"
            def e(s, enc) = s.dup.force_encoding(enc)
            u = [e("a\x00b", "UTF-16LE"), e("\x00\xD8a\x00", "UTF-16LE"), e("\x00\xD8", "UTF-16LE"),
                 e("\x00\xDC", "UTF-16LE"), e("\xDC\x00\xD8\x00", "UTF-16BE"), e("\xD8\x00\xDC\x00", "UTF-16BE"),
                 e("a", "UTF-16LE"), e("#\x00\x00\xD8$\x00", "UTF-16LE"), e("\x00#\x00{", "UTF-16BE"),
                 e("\x00\x11\x00\x00a", "UTF-32BE"), e("\xFF\xFF\xFF\xFF", "UTF-32LE"), e("\x80\x00\x00\x61", "UTF-32BE"),
                 e("\x7F\x00\x00\x61", "UTF-32BE"), e("\x00\x00\xD8\x00", "UTF-32BE"), e("\x00\x10\xFF\xFF", "UTF-32BE"),
                 e("\x00\x00\x00a\x00\x00", "UTF-32BE"), "ab日\n".encode("UTF-16LE"), "a日".encode("UTF-32BE"),
                 e("abc", "UTF-7"), "日本abc".encode("ISO-2022-JP")]
            u.map { |s| [s.inspect, s.valid_encoding?, s.length, s.dump, s.dump.encoding.to_s, (s.dump.undump == s), (s.codepoints rescue $!.class)] }
            "##,
    );
}

#[test]
fn utf16_32_strings_are_walked_by_code_unit() {
    // strip by unit (NUL and the ASCII whitespace), awk split on
    // ASCII whitespace units, succ stepping the code point, a
    // one-byte default pad that leaves the receiver's code range,
    // `*` re-classifying a broken receiver's repetition, scrub
    // writing U+FFFD in the receiver's units.
    run_test_once(
        r##"
            def e(s, enc) = s.dup.force_encoding(enc)
            r = ->(&b) { begin; v = b.call; v.is_a?(Array) ? v.map { |x| [x.bytes, x.valid_encoding?] } : [v.bytes, v.valid_encoding?]; rescue => x; [x.class, x.message]; end }
            odd = e("a\x00b", "UTF-16LE"); lone = e("\x00\xD8a\x00", "UTF-16LE")
            [r.() { " a \t\0".encode("UTF-16LE").strip }, r.() { e("\x20\x00a\x00\x00\x00", "UTF-16LE").rstrip },
             r.() { "\0a\0".encode("UTF-16LE").lstrip }, r.() { " a ".encode("UTF-32BE").strip }, r.() { "\0 a \0".encode("UTF-32LE").rstrip },
             r.() { odd.lstrip }, r.() { odd.rstrip }, r.() { odd.strip }, r.() { e("\x00\xD8", "UTF-16LE").lstrip },
             r.() { "a b\tc".encode("UTF-16LE").split }, r.() { "a b c".encode("UTF-16LE").split(" ", 2) },
             r.() { " a b ".encode("UTF-16LE").split(" ", -1) }, r.() { "  ".encode("UTF-16LE").split(" ", -1) },
             r.() { "a b".encode("UTF-32BE").split }, r.() { " a b c ".encode("UTF-16BE").split(" ", 2) },
             r.() { odd.split }, r.() { odd.split("b") }, r.() { "a\u00a0b\u3000c\u0000d".encode("UTF-16LE").split },
             ["ab日", "az", "zz", "a9", "\u00FF", "Zz9", "\uFFFF", "\u{10FFFF}", "1\u0663"].map { |s| [s.encode("UTF-16LE").succ.bytes, s.encode("UTF-32BE").succ.bytes] },
             r.() { odd.succ }, r.() { lone.succ }, r.() { e("\x00\xDCa\x00", "UTF-16LE").succ },
             r.() { "ab日".encode("UTF-16BE").ljust(6) }, r.() { "a日".encode("UTF-32BE").rjust(4) }, r.() { odd.ljust(4) }, r.() { odd.ljust(5) },
             r.() { "ab日".encode("UTF-16BE").ljust(6, " ") }, r.() { "ab".ljust(6, "あ") }, r.() { "a\xFF".ljust(4) }, r.() { "aあ".center(5, "xy") },
             r.() { odd * 2 }, r.() { odd * 3 }, r.() { "a\xFF" * 2 },
             r.() { odd.scrub }, r.() { lone.scrub }, r.() { e("\x00\x11\x00\x00", "UTF-32BE").scrub }, r.() { odd.scrub("?") },
             r.() { odd.scrub { |b| "?" } }, r.() { odd.scrub { |b| "?".encode("UTF-16LE") } }, r.() { odd.scrub { |b| b.bytesize.to_s.encode("UTF-16LE") } },
             r.() { odd.codepoints }, r.() { lone.each_codepoint.to_a }, r.() { odd.squeeze }]
            "##,
    );
}

#[test]
fn a_wide_or_dummy_receiver_meets_cruby_s_gates() {
    // `rb_enc_check` between a UTF-16 / dummy receiver and a UTF-8
    // argument, `rb_str_check_dummy_enc` on the case and strip
    // operations, `rb_must_asciicompat` on the numeric parsers,
    // `mustnot_wchar` on crypt, and the converter looked for
    // before the input is read.
    run_test_once(
        r##"
            def e(s, enc) = s.dup.force_encoding(enc)
            x = ->(&b) { begin; v = b.call; v.is_a?(String) ? [v.bytes, v.encoding.to_s] : v; rescue => err; [err.class, err.message]; end }
            u16 = "ab日".encode("UTF-16LE"); odd = e("a\x00b", "UTF-16LE"); u7 = e("abc", "UTF-7"); iso = "日本abc".encode("ISO-2022-JP")
            [u16, odd, u7, iso].map { |s|
              [x.() { s.start_with?("a") }, x.() { s.end_with?("b") }, x.() { s.delete_prefix("a") }, x.() { s.delete_suffix("b") },
               x.() { s.start_with?(s[0, 1]) }, x.() { s.casecmp?("A") }, x.() { s.casecmp("A") }, x.() { s.casecmp(s) },
               x.() { s.upcase }, x.() { s.downcase(:ascii) }, x.() { s.swapcase }, x.() { s.dup.capitalize! },
               x.() { s.strip }, x.() { s.rstrip }, x.() { s.lstrip.bytes }, x.() { s.dup.strip! },
               x.() { s.to_i }, x.() { s.hex }, x.() { s.oct }, x.() { s.to_r }, x.() { s.to_f }, x.() { Integer(s) }, x.() { Float(s) },
               x.() { s.crypt("ab") }, x.() { "ab".crypt(s) },
               x.() { s.unicode_normalize.bytes }, x.() { s.unicode_normalized? },
               x.() { s.encode("UTF-7") }, x.() { s.encode("BINARY").bytes }, x.() { s.encode(s.encoding).bytes }, x.() { s.encode.bytes }]
            } + [x.() { "12\xFF3".to_i }, x.() { "12\xFF3".to_r }, x.() { "a\xFF".encode("UTF-7") }, x.() { "a\0b".crypt("ab") },
                 x.() { "e\u0301".encode("UTF-16LE").unicode_normalize(:nfc).bytes }, x.() { "\u00e9".encode("UTF-32BE").unicode_normalize(:nfd).bytes },
                 x.() { "e\u0301".encode("UTF-16LE").unicode_normalized? }, x.() { s = "e\u0301".encode("UTF-16LE"); s.unicode_normalize!(:nfc); s.bytes }]
            "##,
    );
}

#[test]
fn a_code_point_is_the_character_s_byte_image_outside_unicode() {
    // `rb_enc_mbc_to_codepoint`: the Unicode encodings decode a
    // scalar, every other multibyte encoding reads the character's
    // bytes big-endian (`あ` in EUC-JP is 0xA4A2, a four-byte
    // GB18030 character is past 2**31), a single-byte one is its
    // byte, and a sequence that is no character raises. `ord` used
    // to answer the lead byte of every non-Unicode character.
    run_test_once(
        r##"
            def e(s, enc) = s.dup.force_encoding(enc)
            x = ->(&b) { begin; b.call; rescue => err; [err.class, err.message]; end }
            ss = [e("\xA4\xA2\x8E\xB1\x8F\xA2\xAFab", "EUC-JP"), e("\x82\xA0\xB1a", "Shift_JIS"), e("\x87\x40", "Windows-31J"),
                  e("\xC7\xD1\xB1\xB9a", "EUC-KR"), e("\x8C\x63", "CP949"), e("\xA4\xA4", "Big5"), e("\x81\x40", "GBK"),
                  e("\x81\x30\x81\x30\xB0\xA1", "GB18030"), e("\x8E\xA2\xA1\xA1\xC4\xA1", "EUC-TW"),
                  e("\x92\xA4\xA2", "stateless-ISO-2022-JP"), e("\x92\xA4\xA2\x9C\xF0\xA1\xA1", "Emacs-Mule"),
                  e("\xED\xA0\xBD\xED\xB8\x80\xE3\x81\x82a", "CESU-8"), e("\xE3\x81\x82", "UTF8-MAC"),
                  "あ\u{1F600}".encode("UTF-16BE"), "あ".encode("UTF-32LE"),
                  e("\x30\x42", "UTF-16"), e("\e$B$\"", "ISO-2022-JP"), e("+MEI-", "UTF-7"), e("a\x80", "US-ASCII"), e("\xE9", "ISO-8859-1"), "\xFF".b,
                  e("\xA4", "EUC-JP"), e("\xFF\xFF\xFF\xFF", "EUC-TW"), e("\x81\x30", "GB18030"), e("\xFF", "UTF-8"), e("\x00\xD8", "UTF-16LE"), e("\x80", "US-ASCII")]
            ss.map { |s| [x.() { s.ord }, x.() { s.codepoints }, x.() { a = []; s.each_codepoint { |c| a << c }; a }, x.() { s.codepoints.pack("U*").bytes }] } +
              [x.() { "".ord }, x.() { e("", "EUC-JP").ord }, x.() { "a\xFF".ord }, x.() { e("a\xFF", "EUC-JP").codepoints }]
            "##,
    );
}

#[test]
fn an_integer_appends_as_the_character_it_names_in_the_receiver_s_encoding() {
    // `rb_str_concat` with an Integer: the code point's own bytes,
    // checked by the encoding's walker (`0x3042` is two ASCII
    // characters in EUC-JP, so it is an invalid code point there),
    // "out of char range" only past the widest sequence the
    // encoding has, and the code range kept as CRuby keeps it.
    run_test_once(
        r##"
            def e(s, enc) = s.dup.force_encoding(enc)
            x = ->(&b) { begin; v = b.call; v.is_a?(String) ? [v.bytes, v.encoding.to_s, v.valid_encoding?, v.ascii_only?] : v; rescue => err; [err.class, err.message]; end }
            r = []
            [["EUC-JP", [0x41, 0xA4A2, 0x8EB1, 0x8FA2AF, 0x80, 0xA4, 0x3042, 0xFF, 0x1000000, 0xFFFFFFFF]],
             ["Shift_JIS", [0x82A0, 0xB1, 0x80, 0x3042, 0x10000]], ["EUC-KR", [0xC7D1, 0xFF, 0x3042, 0x10000]],
             ["GB18030", [0x81308130, 0xB0A1, 0xFF, 0xFFFFFFFF]], ["EUC-TW", [0x8EA2A1A1, 0xC4A1, 0xFFFFFFFF]],
             ["UTF-8", [0x3042, 0xD800, 0x110000, 0xFFFFFFFE, 0xFFFFFFFF]], ["UTF8-MAC", [0x3042]], ["CESU-8", [0x3042, 0x1F600, 0xD800]],
             ["UTF-16LE", [0x3042, 0x10000, 0xD800, 0x110000, 0xFFFFFFFF]], ["UTF-32BE", [0x3042, 0xD800, 0x110000, 0x80000000]],
             ["ISO-2022-JP", [0x41, 0x80, 0x100]], ["UTF-7", [0x41, 0x100]], ["ISO-8859-1", [0xE9, 0x100]], ["KOI8-R", [0xC1, 0x100]],
             ["US-ASCII", [0x41, 0x80, 0x100]], ["BINARY", [0x80, 0x100]]].each do |enc, codes|
              codes.each { |c| r << [enc, c, x.() { s = e("ab", enc); s << c }, x.() { s = e("ab", enc); s.concat(c) }] }
            end
            r << x.() { s = e("\xA4", "EUC-JP"); s << 0xA4A2 } << x.() { s = e("\xA4", "EUC-JP"); s << 0xA2 } << x.() { s = "\xFF".dup; s << 0x3042 }
            r << x.() { s = e("a\x80", "US-ASCII"); s << 0x41 } << x.() { "" << -1 } << x.() { "" << (2**64) } << x.() { "a".freeze << 0x41 }
            r
            "##,
    );
}

#[test]
fn bytesplice_refuses_an_offset_inside_a_character_of_any_encoding() {
    // `str_check_byte_pos` on both ends of the receiver's span and
    // of the source's, in whatever encoding each has: the check
    // used to run for UTF-8 only.
    run_test_once(
        r##"
            x = ->(&b) { begin; v = b.call; v.is_a?(String) ? [v.bytes, v.encoding.to_s] : v; rescue => err; [err.class, err.message]; end }
            euc = "あいう".encode("EUC-JP"); sj = "あいう".encode("Shift_JIS"); u16 = "あい\u{1F600}".encode("UTF-16LE"); gb = "丂".encode("GB18030")
            [x.() { s = euc.dup; s.bytesplice(1, 1, "Z") }, x.() { s = euc.dup; s.bytesplice(1, 0, "Z") }, x.() { s = euc.dup; s.bytesplice(0, 1, "Z") },
             x.() { s = euc.dup; s.bytesplice(0, 2, "Z") }, x.() { s = euc.dup; s.bytesplice(1..2, "Z") }, x.() { s = euc.dup; s.bytesplice(2...4, "Z") },
             x.() { s = euc.dup; s.bytesplice(0, 2, euc, 1, 2) }, x.() { s = euc.dup; s.bytesplice(0, 2, euc, 2, 2) }, x.() { s = euc.dup; s.bytesplice(0..1, euc, 1..2) },
             x.() { s = euc.dup; s.bytesplice(0, 2, euc, 1, 0) }, x.() { s = euc.dup; s.bytesplice(-1, 1, "Z") }, x.() { s = euc.dup; s.bytesplice(6, 0, "Z") },
             x.() { s = "\xA4\xA2\xA4".force_encoding("EUC-JP"); s.bytesplice(1, 1, "Z") }, x.() { s = "\xA4\xA2\xA4".force_encoding("EUC-JP"); s.bytesplice(2, 1, "Z") },
             x.() { s = sj.dup; s.bytesplice(1, 1, "Z") }, x.() { s = sj.dup; s.bytesplice(2, 2, "Z") },
             x.() { s = u16.dup; s.bytesplice(1, 2, "Z".encode("UTF-16LE")) }, x.() { s = u16.dup; s.bytesplice(0, 2, "Z".encode("UTF-16LE")) },
             x.() { s = u16.dup; s.bytesplice(6, 0, "Z".encode("UTF-16LE")) }, x.() { s = u16.dup; s.bytesplice(4, 4, "Z".encode("UTF-16LE")) },
             x.() { s = gb.dup; s.bytesplice(2, 0, "Z") }, x.() { s = gb.dup; s.bytesplice(4, 0, "Z") },
             x.() { s = "a\x80b".force_encoding("US-ASCII"); s.bytesplice(1, 1, "Z") }, x.() { s = "\xFF\xFE".b; s.bytesplice(1, 1, "Z") }]
            "##,
    );
}

#[test]
fn unpack_u_reads_the_original_six_byte_utf8_and_says_what_is_wrong() {
    // `utf8_to_uv`: five- and six-byte forms up to 0x7FFFFFFF and
    // surrogates decode, a lead byte short of its bytes says how
    // many it expected, an overlong form is redundant, and `pack`
    // stops at the six-byte form's ceiling.
    run_test_once(
        r##"
            x = ->(&b) { begin; b.call; rescue => err; [err.class, err.message]; end }
            ["\xE3\x81", "\xE3", "\xE3\x81\x82", "\xC0\x80", "\xE0\x80\x80", "\xF8\x88\x80\x80\x80", "\xFC\x84\x80\x80\x80\x80", "\xFE", "\xFF", "\x80",
             "\xED\xA0\x80", "\xF4\x90\x80\x80", "\xD6\xD0", "\xC3\x28", "a\xE3\x81\x82\xE3\x81", "\xFD\xBF\xBF\xBF\xBF\xBF", ""].map { |b|
              [x.() { b.b.unpack("U*") }, x.() { b.b.unpack("U") }, x.() { b.b.unpack("U2") }, x.() { b.b.unpack("UU") }]
            } + [x.() { "\xA4\xA2".force_encoding("EUC-JP").unpack("U*") }, x.() { "a".encode("UTF-16LE").unpack("U*") }, x.() { "\xE9".force_encoding("ISO-8859-1").unpack("U*") },
                 x.() { [0x3042, 0xD800, 0x110000, 0x7FFFFFFF].pack("U*").bytes }, x.() { [0x80000000].pack("U") }, x.() { [-1].pack("U") }]
            "##,
    );
}

#[test]
fn chop_drops_the_last_character_as_rb_enc_prev_char_finds_it() {
    // A run of bytes that starts no character goes with the lead it
    // hangs off (UTF-8), Shift_JIS / EUC-JP take Onigmo's signed
    // `left_adjust_char_head` step, a UTF-16 surrogate pair is one
    // character, and `\r\n` is one too.
    run_test_once(
        r##"
            def e(s, enc) = s.dup.force_encoding(enc)
            u = ["ab\xE3\x81", "ab\x81\x81", "a\xE3", "\xE3\x81", "ab\xFF", "ab\r\n", "a\xE3\x81\r\n", "a\xE3\x81\n", "\x81",
                 "a\xF0\x9F\x8D", "a\u3042\x81", "a\u3042", "", "\n", "\r\n", "a\r"]
            r = u.map { |s| [s.chop.bytes, s.dup.chop!&.bytes] }
            r += ["ab\x80c", "ab\x80"].map { |s| [e(s, "US-ASCII").chop.bytes, e(s, "BINARY").chop.bytes] }
            r += ["a\xA4", "a\xA4\xA2\xA4", "\x8E", "a\x8F\xA2", "a\x8E\xB1", "a\xA4\xA2\r\n"].map { |s| e(s, "EUC-JP").chop.bytes }
            r += ["a\x82", "a\x82b\x80", "ab\x80", "\x82b\x80", "a\x80\x80", "a\x82\xA0", "a\xB1"].map { |s| e(s, "Shift_JIS").chop.bytes }
            r += ["a\u{1F363}", "ab\r\n", "a", "\u3042"].map { |s| [s.encode("UTF-16LE").chop.bytes, s.encode("UTF-32BE").chop.bytes] }
            r += [e("a\x00b", "UTF-16LE").chop.bytes, "中文abc𝄞".encode("GB18030").chop.bytes, "한국어".encode("EUC-KR").chop.bytes]
            r << (begin; "a".freeze.chop!; rescue => x; x.class; end)
            r
            "##,
    );
}

#[test]
fn a_splice_keeps_the_receiver_s_encoding() {
    // `[]=`, `insert`, `slice!` and `<<` an Integer leave a US-ASCII
    // or UTF8-MAC receiver in its own encoding, the way
    // `rb_enc_check` negotiates it; a US-ASCII receiver is extended
    // to BINARY by a high byte only while it is 7-bit.
    run_test_once(
        r##"
            def e(s, enc) = s.dup.force_encoding(enc)
            r = ->(&b) { begin; v = b.call; [v.bytes, v.encoding.to_s, v.valid_encoding?]; rescue => x; [x.class, x.message]; end }
            m = "e\u0301".encode("UTF8-MAC")
            [r.() { s = e("abc", "US-ASCII"); s[1, 0] = "x"; s }, r.() { s = m.dup; s[1, 0] = "x"; s },
             r.() { s = e("abc", "US-ASCII"); s[0] = "z"; s }, r.() { s = e("abc", "US-ASCII"); s[0..1] = "zz"; s },
             r.() { e("abc", "US-ASCII").insert(1, "x") }, r.() { s = e("abc", "US-ASCII"); s.slice!(0) }, r.() { s = e("abc", "US-ASCII"); s.slice!(0); s },
             r.() { s = m.dup; s.slice!(0) }, r.() { s = m.dup; s.slice!(0); s }, r.() { s = e("abc", "US-ASCII"); s[1, 1] = "\u3042"; s },
             r.() { e("abc", "US-ASCII") << 0xff }, r.() { e("ab\x80c", "US-ASCII") << 0xff }, r.() { e("ab\x80c", "US-ASCII") << 0x41 },
             r.() { e("abc", "US-ASCII") << 0x80 }, r.() { e("abc", "US-ASCII") << 0x100 }, r.() { "a\xFF" << 0x41 }, r.() { "a\xFF" << 0x3042 },
             r.() { e("abc", "US-ASCII").dump }, r.() { m.dump }, r.() { "e\u0301\u{1F363}".encode("CESU-8").dump }, r.() { "e\u0301".dump },
             e("ab\x80c", "US-ASCII").codepoints, e("ab\x80c", "BINARY").codepoints, (e("ab\xFFc", "UTF-8").codepoints rescue $!.class),
             r.() { e("ab\x80c", "US-ASCII").unicode_normalize }, e("ab\x80c", "US-ASCII").unicode_normalized?, r.() { e("ab\x80c", "US-ASCII").dup.unicode_normalize! },
             r.() { e("ab\x80c", "BINARY").unicode_normalize }, r.() { "中文abc𝄞".encode("GB18030").unicode_normalize }, "中文abc𝄞".encode("GB18030").unicode_normalized?,
             r.() { "e\u0301".encode("GB18030").unicode_normalize(:nfc) }, r.() { e("\x81", "GB18030").unicode_normalize }]
            "##,
    );
}

#[test]
fn succ_steps_within_onigmos_alpha_table() {
    // Onigmo carries a hand-written ALPHA table per encoding, and
    // it is not the Unicode category of the character the byte
    // stands for: a modifier letter is not ALPHA, and a letter
    // outside the table's own script run is not either. `#succ`
    // steps *within* the class, so deriving it from the category
    // stopped in the wrong place — these are the nineteen bytes,
    // across nine encodings, where it did (#1488).
    run_test_once(
        r#"
              rows = [
                ["Windows-1250", 0x9f], ["Windows-1250", 0xa1],
                ["Windows-1252", 0x88], ["Windows-1254", 0x88],
                ["Windows-1253", 0xb6],
                ["Windows-1255", 0xfa],
                ["Windows-1256", 0xda], ["Windows-1256", 0xf2],
                ["Windows-1258", 0xd6], ["Windows-1258", 0xf6], ["Windows-1258", 0xfd],
                ["KOI8-U", 0xae], ["KOI8-U", 0xbe],
                ["ISO-8859-2", 0xb6], ["ISO-8859-2", 0xb7],
                ["ISO-8859-4", 0xb6], ["ISO-8859-4", 0xb7],
                ["ISO-8859-11", 0xee], ["ISO-8859-11", 0xfb],
              ]
              rows.map { |e, b| [e, b, [b].pack("C").dup.force_encoding(e).succ.bytes] }
            "#,
    );
    // And the whole table, one digest per encoding: every high
    // byte's answer, so a cell that moves anywhere shows up.
    run_test_once(
        r#"
              digest = lambda do |a|
                a.each_with_index.reduce(0) { |acc, (v, i)| (acc * 131 + (v + 2) * (i + 1)) % 1_000_000_007 }
              end
              %w[ISO-8859-1 ISO-8859-2 ISO-8859-3 ISO-8859-4 ISO-8859-5 ISO-8859-6 ISO-8859-7
                 ISO-8859-8 ISO-8859-9 ISO-8859-10 ISO-8859-11 ISO-8859-13 ISO-8859-14
                 ISO-8859-15 ISO-8859-16 Windows-1250 Windows-1251 Windows-1252 Windows-1253
                 Windows-1254 Windows-1255 Windows-1256 Windows-1257 Windows-1258 KOI8-R
                 KOI8-U TIS-620 IBM437 IBM866 macRoman macCyrillic macThai].map do |e|
                flat = (0x80..0xff).flat_map { |b| [b].pack("C").dup.force_encoding(e).succ.bytes }
                [e, flat.size, digest.call(flat)]
              end
            "#,
    );
}

#[test]
fn delete_prefix_is_byte_oriented() {
    run_tests(&[
        // A byte prefix that would cut a character in half deletes
        // nothing, and the result keeps the receiver's encoding.
        r#""\u3042b".delete_prefix("\xE3".dup.force_encoding("UTF-8")).bytes"#,
        r#"begin
                 "\u3042b".delete_prefix("\xE3".dup.force_encoding("BINARY"))
               rescue => e
                 e.class.to_s
               end"#,
        r#""\u3042b".delete_prefix("\u3042")"#,
        r#""\u3042b".delete_prefix("\u3042").encoding.to_s"#,
        r#""hello".delete_prefix("he")"#,
        r#""hello".delete_prefix("xx")"#,
        r#"s = "hello".dup; [s.delete_prefix!("he"), s]"#,
        r#"s = "hello".dup; [s.delete_prefix!("xx"), s]"#,
        r#"s = "\u3042b".dup; [s.delete_prefix!("\xE3".dup.force_encoding("UTF-8")), s]"#,
        // `to_str` is honoured for the argument.
        r#"o = Object.new; def o.to_str = "he"; "hello".delete_prefix(o)"#,
    ]);
}

#[test]
fn chomp_removes_one_separator_in_the_receivers_encoding() {
    run_tests(&[
        // An explicit separator is removed once, not repeatedly.
        r#""abcabc".chomp("abc")"#,
        r#""abcabcabc".chomp("abc")"#,
        r#""abc".chomp("def")"#,
        r#"s = "abcabc".dup; [s.chomp!("abc"), s]"#,
        // The default separator matches as a *character*, so a
        // fixed-width encoding chomps its whole terminator.
        r#""abc\r\n".encode("utf-32be").chomp.bytes"#,
        r#""abc\r\n".encode("utf-16le").chomp.bytes"#,
        r#""abc\n".encode("utf-32be").chomp.bytes"#,
        r#""abc\r\n\r\n".encode("utf-32be").chomp("").bytes"#,
        r#""abc\r\n".chomp"#,
        r#""abc\n\n\n".chomp("")"#,
    ]);
}

#[test]
fn to_f_parses_like_cruby() {
    run_tests(&[
        r#"["\v1.2".to_f, "\f1.2".to_f, "\r1.2".to_f, "\t1.2".to_f, "  1.2".to_f]"#,
        // Every non-printable byte terminates the number, even one
        // that is not valid UTF-8.
        r#"["\0001.2".to_f, "\1771.2".to_f, "\2001.2".b.to_f, "\3771.2".b.to_f]"#,
        r#"["1.e-2".to_f, "1.".to_f, "1.e+0".to_f, "-1.".to_f, ".5".to_f, "1.foo".to_f]"#,
        r#"[Float("1.e-2"), Float("1."), Float(".5")]"#,
        r#"begin; Float("1.5e"); rescue => e; e.class.to_s; end"#,
        r#"begin; "1.2".encode("UTF-16").to_f; rescue => e; [e.class.to_s, e.message]; end"#,
    ]);
}

#[test]
fn force_encoding_accepts_special_names() {
    run_test_once(
        r#"
            begin
              Encoding.default_internal = "US-ASCII"
              a = "abc".dup.force_encoding("internal").encoding.to_s
              Encoding.default_internal = nil
              b = "abc".dup.force_encoding("internal").encoding.to_s
              c = "abc".dup.force_encoding("INTERNAL").encoding.to_s
              d = "abc".dup.force_encoding("locale").encoding == Encoding.find("locale")
              e = "abc".dup.force_encoding("external").encoding == Encoding.default_external
              [a, b, c, d, e]
            ensure
              Encoding.default_internal = nil
            end
            "#,
    );
}

#[test]
fn rindex_finds_overlapping_matches() {
    // The rightmost match *starting* at or before the limit, even
    // when it overlaps a later one.
    run_tests(&[
        r#""blablabla".rindex("blab", 2)"#,
        r#""blablabla".rindex("blab")"#,
        r#""aaaa".rindex("aa", 1)"#,
        r#""aaaa".rindex("aa")"#,
        r#""abab".rindex("abab", 0)"#,
        r#""hello".rindex("l", -1)"#,
        r#""hello".rindex("z")"#,
    ]);
}

#[test]
fn char_enumerators_report_their_size() {
    run_tests(&[
        r#""hello".each_char.size"#,
        r#""\u3042\u3044".each_char.size"#,
        r#""hello".each_codepoint.size"#,
        r#""\u3042\u3044".each_codepoint.size"#,
        r#""hello".each_grapheme_cluster.size"#,
        r#""".each_char.size"#,
    ]);
}

#[test]
fn string_new_capacity() {
    // `capacity:` is an allocation hint with no Ruby-visible state,
    // so what a test can pin down is the argument checking and that
    // a pre-sized buffer still behaves like any other String.
    run_test(
        r#"
            r = []
            r << String.new(capacity: 0)
            r << String.new(capacity: -1)            # negative: ignored, no error
            r << String.new(capacity: 3.7)           # Float truncates
            r << String.new("ab", capacity: 100)     # contents win over the hint
            r << String.new("ab", capacity: 1)       # hint below the length
            o = Object.new
            def o.to_int = 64
            r << String.new(capacity: o)             # implicit #to_int
            s = String.new(capacity: 1024)
            100.times { s << "xy" }
            r << s.size
            r << String.new(capacity: 4096, encoding: "ASCII-8BIT").encoding.to_s
            r
            "#,
    );
}

#[test]
fn string_new_capacity_errors() {
    run_test(
        r#"
            r = []
            begin; String.new(capacity: "x"); rescue TypeError => e; r << e.class; end
            begin; String.new(capacity: Object.new); rescue TypeError => e; r << e.class; end
            begin; String.new(capacity: 2 ** 70); rescue RangeError => e; r << e.message; end
            begin; String.new(capacity: 2 ** 62); rescue NoMemoryError => e; r << e.message; end
            # A frozen receiver raises even for a capacity that asks for
            # nothing \u2014 the check precedes the value.
            begin; "abc".freeze.send(:initialize, capacity: 0); rescue FrozenError => e; r << e.class; end
            begin; "abc".freeze.send(:initialize, capacity: -1); rescue FrozenError => e; r << e.class; end
            r
            "#,
    );
}

#[test]
fn string_new_capacity_nil_is_absent() {
    // `nil` counts as absent for a String subclass and for a direct
    // `send(:initialize, capacity: nil)` (`rb_str_init`'s rule), while
    // `String.new` itself converts whatever it is given
    // (`rb_str_s_new`): nil is a TypeError there, for `encoding:` too
    // (#2240).
    run_test(
        r#"
            x = ->(&b) { begin; b.call; rescue => e; [e.class, e.message]; end }
            k = Class.new(String)
            [x.() { String.new(capacity: nil) }, x.() { String.new("a", capacity: nil) },
             x.() { String.new(encoding: nil) }, x.() { String.new(encoding: nil, capacity: nil) },
             x.() { String.allocate.send(:initialize, capacity: nil) },
             x.() { k.new(capacity: nil).class.superclass.to_s }, x.() { k.new(encoding: nil) },
             x.() { k.new("a", encoding: nil, capacity: nil) },
             x.() { "abc".freeze.send(:initialize, capacity: nil) },
             x.() { "abc".send(:initialize, encoding: nil).encoding.to_s },
             x.() { String.new(capacity: 1.5) }, x.() { String.new(capacity: -1) }]
            "#,
    );
}

#[test]
fn index_family_string_pattern_preserves_backref() {
    // String patterns must never touch `$~` (CRuby only sets the
    // backref for Regexp patterns) — issue #721.
    run_tests(&[
        r##"u = "one two"; "seed" =~ /se(ed)/; u.index("two"); [$~[0], $~[1]]"##,
        r##"u = "one two"; "seed" =~ /se(ed)/; u.index("zzz"); $~[0]"##,
        r##"u = "one two"; "seed" =~ /se(ed)/; u.byteindex("two"); $~[0]"##,
        r##"u = "one two"; "seed" =~ /se(ed)/; u.byteindex("zzz"); $~[0]"##,
        r##"u = "one two"; "seed" =~ /se(ed)/; u.byterindex("two"); $~[0]"##,
        r##"u = "one two"; "seed" =~ /se(ed)/; u.byterindex("zzz"); $~[0]"##,
    ]);
    // ... and the byte searches themselves must match CRuby,
    // including overlap, offsets, boundaries, and broken UTF-8.
    run_tests(&[
        r##""ababa".byteindex("aba", 1)"##,
        r##""ababa".byterindex("aba")"##,
        r##""ababa".byterindex("aba", 1)"##,
        r##""abc".byterindex("", 2)"##,
        r##"u = "あいうあいう"; [u.index("い"), u.index("い", 2), u.rindex("い"), u.byteindex("い"), u.byteindex("い", 6), u.byterindex("い"), u.byterindex("い", 6)]"##,
        r##"s = ("ab\xFFcd").dup.force_encoding("UTF-8"); [s.index("c"), s.rindex("c"), s.byteindex("c", 3), s.byterindex("c")]"##,
        r##"begin; "あいう".byteindex("い", 1); rescue IndexError; :boundary; end"##,
        r##"begin; "あいう".byterindex("あ", 1); rescue IndexError; :boundary; end"##,
        r##"sj = "soft".encode("Shift_JIS"); sj.index("f".dup.force_encoding("Shift_JIS"))"##,
    ]);
}

#[test]
fn index_family_out_of_range_offset_clears_backref() {
    // An offset that cannot be honoured (it wraps past the start, or
    // for the forward methods runs past the end) answers nil before
    // the pattern is ever matched. CRuby drops `$~` on the way out
    // when the pattern is a Regexp, and leaves it alone for a String
    // needle, which never touches the backref at all (issue #721).
    run_tests(&[
        r##""seed" =~ /see(d)/; ["abc".index(/b/, -9), $~.nil?]"##,
        r##""seed" =~ /see(d)/; ["abc".rindex(/b/, -9), $~.nil?]"##,
        r##""seed" =~ /see(d)/; ["abc".byteindex(/b/, -9), $~.nil?]"##,
        r##""seed" =~ /see(d)/; ["abc".byterindex(/b/, -9), $~.nil?]"##,
        r##""seed" =~ /see(d)/; ["abc".index(/b/, 99), $~.nil?]"##,
        r##""seed" =~ /see(d)/; ["abc".byteindex(/b/, 99), $~.nil?]"##,
        // A too-large offset is clamped by the reverse methods, so
        // they match and `$~` is the match.
        r##""seed" =~ /see(d)/; ["abc".rindex(/b/, 99), $~[0]]"##,
        r##""seed" =~ /see(d)/; ["abc".byterindex(/b/, 99), $~[0]]"##,
        // A String needle leaves `$~` as it was.
        r##""seed" =~ /see(d)/; ["abc".rindex("b", -9), $~[0]]"##,
        r##""seed" =~ /see(d)/; ["abc".byteindex("b", -9), $~[0]]"##,
        r##""seed" =~ /see(d)/; ["abc".byterindex("b", -9), $~[0]]"##,
        // An empty receiver has no position -1 to count back to.
        r##"["".rindex(/\G/, -1), "".rindex("", -1), "".byterindex(/\G/, -1)]"##,
        r##"["".rindex(/\G/), "".rindex(""), "".rindex(/\G/, 0)]"##,
        r##"["a".rindex(/\G/, -1), "a".rindex("", -1), "a".rindex("a", -1)]"##,
    ]);
}

#[test]
fn rindex_and_byterindex_honour_begin_position_anchor() {
    // `\G` in a reverse search anchors at the offset the caller
    // passed — the search start — not at the start of the match, so
    // the match may begin before it and end after it. The forward
    // scan probes from every candidate start, and each probe is its
    // own search, so `\G` is pinned across them (issue #1420).
    run_tests(&[
        r##""helloYOU.".rindex(/YOU\G/, 8)"##,
        r##""helloYOU.".byterindex(/YOU\G/, 8)"##,
        r##""abcabc".rindex(/\Gabc/, 3)"##,
        r##""abcabc".byterindex(/\Gabc/, 3)"##,
        r##""abcabc".rindex(/\Gabc/)"##,
        r##""abcabc".byterindex(/\Gabc/)"##,
        r##""abcabc".rindex(/\Gabc/, 0)"##,
        r##""abcabc".rindex(/\Gabc/, 1)"##,
        r##""helloYOUall.".rindex(/YOU.+\G.+/, 9)"##,
        r##""helloYOUall.".byterindex(/YOU.+\G.+/, 9)"##,
        // `$~` is the match that was returned, not the last probe.
        r##"[("abcabc".rindex(/\Gabc/, 3)), $~[0], $~.begin(0)]"##,
        r##"[("abcabc".byterindex(/\Gabc/, 3)), $~[0], $~.begin(0)]"##,
        r##"["helloYOUall.".rindex(/YOU.+\G.+/, 9), $~[0], $~.end(0)]"##,
        r##"["abcabc".rindex(/\Gabc/), $~.nil?]"##,
        // Multibyte: the offset is a character index for `rindex`
        // and a byte index for `byterindex`.
        r##""あいうあいう".rindex(/\Gあ/, 3)"##,
        r##""あいうあいう".byterindex(/\Gあ/, 9)"##,
        r##""あいうあいう".rindex(/\Gあ/, 2)"##,
        // A pattern whose `\G` is unreachable never matches.
        r##""abcabc".rindex(/\Gb/, 3)"##,
        r##""abcabc".rindex(/b\G/, 3)"##,
    ]);
}

#[test]
fn rindex_and_byterindex_set_backref() {
    // The forward-scan rindex implementations probe past the
    // returned match; `$~` must still end up as the match at the
    // returned position (and nil when there is no match).
    run_tests(&[
        r##"u = "one two three two one"; [u.rindex(/two/), $~[0], $~.begin(0)]"##,
        r##"u = "one two three two one"; [u.rindex(/two/, 10), $~[0], $~.begin(0)]"##,
        r##"u = "one two three two one"; [u.rindex(/zzz/), $~.nil?]"##,
        r##"u = "one two three two one"; [u.byterindex(/two/), $~[0], $~.begin(0)]"##,
        r##"u = "one two three two one"; [u.byterindex(/zzz/), $~.nil?]"##,
        r##"u = "abcabc"; [u.rindex(/b/), $~[0], $~.pre_match]"##,
    ]);
}

#[test]
fn string_match_attaches_regexp_to_backref() {
    // `$~` saved by `String#match` must carry the Regexp so
    // named-capture lookup works (used to raise IndexError).
    run_tests(&[
        r##""alpha beta".match(/(?<a>\w+) (?<b>\w+)/); [$~[:a], $~[:b]]"##,
        r##""alpha beta".match(/(?<a>\w+) (?<b>\w+)/); $~.named_captures"##,
        r##""alpha beta".match(/(?<a>\w+)/); $~.regexp.source"##,
        r##""x42y".match(/(?<n>\d+)/) { |m| m[:n] } + $~[:n]"##,
    ]);
}

#[test]
fn string_new_group() {
    run_tests(&[
        r##"String.new"##,
        r##"String.new("Ruby")"##,
        r##"
        module M; end
        class S < String
          def initialize(*); super; self.extend(M); end
        end
        o = S.new("hi")
        [o.class.name, o.is_a?(S), o.is_a?(String), o.is_a?(M), o == "hi"]
        "##,
        // Subclass `new` with no argument (the None inner-build arm).
        r##"
        class S2 < String; end
        s = S2.new
        [s.class.name, s.is_a?(S2), s, s.encoding.name]
        "##,
        r##"String.try_convert("str")"##,
        r##"String.try_convert(/re/)"##,
        r##""文字列".empty?"##,
        r##""".empty?"##,
        r##"a = "We will"; a + " " + "rock you." "##,
    ]);
}

#[test]
fn string_mul() {
    run_tests(&[r##""abcde" * 5"##, r##""機動戦士" * 3"##]);
    run_test_error(r##""機動戦士" * -1"##);
}

#[test]
fn string_shl() {
    run_test(
        r##"
            a = "Ruby"
            a << " on Rails"
            a << 100
            a
        "##,
    );
    /*run_test(
        r##"
            a = "Ruby"
            a << 1024
            a
        "##,
    );*/
}

#[test]
fn string_shl_encoding() {
    run_tests(&[
        // UTF-8 << ASCII-8BIT (ASCII chars only) => keeps UTF-8
        r##"
            s = "hello".encode("UTF-8")
            s << "world".force_encoding("ASCII-8BIT")
            [s, s.encoding == Encoding::UTF_8]
        "##,
        // UTF-8 << ASCII-8BIT (non-ASCII) => downgrades to ASCII-8BIT
        r##"
            s = "hello".encode("UTF-8")
            s << "\x80".force_encoding("ASCII-8BIT")
            s.encoding == Encoding::ASCII_8BIT
        "##,
        // ASCII-8BIT (ASCII only) << UTF-8 (non-ASCII) => upgrades to UTF-8
        r##"
            s = "hello".force_encoding("ASCII-8BIT")
            s << "こんにちは"
            [s, s.encoding == Encoding::UTF_8]
        "##,
    ]);
    // UTF-8 (non-ASCII) << ASCII-8BIT (non-ASCII) => Encoding::CompatibilityError
    run_test_error(
        r##"
            s = "こんにちは"
            s << "\x80".force_encoding("ASCII-8BIT")
        "##,
    );
    run_tests(&[
        // ASCII-8BIT << UTF-8 (ASCII only) => keeps ASCII-8BIT
        r##"
            s = "hello".force_encoding("ASCII-8BIT")
            s << "world".encode("UTF-8")
            [s, s.encoding == Encoding::ASCII_8BIT]
        "##,
        // empty UTF-8 << ASCII-8BIT (ASCII only) => keeps UTF-8
        r##"
            s = "".encode("UTF-8")
            s << "hello".force_encoding("ASCII-8BIT")
            [s, s.encoding == Encoding::UTF_8]
        "##,
        // empty UTF-8 << ASCII-8BIT (non-ASCII) => downgrades to ASCII-8BIT
        r##"
            s = "".encode("UTF-8")
            s << "\x80".force_encoding("ASCII-8BIT")
            s.encoding == Encoding::ASCII_8BIT
        "##,
        // empty ASCII-8BIT << UTF-8 (ASCII only) => keeps ASCII-8BIT
        r##"
            s = "".force_encoding("ASCII-8BIT")
            s << "hello".encode("UTF-8")
            [s, s.encoding == Encoding::ASCII_8BIT]
        "##,
        // empty ASCII-8BIT << UTF-8 (non-ASCII) => upgrades to UTF-8
        r##"
            s = "".force_encoding("ASCII-8BIT")
            s << "こんにちは"
            [s, s.encoding == Encoding::UTF_8]
        "##,
        // Integer argument: UTF-8 string << Unicode codepoint
        r##"
            s = "hello"
            s << 0x3042
            [s, s.encoding == Encoding::UTF_8]
        "##,
        // Integer argument: ASCII-8BIT << 0x80
        r##"
            s = "hello".force_encoding("ASCII-8BIT")
            s << 0x80
            [s.bytes.to_a, s.encoding == Encoding::ASCII_8BIT]
        "##,
        // Integer argument: ASCII char
        r##"
            s = "hello"
            s << 33
            [s, s.encoding == Encoding::UTF_8]
        "##,
    ]);
    // Integer codepoint out of range ⇒ RangeError. Both the
    // negative fixnum and the (always-out-of-range) Bignum forms,
    // for `<<` and the `concat`/`append` aliases that delegate to it.
    run_test_error(r##""a" << -1"##);
    run_test_error(r##""".concat(-200)"##);
    run_test_error(r##""".concat(-(2 ** 64))"##);
    run_test_error(r##""" << (2 ** 70)"##);
    run_test_error(r##""".append(2 ** 80)"##);
}

#[test]
fn string_eq() {
    run_tests(&[
        r##""abcde" == "abcde""##,
        r##""機動戦士GUNDOM" == "機動戦士GUNDOM""##,
        r##""機動戦士GUNDOM" == "機動戦士GUNDAM""##,
        r##""機動戦士GUNDOM" == :abs"##,
        // PR #361: `String#eql?` is now a value-based comparison (alias of
        // `String#==`), not the identity-based fallback from Object.
        r##""abcde".eql?("abcde")"##,
        r##""abcde".eql?("xxxxx")"##,
        // eql? does not coerce; non-String returns false.
        r##""abc".eql?(:abc)"##,
        r##""abc".eql?(nil)"##,
        // Two distinct String objects with the same content.
        r##"a = "x".dup; b = "x".dup; [a.equal?(b), a.eql?(b)]"##,
        // Hash#eql? uses #eql? on values; string values must compare by content.
        r##"{1.0 => "x"}.eql?({1.0 => "x"})"##,
    ]);
}

#[test]
fn string_eq_nil_fold_and_redefinition() {
    // Exercises the JIT constant-fold of `String == nil` / `!= nil`
    // (string_eq_gen / string_ne_gen) and the version-stamped
    // `no_to_str` memo: after `NilClass#to_str` is defined, the
    // reverse-dispatch path must take over.
    run_test_once(
        r##"
        res = []
        s = "abc"
        30.times { res << (s == nil) << (s != nil) << (s == :sym) }
        class NilClass
          def to_str; "abc"; end
          def ==(other); other == "abc"; end
        end
        res << (s == nil)
        res
        "##,
    );
}

#[test]
fn string_eq_nil_fused_branch_fold() {
    // `if a == nil` compiles to a fused compare + CondBr; the inline gen's
    // constant fold must statically resolve that branch (and dead-
    // eliminate the then-block) instead of leaving the CondBr to read
    // a result no code produced. Mirrors the addressable URI#validate
    // shape that originally miscompiled.
    run_test_once(
        r##"
        class VTest
          def initialize; @host = "example.com"; @port = "8080"; end
          def host; @host; end
          def port; @port; end
          def validate
            if self.host == nil
              if self.port != nil
                raise "hostname not supplied"
              end
            end
            :ok
          end
        end
        v = VTest.new
        r = []
        100.times { r << v.validate }
        r.uniq
        "##,
    );
}

#[test]
fn string_neq_to_str_reverse_dispatch() {
    // CRuby has no String#!=: `str != x` is !(str == x) including the
    // to_str reverse dispatch. A rhs defining both to_str and a custom
    // == must flow through that dispatch (and its negation), on the VM
    // tier, the JIT tier, and explicit send.
    run_test_once(
        r##"
        class StrMock
          def to_str; "abc"; end
          def ==(o); o == "abc"; end
        end
        m = StrMock.new
        res = ["abc" != m, "xyz" != m, "abc" == m, "xyz" == m, "abc".send(:!=, m)]
        30.times { res << ("abc" != m) << ("xyz" != m) }
        res
        "##,
    );
}

#[test]
fn string_cmp() {
    run_binop_tests2(
        &[
            "'a'", "'aa'", "'aaa'", "'x'", "'xx'", "'xxx'", "'山田'", "'山川'",
        ],
        &["<=", "<", ">", ">=", "<=>", "==", "!="],
        &[
            "'a'", "'aa'", "'aaa'", "'x'", "'xx'", "'xxx'", "'山田'", "'山川'",
        ],
    );
}

#[test]
fn string_ord() {
    run_tests(&["'ruby'.ord", "'ルビー'.ord"]);
    run_test_error("''.ord");
    run_test(
        r#"
            a = ""
            a << 1
            a << "Ruby"
            a.ord
        "#,
    );
}

#[test]
fn string_index() {
    run_tests(&[
        r##"'bar'[2]"##,
        r##"'bar'[2] == ?r"##,
        r##"'bar'[-1]"##,
        r##"'bar'[3]"##,
        r##"'bar'[-4]"##,
    ]);
    run_test_with_prelude(
        r##"[str0[2,1], str0[2,0], str0[2,100], str0[-1,1], str0[-1,2], str0[3,1], str0[4,1], str0[-4,1]]"##,
        r#"str0 = "bar""#,
    );
    run_tests(&[
        r##""foobar"[/bar/]"##,
        r##""def getcnt(line)"[ /def\s+(\w+)/, 1 ]"##,
        r##"['abcd'[2..1], 'abcd'[2..2], 'abcd'[2..3], 'abcd'[2..4], 'abcd'[2..-1], 'abcd'[3..-1]]"##,
        r##"['abcd'[1..2], 'abcd'[2..2], 'abcd'[3..2], 'abcd'[4..2], 'abcd'[5..2], 'abcd'[-3..2], 'abcd'[-4..2], 'abcd'[-5..2]]"##,
        // Range with start in-bounds but end out-of-bounds returns ""
        r##""symbol"[-2..-10]"##,
        r##""symbol"[2..-10]"##,
        // Range with start out-of-bounds returns nil
        r##""symbol"[10..12]"##,
        r##""symbol"[-10..-12]"##,
    ]);
}

#[test]
fn slice_strip_cow_and_fast_path() {
    // `[]`/slice and the strip family now return zero-copy shared
    // (CoW) substrings; ASCII slicing takes the O(1) byte-offset
    // path. Verify CRuby-identical results, mutation isolation
    // between a shared view and its parent, and the multibyte
    // (non-SevenBit) walk path that must NOT use the fast path.
    run_tests(&[
        // long ASCII slices (shared) — value, length, encoding
        r##"s = "hello world " * 50; [s[100, 200], s[100..299], s[-100..], s[0,3000].length]"##,
        // mutation isolation: parent change must not touch the slice
        r##"s = ("abc" * 200).dup; sub = s[10, 100]; s.setbyte(20, 33); [sub, s.getbyte(20)]"##,
        // strip family on long strings (shared)
        r##"("   " + "x"*300 + "   ").strip"##,
        r##"("  " + "a"*100).lstrip"##,
        r##"("a"*100 + "  ").rstrip"##,
        r##"("line " * 60 + "\n").chomp"##,
        // mutating a shared strip result leaves the source intact
        r##"s = ("   " + "y"*300 + "   ").dup; t = s.strip; t << "Z"; [s.length, t.length]"##,
        // multibyte slice (cr Valid → walk path, NOT byte offsets)
        r##"m = "あいうえお" * 20; [m[10, 5], m[0, 3], m.slice(95..)]"##,
        // empty / boundary
        r##"s = "x" * 100; [s[0,0], s[100,5], s[50..49], s[200]]"##,
    ]);
}

#[test]
fn slice() {
    run_tests(&[
        r##"s = "this is a string"; [s.slice!(2), s]"##,
        r##"s = "this is a string"; [s.slice!(-2), s]"##,
        r##"s = "this is a string"; [s.slice!(-20), s]"##,
        r##"s = "this is a string"; [s.slice!(20), s]"##,
        r##"s = "this is a string"; [s.slice!(3..6), s]"##,
        r##"s = "this is a string"; [s.slice!(3...6), s]"##,
        r##"s = "this is a string"; [s.slice!(-3...6), s]"##,
        r##"s = "this is a string"; [s.slice!(-12...1), s]"##,
        r##"s = "this is a string"; [s.slice!(-12...6), s]"##,
        r##"s = "this is a string"; [s.slice!(-12...50), s]"##,
        r##"s = "this is a string"; [s.slice!(30...50), s]"##,
        r##"s = "this is a string"; [s.slice!(/s.*t/), s]"##,
        r##"s = "this is a string"; [s.slice!(/s/), s]"##,
        r##"s = "this is a string"; [s.slice!(/s/, 2), s]"##,
        r##"s = "this is a string"; [s.slice!(/s/, 5), s]"##,
        r##"s = "this is a string"; [s.slice!(/s/, -1), s]"##,
        r##"s = "this is a string"; [s.slice!(/s/, -10), s]"##,
    ]);
}

#[test]
fn string_format() {
    run_tests2(&[
        r###""-%d-" % 12"###,
        r###""-%4d-" % 12"###,
        r###""-%04d-" % 12"###,
        r###""-%x-" % 12"###,
        r###""-%4x-" % 12"###,
        r###""-%04x-" % 12"###,
        r###""-%X-" % 12"###,
        r###""-%4X-" % 12"###,
        r###""-%04X-" % 12"###,
        r###""-%b-" % 9"###,
        r###""-%6b-" % 9"###,
        r###""-%06b-" % 9"###,
        r###""%40i" % "1257765464656546546546546546546546546""###,
        r###""%40b" % "1257765464656546546546546546546546546""###,
        r###""%08.5f" % 12.575824562"###,
        r###""%08.3f" % 12.57"###,
        r###""%08.f" % 12.57"###,
        r###""%.2f" % 1.345"###,
        r###""%3.4f" % 1.34578"###,
        r###""%3f" % 1.34578785885"###,
        r###""%15.1e" % 12785.34578e-127"###,
        r###""%15.1E" % 12785.34578e-127"###,
        r###""%c %c %c" % [46, 52.0, "r"]"###,
    ]);
}

#[test]
fn string_format_positional() {
    // `N$` positional argument references, including a flag before
    // the reference (`%-2$d`) and `*N$` width-from-argument.
    run_tests2(&[
        r###"sprintf("%1$s %2$s", "a", "b")"###,
        r###"sprintf("%2$s %1$s", "a", "b")"###,
        r###"sprintf("%-2$d", 1, 2, 3)"###,
        r###"sprintf("%1$*2$d", 112, 10)"###,
        r###"sprintf("%1$*2$d", 112, -10)"###,
        r###"sprintf("%1$*2$b", 10, 10)"###,
        r###"sprintf("%1$*2$s", "abc", 10)"###,
    ]);
    // Error / edge branches of the positional parser.
    run_test_error(r###"sprintf("%1$s %2$s", "a")"###);
    run_test_error(r###"sprintf("%0$d", 1)"###);
    run_test2(r###"sprintf("%1$s %1$s", "x")"###);
    // Mixing numbered and unnumbered references is an
    // ArgumentError (matches CRuby's exact messages).
    run_test_error(r###"sprintf("%1$s %s", "a", "b")"###);
    run_test_error(r###"sprintf("%s %1$s", "a", "b")"###);
    run_test_error(r###"sprintf("%*1$d", 5, 42)"###);
    run_tests2(&[
        r###"sprintf("%2$*1$d", 5, 42)"###,
        r###"sprintf("%s %s", "a", "b")"###,
    ]);
}

#[test]
fn string_format_flags_group() {
    run_tests2(&[
        // `#` flag forces a decimal point for e/E/g/G/a/A and keeps
        // g/G trailing zeros; `%#f` keeps CRuby's Integer quirk.
        r###""%#.0e" % 100"###,
        r###""%#.0g" % 100"###,
        r###""%#g" % 123.4"###,
        r###""%#.0f" % 1"###,
        r###""%#.0f" % 1.0"###,
        r###""%#.0f" % 5"###,
        r###""%#a" % 16.0"###,
        // `+`/space on negative b/o/x → sign-magnitude, not two's-complement.
        r###""%+b" % -10"###,
        r###""% o" % -10"###,
        r###""%+x" % -255"###,
        r###""%b" % -10"###,
        r###""%o" % -10"###,
        r###""%x" % -10"###,
        r###""%+8b" % -10"###,
        // %g and %G: shortest representation
        r###""%g" % 100.0"###,
        r###""%g" % 0.0001"###,
        r###""%g" % 123456.789"###,
        r###""%g" % 1.0e-5"###,
        r###""%G" % 100.0"###,
        r###""%G" % 1.0e-5"###,
        r###""%g" % 0.0"###,
        r###""%g" % 1.0"###,
        r###""%20.10g" % 1.23456789"###,
        // %B: binary uppercase
        r###""%B" % 10"###,
        r###""%#B" % 10"###,
        r###""%B" % 0"###,
        // %u: unsigned decimal
        r###""%u" % 42"###,
        r###""%u" % 0"###,
        r###""%10u" % 42"###,
        // %p: inspect
        r###""%p" % "hello""###,
        r###""%p" % 42"###,
        r###""%p" % nil"###,
        r###""%20p" % "hello""###,
        // %o: octal
        r###""%o" % 255"###,
        r###""%o" % 8"###,
        r###""%o" % 0"###,
        r###""%#o" % 255"###,
        r###""%#o" % 0"###,
        // # flag (alternate form)
        r###""%#x" % 255"###,
        r###""%#X" % 255"###,
        r###""%#o" % 255"###,
        r###""%#b" % 10"###,
        r###""%#B" % 10"###,
        // # flag on zero should not add prefix
        r###""%#x" % 0"###,
        r###""%#b" % 0"###,
        // space flag
        r###""% d" % 42"###,
        r###""% d" % -42"###,
        // plus flag
        r###""%+d" % 42"###,
        r###""%+d" % -42"###,
        r###""%+d" % 0"###,
        // left-align
        r###""%-10d" % 42"###,
        r###""%-10s" % "hi""###,
        // * dynamic width
        r###""%*d" % [10, 42]"###,
        r###""%*d" % [-10, 42]"###,
        // Negative numbers with %b, %o, %x (two's complement)
        r###""%b" % -1"###,
        r###""%o" % -1"###,
        r###""%x" % -1"###,
        r###""%b" % -10"###,
        r###""%o" % -10"###,
        r###""%x" % -10"###,
        r###""%X" % -10"###,
        // Scientific notation %e/%E
        r###""%e" % 1234.5"###,
        r###""%E" % 1234.5"###,
        r###""%.2e" % 1234.5"###,
        r###""%e" % 0.0"###,
        r###""%e" % -1234.5"###,
        r###""%+e" % 1234.5"###,
        r###""% e" % 1234.5"###,
        r###""%015.3e" % 1234.5"###,
        r###""%{name} is %{age}" % {name: "Alice", age: 30}"###,
        r###""%{x}" % {x: "hello"}"###,
        r###""%{a}-%{b}" % {a: 1, b: 2}"###,
    ]);
}

#[test]
fn string_format_overflow() {
    run_test_error(r##""%.25555555555555555555555555555555555555s" % "hello""##);
    run_test_error(r##""%25555555555555555555555555555555555555s" % "hello""##);
}

#[test]
fn string_encode_xml() {
    run_test_no_result_check(r###""hello".encode(xml: :attr)"###);
    run_test_no_result_check(r###""a&b<c>d".encode(xml: :attr)"###);
    run_test_no_result_check(r###""a&b<c>d".encode(xml: :text)"###);
    run_test_no_result_check(r###""plain".encode(xml: :text)"###);
}

/// Run `code` once and compare its value's `inspect` with `expected`,
/// which CRuby 4.0.9 with ruby/ruby#20626 (the snapshot answer to Ruby
/// Bug #22740) printed: the released 4.0.9 misses a change to the
/// receiver that keeps its length, so it is no oracle here.
fn run_test_following_20626(code: &str, expected: &str) {
    let v = run_test_no_result_check(&format!("(begin\n{code}\nend).inspect"));
    assert_eq!(expected, v.as_str());
}

/// A block (or a Hash default proc) that changes the receiver during
/// `scan` / `gsub` is `RuntimeError: "string modified"` — a new
/// length, and since ruby/ruby#20626 a same-length edit or one that
/// moves the buffer too; mutating a different String, or nothing,
/// is not. Expectations from CRuby 4.0.9 with that change applied.
#[test]
fn scan_gsub_string_modified() {
    run_test_following_20626(
        r##"
[
(begin; s="a b c".dup; s.scan(/\w/){ s << "x" }; :ok; rescue => e; e.class; end),
(begin; s="a b c".dup; s.gsub(/\w/){ s << "x"; "Q" }; :ok; rescue => e; e.class; end),
(begin; s="a b c".dup; s.gsub!(/\w/){ s << "x"; "Q" }; :ok; rescue => e; e.class; end),
(begin; s=("a "*30).dup; h=Hash.new{|_,_k| s<<"zz"; "Q"}; s.gsub(/\w/,h); :ok; rescue => e; e.class; end),
(begin; s=("a "*40).dup; s.gsub(/a/){ s << ("X"*200); "Q" }; :ok; rescue => e; e.class; end),
(begin; s="a b c".dup; s.scan(/\w/){ s[0]="Z" }; :ok; rescue => e; e.class; end),
(begin; s="a b c".dup; s.scan(/\w/){ s.upcase! }; :ok; rescue => e; e.class; end),
(begin; s=("a"*100).dup; s.gsub(/a/){ s.replace("b"*100); "Q" }; :ok; rescue => e; e.class; end),
(begin; s="a b c".dup; t=s.dup; s.scan(/\w/){ t << "x" }; :ok; rescue => e; e.class; end),
(begin; s="a b c".dup; s.scan(/\w/){ |m| m }; :ok; rescue => e; e.class; end),
(begin; s=("a"*20).dup; s.gsub(/a/){ s << "x"; s.chop!; "Q" }; :ok; rescue => e; e.class; end)
]
            "##,
        r#"[RuntimeError, RuntimeError, RuntimeError, RuntimeError, RuntimeError, RuntimeError, RuntimeError, RuntimeError, :ok, :ok, :ok]"#,
    );
}

#[test]
fn gsub_many_matches_linear() {
    // Regression for the O(N²) apply loop: many matches on a long
    // string must produce CRuby-identical output. Covers the
    // string-replacement, block, and hash forms (all three now go
    // through the single-forward-pass `RStringInner::splice_all`),
    // plus growing/shrinking/equal replacement widths and
    // interleaved unchanged spans.
    run_tests(&[
        r##"("a" * 500).gsub(/a/, "bb")"##,
        r##"("ab" * 400).gsub(/a/, "")"##,
        r##"("xay" * 300).gsub(/a/, "ZZZ")"##,
        r##"("a" * 500).gsub(/a/) { "bb" }"##,
        r##"("cat dog " * 200).gsub(/cat|dog/, "cat" => "C", "dog" => "D")"##,
        r##"s = "a" * 500; s.gsub!(/a/, "bb"); s"##,
        r##"("a,b,,c," * 100).gsub(/,/, "|")"##,
        r##"("é" * 200).gsub(/é/, "e")"##,
    ]);
}

#[test]
fn gsub() {
    run_tests(&[
        // A match inside the block (its own `gsub`) replaces `$~` for the
        // rest of the block, as in CRuby (the block shares the method's
        // frame, hence its `$~`), and the walk's own last match is what
        // is left behind once it is over.
        r##"
        res = ("ab1 cd2 ef3 " * 3000).gsub(/([a-z]+)(\d)/) {
          outer = [$1, $2]
          inner = $2.gsub(/\d/) { "<#{$&}>" }
          (outer + [$1, $2, inner]).join("-")
        }
        [res.size, res[0, 40], $~[0], $1, $2, $~.pre_match.size]
        "##,
        r##"
        res = "abcdefgdef".gsub(/def/, "!!")
        [res, $&, $']
        "##,
        r##"
        res = "2.5".gsub(".", ",")
        [res, $&, $']
        "##,
        r##"
        res = "abcdefgdddefjklefl".gsub(/d*ef/) {
            |matched| "+" + matched + "+"
        }
        [res, $&, $']
        "##,
    ]);
    run_test_error(
        r##"
        "abcdefgdef".gsub(/def/, 3)
        "##,
    );
    run_test_error(
        r##"
        "abcdefgdef".gsub(/def/, "!!", 1)
        "##,
    );
    run_test_error(
        r##"
        "abcdefgdddefjklefl".gsub(/d*ef/, 10) {
            |matched| "+" + matched + "+"
        }
        "##,
    );
    run_tests(&[
        r##"
        s = "abcdefghdefr"
        res = s.gsub!(/def/, "!!")
        [res, s, $&, $']
        "##,
        r##"
        s = "2.5.3..75841."
        res = s.gsub!(".", ",")
        [res, s, $&, $']
        "##,
        r##"
        s = "abcdefghdefr"
        res = s.gsub!(/def1/, "!!")
        [res, s, $&, $']
        "##,
        // backreference expansion in gsub
        r##"
        "abc-def-ghi".gsub(/(\w+)-(\w+)/, '\2-\1')
        "##,
        r##"
        "hello world".gsub(/(\w+)/, '[\1]')
        "##,
        // escaped backslash in gsub replacement
        r##"
        "abc".gsub(/b/, '\\\\')
        "##,
    ]);
}

#[test]
fn sub_group() {
    run_tests(&[
        r##""abcdefgdef".sub(/def/, "!!")"##,
        r##""2.5".sub(".", ",")"##,
        r##"
        "abcdefgdddefjklefl".sub(/d*ef/) {
            |matched| "+" + matched + "+"
        }
        "##,
        r##"
        s = "abcdefghdefr"
        s.sub!(/def/, "!!")
        "##,
        r##"
        s = "2.5.3..75841."
        s.sub!(".", ",")
        "##,
        r##"
        s = "abcdefghdefr"
        s.sub!(/def1/, "!!")
        "##,
        // backreference expansion in sub
        r##"
        "abc-def".sub(/(\w+)-(\w+)/, '\2-\1')
        "##,
        // escaped backslash in sub replacement
        r##"
        "abc".sub(/b/, '\\\\')
        "##,
        // \& and \0 → full match.
        r#""hello!".sub("he", '<\&>')"#,
        r#""hello!".sub("he", '<\0>')"#,
        // \` → pre-match, \' → post-match.
        r#""hello!".sub("l", '<\`>')"#,
        r#""hello!".sub("l", "<\\'>")"#,
        // \+ → highest-numbered participating capture.
        r#""hello!".sub(/(.)(.)/, '\+')"#,
        // \+ with no capture group expands to empty.
        r#""hello!".sub(/./, '\+')"#,
        // Trailing \ kept verbatim.
        r#""hello".sub(/./, 'hah\\')"#,
        // \k<name> for named captures.
        r#""hello".gsub(/(?<v>[aeiou])/, '<\k<v>>')"#,
        r#""hello".gsub(/(?<c>.)/, '\k<c>\k<c>')"#,
        // Hash#default fires for missing keys.
        r#"
        h = Hash.new { |_, k| "<#{k}>" }
        "abc".gsub(/./, h)
        "#,
        // Plain default value also works.
        r#"
        h = Hash.new("?")
        "abc".gsub(/./, h)
        "#,
        // Non-String value coerced via to_s.
        r#"
        "abc".gsub(/./, "a" => 1, "b" => 2, "c" => 3)
        "#,
        // The single-shot `String#sub` Hash path goes through
        // `RegexpInner::replace_one_hash`, which is independent
        // from the gsub variant — these cases exercise it.
        // Plain hit: only the *first* match is rewritten, the rest
        // of the string is preserved verbatim.
        r#""hello".sub(/l/, "l" => "L")"#,
        r#""hello".sub("l", "l" => "<L>")"#,
        // Missing key with no default → match is replaced with "".
        r#""hello".sub(/l/, "x" => "L")"#,
        // Hash#default value used for missing keys.
        r#"
            h = Hash.new("<missing>")
            "hello".sub(/l/, h)
            "#,
        // Hash#default_proc fires for missing keys (gets called
        // only once, since `sub` only replaces the first match).
        r#"
            calls = 0
            h = Hash.new do |_, k|
              calls += 1
              "<#{k}>"
            end
            result = "hello".sub(/l/, h)
            [result, calls]
            "#,
        // Non-String value is coerced via Object#to_s before
        // being inserted.
        r#""hello".sub(/l/, "l" => 7)"#,
        // The `!` variant follows the same path and reports
        // whether the receiver actually changed.
        r#"
            s = "hello"
            r = s.sub!(/l/, "l" => "L")
            [r, s]
            "#,
        // No match: receiver unchanged, `sub!` returns nil.
        r#"
            s = "hello"
            r = s.sub!(/z/, "z" => "Z")
            [r, s]
            "#,
        // Empty match between non-empty matches must be observed
        // (CRuby gsub of `[a-z\d]*` against "¿por qué?" yields the
        // 10-char `"*¿** **é*?*"`).
        r#""¿por qué?".gsub(/([a-z\d]*)/, "*")"#,
    ]);
}

#[test]
fn count_delete_squeeze_ascii_only_in_a_walked_encoding() {
    // An ASCII-only receiver in an encoding monoruby walks itself, with
    // ASCII sets: every byte is its own character, so the byte paths
    // are the per-character ones and no codepoint sets are built.
    run_test(
        r##"
        s = "abcabc".force_encoding("Windows-31J")
        [s.count("a"), s.count("a-c", "^b"), s.delete("a"), s.delete("a", "b"),
         s.squeeze("b"), s.squeeze, s.delete("a").encoding.to_s]
        "##,
    );
}

#[test]
fn byte_paths_on_an_empty_string_of_a_wide_encoding() {
    // #2802: an empty string is ASCII-only in every encoding, so the
    // byte paths take it also where the encoding is not
    // ASCII-compatible. `squeeze` without a set (and with two) and the
    // default pad of `ljust` / `rjust` / `center` aborted there on a
    // debug assertion.
    run_test(
        r##"
        %w[UTF-16LE UTF-16BE UTF-32LE UTF-32BE UTF-16 UTF-32 ISO-2022-JP UTF-7].map do |e|
          [
            ->(s) { s.squeeze }, ->(s) { s.squeeze! }, ->(s) { s.squeeze("a") },
            ->(s) { s.squeeze("a", "a-c") }, ->(s) { s.ljust(3) }, ->(s) { s.rjust(3) },
            ->(s) { s.center(3) }, ->(s) { s.ljust(0) }, ->(s) { s.ljust(3, "a") },
            ->(s) { s.delete("a") }, ->(s) { s.tr("a", "b") }, ->(s) { s.tr_s("a", "b") },
            ->(s) { s.upcase }, ->(s) { s.swapcase }, ->(s) { s.capitalize },
          ].map do |f|
            # Case mapping refuses the dummy encodings.
            r = begin
              f.("".dup.force_encoding(e))
            rescue Encoding::CompatibilityError => ex
              :refused
            end
            r.is_a?(String) ? [r.bytes, r.encoding.to_s] : r
          end
        end
        "##,
    );
}

#[test]
fn delete() {
    run_tests(&[
        r##""abcdefg".delete("b")"##,
        r##""abcdefg".delete("b", "c")"##,
        r##""abcdefg".delete("b", "c", "d")"##,
        r##""abcdefg".delete("b", "c", "d", "e")"##,
        r##""abcdefg".delete("b", "c", "d", "e", "f")"##,
        r##""abcdefg".delete("b", "c", "d", "e", "f", "g")"##,
        r##""abcdefg".delete("bcd")"##,
        r##""abcdefg".delete("bcd", "efg")"##,
        r##""123456789".delete("2378")"##,
        r##""123456789".delete("2-8", "^4-6")"##,
        r##""12345-6789".delete("-8")"##,
        r##""12345-6789".delete("8-")"##,
        r##""12345-6789".delete("--")"##,
        r##""12345-6789".delete("---")"##,
        r##""345678-\\".delete("3\-6")"##,
        r##""345678-\\".delete("3\\\-6")"##,
        r##""345678-\\".delete("3\\-6")"##,
        r##""345678-\\".delete("3\\")"##,
    ]);
    run_test_error(r##""abcd".delete"##);
    run_test_error(r##""abcd".delete("d-a")"##);
}

#[test]
fn strip_character_selectors() {
    // Ruby 4.0 gave the strip family the same `tr`-style selector
    // arguments `#count` / `#delete` / `#squeeze` / `#tr` take:
    // several arguments intersect, `^` negates, `a-z` is a range,
    // `\\` escapes, and the bang forms answer nil when nothing was
    // removed.
    run_test_once(
        r##"(f=->(m, s, *a){ begin; v = s.dup.send(m, *a); v.nil? ? nil : [v, v.encoding.name]; rescue => e; [e.class.to_s, e.message]; end }; [
              f.call(:strip, "  hello  ", "lo "),
              f.call(:strip, "xxhelloxx", "x"),
              f.call(:strip, "hello", "a-y"),
              f.call(:lstrip, "hello", "a-y"),
              f.call(:rstrip, "hello", "^l"),
              f.call(:strip, "hello", "le", "el"),
              f.call(:strip, "hello", "h", "e"),
              f.call(:strip, "hhello", "h"),
              f.call(:strip, "aabbcc", "^b"),
              f.call(:strip, "  hello  ", ""),
              f.call(:strip, "hello", "\\\\"),
              f.call(:strip, "a-b-c", "\\-"),
              f.call(:strip, "^hello^", "^"),
              f.call(:strip, "\u3042\u3044\u3046hello\u3042\u3044\u3046", "\u3042-\u3046"),
              f.call(:strip, "", "x"),
              f.call(:strip, "xxx", "x"),
              f.call(:lstrip, "xxx", "x"),
              f.call(:rstrip, "xxx", "x"),
              f.call(:strip!, "xxhixx", "x"),
              f.call(:strip!, "hi", "x"),
              f.call(:lstrip!, "hi", "x"),
              f.call(:rstrip!, "hi", "x"),
              f.call(:strip, "  hi  ".encode("US-ASCII"), " "),
              f.call(:strip, "\xff\xfe\xff".b, "\xff".b),
              f.call(:strip, "hello", 1),
              f.call(:strip, "hello", nil),
              f.call(:strip, "\u3042", "a".encode("EUC-JP")),
              f.call(:strip, "\u3042", "\u3042".encode("EUC-JP")),
              f.call(:lstrip, "\xDFabc", "a"),
              f.call(:rstrip, "abc\xDF", "c"),
              f.call(:strip, "\xDFabc", "a"),
              f.call(:strip, "abc\xDF", "c"),
            ])"##,
    );
}

#[test]
fn broken_receiver_is_refused_in_its_own_encoding() {
    // CRuby refuses character work on a receiver that is broken
    // *under its own encoding*. monoruby's guard was `regex_view`'s
    // UTF-8 check, so an EUC-JP / Shift_JIS / Emacs-Mule receiver
    // walked on and answered for bytes that are not characters in
    // it. The message names the receiver's encoding, and the
    // case-mapping family words it differently (`rb_str_casemap`).
    run_test_once(
        r##"(f=->(enc, &b){ s = [0x41, 0x80, 0x42].pack("C*").force_encoding(enc); begin; v = b.call(s); v.is_a?(String) ? v.bytes : v; rescue => e; [e.class.to_s, e.message]; end }; ["UTF-8", "EUC-JP", "Shift_JIS", "Emacs-Mule"].map { |enc| [
              enc,
              f.call(enc) { |s| s.count("A-Z") },
              f.call(enc) { |s| s.delete("A") },
              f.call(enc) { |s| s.dup.delete!("A") },
              f.call(enc) { |s| s.squeeze },
              f.call(enc) { |s| s.squeeze("A") },
              f.call(enc) { |s| s.dup.squeeze! },
              f.call(enc) { |s| s.tr("A", "z") },
              f.call(enc) { |s| s.dup.tr!("A", "z") },
              f.call(enc) { |s| s.tr_s("A", "z") },
              f.call(enc) { |s| s.dup.tr_s!("A", "z") },
              f.call(enc) { |s| s.split },
              f.call(enc) { |s| s.split("") },
              f.call(enc) { |s| s.split(" ") },
              f.call(enc) { |s| s.split(/A/) },
              f.call(enc) { |s| s =~ /A/ },
              f.call(enc) { |s| s.match(/A/) ? 1 : 0 },
              f.call(enc) { |s| s.match?(/A/) },
              f.call(enc) { |s| s.scan(/A/) },
              f.call(enc) { |s| s.sub(/A/, "z") },
              f.call(enc) { |s| s.gsub(/A/, "z") },
              f.call(enc) { |s| s.index(/B/) },
              f.call(enc) { |s| s[/A/] },
              f.call(enc) { |s| s.partition(/A/) },
              f.call(enc) { |s| s.start_with?(/A/) },
              f.call(enc) { |s| s.upcase },
              f.call(enc) { |s| s.downcase },
              f.call(enc) { |s| s.swapcase },
              f.call(enc) { |s| s.capitalize },
              f.call(enc) { |s| s.dup.upcase! },
              f.call(enc) { |s| s.dup.capitalize! },
              f.call(enc) { |s| s.casecmp?("a\x80b") },
            ] })"##,
    );
}

#[test]
fn strip_selector_object_and_frozen() {
    // A `#to_str` argument is accepted, a frozen receiver raises
    // even when nothing would be removed, and a subclass answers a
    // plain String — the same contract the no-selector form has.
    run_test_once(
        r##"(o=Object.new; def o.to_str; "h"; end; c=Class.new(String); f=->(&b){ begin; v=b.call; v.is_a?(String) ? [v, v.encoding.name] : v; rescue => e; [e.class.to_s, e.message]; end }; [
              f.call { "hhellohh".strip(o) },
              f.call { "hello".freeze.strip!("x") },
              f.call { "hello".freeze.strip! },
              f.call { c.new("  hi  ").strip(" ").class == String },
              f.call { c.new("  hi  ").strip.class == String },
              f.call { "  hi  ".strip(" ", " ") },
            ])"##,
    );
}

#[test]
fn selector_argument_encoding_compatibility() {
    // CRuby's `rb_enc_check` runs between the receiver and every
    // `tr`-style selector before any set is parsed, so a set whose
    // encoding does not combine with the receiver's raises — in the
    // whole family, `#tr`'s replacement set included. A 7-bit
    // receiver combines with anything, so it still answers.
    run_test_once(
        r##"(e="\u3042".encode("EUC-JP"); f=->(&b){ begin; v=b.call; v.is_a?(String) ? [v.bytes, v.encoding.name] : v; rescue => x; [x.class.to_s, x.message]; end }; [
              f.call { "\u3042".count(e) }, f.call { "\u3042".count("a", e) },
              f.call { "\u3042".delete(e) }, f.call { "\u3042".delete!(e) },
              f.call { "\u3042".squeeze(e) }, f.call { "\u3042".squeeze!(e) },
              f.call { "\u3042".tr(e, "x") }, f.call { "\u3042".tr("a", e) },
              f.call { "\u3042".tr_s(e, "x") }, f.call { "\u3042".tr_s("a", e) },
              f.call { "\u3042".strip(e) }, f.call { "\u3042".lstrip(e) },
              f.call { "abc".count(e) }, f.call { "abc".delete(e) },
              f.call { "abc".count("a".encode("EUC-JP")) },
            ])"##,
    );
}

#[test]
fn broken_receiver_still_answers_where_cruby_does() {
    // The methods CRuby serves on broken bytes keep answering: the
    // guard is about character work, and `#length` / `#reverse` /
    // `#index` with a String / `#center` / `#dump` / `#chars` /
    // `#each_char` / `#scrub` / `#valid_encoding?` / `#ord` /
    // `#sum` / `#casecmp` walk bytes or already handle the broken
    // case.
    run_test_once(
        r##"(f=->(enc, &b){ s = [0x41, 0x80, 0x42].pack("C*").force_encoding(enc); begin; v = b.call(s); v.is_a?(String) ? v.bytes : v; rescue => e; [e.class.to_s, e.message]; end }; ["UTF-8", "EUC-JP", "Shift_JIS", "Emacs-Mule", "ASCII-8BIT"].map { |enc| [
              enc,
              f.call(enc) { |s| s.length },
              f.call(enc) { |s| s.reverse },
              f.call(enc) { |s| s.index("B") },
              f.call(enc) { |s| s.center(6) },
              f.call(enc) { |s| s.dump },
              f.call(enc) { |s| s.chars.map(&:bytes) },
              f.call(enc) { |s| s.each_char.to_a.map(&:bytes) },
              f.call(enc) { |s| s.scrub.bytes },
              f.call(enc) { |s| s.valid_encoding? },
              f.call(enc) { |s| s.ord },
              f.call(enc) { |s| s.sum },
              f.call(enc) { |s| s.casecmp("a\x80b") },
              f.call(enc) { |s| s.end_with?("B") },
              f.call(enc) { |s| s.partition("A").map(&:bytes) },
              f.call(enc) { |s| s.chomp("B").bytes },
              f.call(enc) { |s| s.ljust(5).bytes },
            ] })"##,
    );
}

#[test]
fn char_head_rejects_a_byte_that_starts_nothing() {
    // A byte that begins no character is still cut as a one-byte
    // character by `iter_char_bytes`, so `#chars` gives it a head —
    // but CRuby's boundary test does not, and each encoding draws
    // the line differently (#1487).
    run_test_once(
        r##"(f=->(a, enc, n){ s = a.pack("C*").dup.force_encoding(enc);
                 t = n.pack("C*").dup.force_encoding(enc);
                 [s.end_with?(t), s.start_with?(t), s.delete_suffix(t).bytes, s.delete_prefix(t).bytes] }; [
              f.call([0x38, 0xAF, 0xAA, 0x8B, 0x57], "EUC-JP", [0x8B, 0x57]),
              f.call([0x38, 0x8B, 0x57], "EUC-JP", [0x8B, 0x57]),
              f.call([0x8B, 0x57], "EUC-JP", [0x8B, 0x57]),
              f.call([0x38, 0xA1, 0xA1, 0x8B, 0x57], "EUC-JP", [0x8B, 0x57]),
              f.call([0x38, 0xA1, 0x41], "EUC-JP", [0xA1, 0x41]),
              f.call([0x38, 0x8E, 0x41], "EUC-JP", [0x8E, 0x41]),
              f.call([0x38, 0x8E, 0xA1], "EUC-JP", [0x8E, 0xA1]),
              f.call([0x38, 0x8F, 0xA1, 0x41], "EUC-JP", [0xA1, 0x41]),
              f.call([0x38, 0x80, 0x41], "Shift_JIS", [0x80, 0x41]),
              f.call([0x38, 0x81, 0x41], "Shift_JIS", [0x81, 0x41]),
              f.call([0x38, 0x81, 0x20], "Shift_JIS", [0x81, 0x20]),
              f.call([0x38, 0x9E, 0x41], "Emacs-Mule", [0x9E, 0x41]),
              f.call([0x38, 0x91, 0x41], "Emacs-Mule", [0x91, 0x41]),
            ])"##,
    );
}

#[test]
fn prefix_and_suffix_round_the_boundary_opposite_ways() {
    // CRuby rounds a prefix forward (`rb_enc_right_char_head`) and a
    // suffix backward (`rb_enc_left_char_head`), so on a broken
    // receiver the two disagree: a byte that begins nothing does not
    // block a prefix match, but does block a suffix one — and a run
    // of continuation bytes longer than one character blocks both,
    // which a forward walk would not catch (#1487).
    run_test_once(
        r##"(f=->(a, enc, k){ s = a.pack("C*").dup.force_encoding(enc);
                 t = a[0, k].pack("C*").dup.force_encoding(enc);
                 u = a[k..].pack("C*").dup.force_encoding(enc);
                 [s.start_with?(t), s.end_with?(u), s.delete_prefix(t).bytes] }; [
              f.call([0x57, 0x39, 0x6B, 0xA3], "UTF-8", 3),
              f.call([0x57, 0x00, 0x80, 0x41], "UTF-8", 2),
              f.call([0x57, 0x80, 0x80, 0x41], "UTF-8", 2),
              f.call([0x57, 0xE3, 0x81, 0x82], "UTF-8", 2),
              f.call([0x57, 0x39, 0x80, 0x80, 0x41], "UTF-8", 3),
              f.call([0x38, 0x38, 0x80, 0x41], "EUC-JP", 2),
              f.call([0x38, 0x38, 0xA1, 0x41], "EUC-JP", 2),
              f.call([0x38, 0x38, 0x9E, 0x41], "Emacs-Mule", 2),
              f.call([0x38, 0x9E, 0x9E, 0x41], "Emacs-Mule", 2),
              f.call([0x38, 0x38, 0x80, 0x41], "Shift_JIS", 2),
              f.call([0x38, 0x81, 0x41, 0x42], "Shift_JIS", 2),
            ])"##,
    );
}

#[test]
fn valid_receivers_keep_their_boundaries() {
    // The boundary rules only ever bite on a broken receiver: a
    // well-formed one answers as it always did, and a match inside a
    // multibyte character is still refused.
    run_test_once(
        r##"(f=->(s, t){ [s.start_with?(t), s.end_with?(t), s.include?(t), s.index(t),
                             s.delete_prefix(t).bytes, s.delete_suffix(t).bytes] };
               g=->(s, e){ s.encode(e) }; [
              f.call("abc", "ab"), f.call("abc", "bc"), f.call("abc", "b"),
              f.call("あいう", "あ"), f.call("あいう", "う"), f.call("あいう", "い"),
              f.call(g.call("あいう", "EUC-JP"), g.call("あ", "EUC-JP")),
              f.call(g.call("あいう", "EUC-JP"), g.call("う", "EUC-JP")),
              f.call(g.call("アイウ", "Shift_JIS"), g.call("ア", "Shift_JIS")),
              f.call(g.call("アイウ", "Shift_JIS"), g.call("ウ", "Shift_JIS")),
              f.call("あ".b, "\xE3".b),
            ])"##,
    );
}

#[test]
fn broken_receiver_yields_its_lines() {
    // Splitting a line off is a byte operation in CRuby, so a
    // receiver broken in its own encoding still yields its lines —
    // including UTF-8 and US-ASCII, which used to go through a
    // `regex_view()` that cannot decode them (#1455).
    run_test_once(
        r##"(f=->(enc, &b){ s = "A\xFF\nB\r\nC\n\nD".dup.force_encoding(enc); begin; v = b.call(s); v.is_a?(Array) ? v.map(&:bytes) : v; rescue => e; [e.class.to_s, e.message]; end }; ["UTF-8", "US-ASCII", "EUC-JP", "Shift_JIS", "ASCII-8BIT", "ISO-8859-1"].map { |enc| [
              enc,
              f.call(enc) { |s| s.lines },
              f.call(enc) { |s| s.lines(chomp: true) },
              f.call(enc) { |s| s.lines("B") },
              f.call(enc) { |s| s.lines("") },
              f.call(enc) { |s| s.lines(nil) },
              f.call(enc) { |s| s.each_line.to_a },
              f.call(enc) { |s| a = []; s.each_line { |l| a << l }; a },
              f.call(enc) { |s| s.each_line("\r\n").to_a },
            ] })"##,
    );
}

#[test]
fn broken_us_ascii_takes_the_byte_path() {
    // CRuby's `single_byte_optimizable` exemption: a US-ASCII
    // receiver has no character wider than a byte, so `#tr`,
    // `#squeeze`, `#casecmp?` and the case-mapping family answer on
    // its bytes instead of refusing a broken one (#1455). BINARY
    // and ISO-8859-1 are the same shape and were already right;
    // UTF-8 is the one that still refuses.
    run_test_once(
        r##"(f=->(enc, &b){ s = "A\xFFB".dup.force_encoding(enc); begin; v = b.call(s); v.is_a?(String) ? v.bytes : v; rescue => e; [e.class.to_s, e.message]; end }; ["US-ASCII", "ASCII-8BIT", "ISO-8859-1", "UTF-8"].map { |enc| [
              enc,
              f.call(enc) { |s| s.upcase },
              f.call(enc) { |s| s.downcase },
              f.call(enc) { |s| s.swapcase },
              f.call(enc) { |s| s.capitalize },
              f.call(enc) { |s| s.casecmp?("a\xFFb".dup.force_encoding(enc)) },
              f.call(enc) { |s| s.casecmp("a\xFFb".dup.force_encoding(enc)) },
              f.call(enc) { |s| s.squeeze },
              f.call(enc) { |s| s.squeeze("A") },
              f.call(enc) { |s| s.tr("A", "z") },
              f.call(enc) { |s| s.tr_s("A", "z") },
              f.call(enc) { |s| s.count("A") },
              f.call(enc) { |s| s.delete("A") },
            ] })"##,
    );
}

#[test]
fn casecmp_p_refuses_a_broken_multibyte_receiver() {
    // Folding is case mapping wherever a character can span more
    // than one byte, so EUC-JP and Shift_JIS get `rb_str_casemap`'s
    // wording — they take the byte comparison, but are not exempt
    // from the check the way a single-byte receiver is (#1455).
    run_test_once(
        r##"(f=->(enc, bytes){ s = bytes.pack("C*").force_encoding(enc); begin; s.casecmp?(s); rescue => e; [e.class.to_s, e.message]; end }; [
              f.call("EUC-JP", [0x41, 0xFF, 0x42]),
              f.call("EUC-JP", [0x61, 0xE3, 0x81, 0x82, 0x62]),
              f.call("Shift_JIS", [0x41, 0xFF, 0x42]),
              f.call("Emacs-Mule", [0x41, 0xFF, 0x42]),
              f.call("EUC-JP", [0x41, 0xA1, 0xA1, 0x42]),
              f.call("Shift_JIS", [0x41, 0x82, 0xA0, 0x42]),
            ])"##,
    );
}

#[test]
fn strip() {
    run_tests(&[
        r##""  abc  \r\n".strip"##,
        r##""abc\n".strip"##,
        r##""  abc".strip"##,
        r##""abc".strip"##,
        r##""  \0  abc  \0".strip"##,
        r##""  abc\n".lstrip"##,
        r##""\t abc\n".lstrip"##,
        r##""abc\n".lstrip"##,
        r##"
        str = "abc\n"
        str.strip
        str
        "##,
        r##"
        str = "  abc\r\n"
        [str.strip!, str]
        "##,
        r##"
        str = "abc"
        [str.strip!, str]
        "##,
        r##"
        str = "  \0  abc  \0"
        [str.strip!, str]
        "##,
        r##"
        str = "abc\n"
        str.lstrip
        str
        "##,
        r##"
        str = "  abc\r\n"
        [str.lstrip!, str]
        "##,
        r##"
        str = "abc"
        [str.lstrip!, str]
        "##,
        r##"
        str = "  \0  abc  \0"
        [str.lstrip!, str]
        "##,
        r##""  abc\n".rstrip"##,
        r##""  abc \t\r\n\0".rstrip"##,
        r##""  abc".rstrip"##,
        r##""  abc\0 ".rstrip"##,
        r##"
        str = "abc\n"
        str.rstrip
        str
        "##,
        r##"
        str = "  abc\r\n"
        [str.rstrip!, str]
        "##,
        r##"
        str = "abc"
        [str.rstrip!, str]
        "##,
        r##"
        str = "  \0  abc  \0"
        [str.rstrip!, str]
        "##,
    ]);
}

#[test]
fn scan_index_group() {
    run_tests(&[
        r##"
        res = "foobar".scan(/../)
        [res, $&, $']
        "##,
        r##"
        res = "foobar".scan("o")
        [res, $&, $']
        "##,
        r##"
        res = "foobarbazfoobarbaz".scan(/ba./)
        [res, $&, $']
        "##,
        r##"
        a = []
        res = "foobarbazfoobarbaz".scan(/ba./) {|s| a << s.upcase }
        [res, a, $&, $']
        "##,
        r##"
        a = []
        "hello world hello".scan(/hel+o/) {|s| a << $& }
        a
        "##,
        r##"
        a = []
        "abc def ghi".scan(/\w+/) {|m| a << [$&, m] }
        a
        "##,
        r##"
        "nothing".scan(/xyz/) {|s| }
        $&
        "##,
        r##"
        "abc-def-ghi".scan(/(.)-(.)/)
        "##,
        r##"
        "test".scan(/(z)?e/)
        "##,
        // Zero-width matches CRuby yields but `captures_iter` dropped:
        // the empty match at end-of-string after a non-empty one
        // (`(?~foo)`), and the empties between/around non-empty runs.
        r##"[Regexp.new("(?~foo)"), /[^,]*/, /x?/, /\w*/].map { |re| "foo".scan(re) }"##,
        r##""a,b,,c".scan(/[^,]*/)"##,
        r##"r = []; "foo".scan(Regexp.new("(?~foo)")) { |m| r << m }; [r, $&]"##,
        // $~ after a block scan is the last scan match (nil if none),
        // even when the block clobbers it.
        r##""hello".scan(/./) { "ok".match(/./) }; [$~[0], $~.string]"##,
        r##""hello.".scan("l") { }; [$~.begin(0), $~[0]]"##,
        // Empty matches on a multibyte string advance by one scalar, not
        // one byte (the char-boundary loop in both scan forms).
        r##""あいう".scan(//)"##,
        r##"r = []; "あいう".scan(//) { |m| r << m }; r"##,
        // Block form with multiple capture groups (the `len =>` arm).
        r##"r = []; "aXbXc".scan(/(.)(X)/) { |a, b| r << [a, b] }; r"##,
        r##"r = []; "あXいXう".scan(/(.)(X)/) { |a, b| r << [a, b] }; r"##,
        r##"
        "abcdefgdddefjklefl".match(/d*ef/) {
            |matched| matched.to_s
        }
        "##,
        r##"'hoge hige hege bar'.match('h.ge', 0)[0]"##,
        r##"'hoge hige hege bar'.match('h.ge', 1)[0]"##,
        r##"'hoge 髭男 hege bar'.match('髭.', 5)[0]"##,
        r##"'髭女 髭男 髭面 髭剃'.match('髭.', 5)[0]"##,
        r##""Ruby".match?(/R.../)"##,
        r##""Ruby".match?(/R.../, 1)"##,
        r##""Ruby".match?(/P.../)"##,
        // match with negative position returns nil
        r##""hello".match(/ell/, -10)"##,
        r##""本日は快晴なり".length"##,
        r##""本日はsunnyなり".length"##,
        r##""本日は快晴なり".bytesize"##,
        r##""本日はsunnyなり".bytesize"##,
        r##""超時空要塞".index(/時/)"##,
        r##""超時空要塞".index(/海/)"##,
        r##""超時空要塞".index(/時/, 3)"##,
        r##""超時空要塞".index(/時/, 30)"##,
        r##""超時空要塞".index(/時/, -30)"##,
        r##""超時空要塞".index(/時/, -3)"##,
        r##""超時空要塞".index(/時/, -4)"##,
        r##""超時空要塞".index(/時/, -4.0)"##,
        r##""astrochemistry".rindex("str")"##,
        r##""character".rindex(?c)"##,
        r##""regexprindex".rindex(/e.*x/, 2)"##,
        r##""foobarfoobar".rindex("bar", 6)"##,
        r##""foobarfoobar".rindex("bar", -6)"##,
        r##""windows".rindex("w", 100)"##,
        r##""windows".rindex("w", -100)"##,
        r##""windows".rindex("w", -1)"##,
        r##""windows".rindex("w", -3)"##,
        r##""windows".rindex("w", -8)"##,
        r##""".rindex("")"##,
        r##""".rindex(".")"##,
        r##""超時空要塞超時空要塞超時空要塞".index(/時/, 11)"##,
        r##""超時空要塞超時空要塞超時空要塞".index(/時/, 1)"##,
        r##""超時空要塞超時空要塞超時空要塞".index(/時/, 0)"##,
    ]);
}

#[test]
fn ljust() {
    run_tests(&[
        r##""戦闘妖精".ljust 11"##,
        r##""戦闘妖精".ljust 11,"$""##,
        r##""戦闘妖精".ljust 11,"123""##,
    ]);
    run_test_error(r##""戦闘妖精".ljust"##);
    run_test_error(r##""戦闘妖精".ljust 8, """##);
}

#[test]
fn rjust() {
    run_tests(&[
        r##""戦闘妖精".rjust 11"##,
        r##""戦闘妖精".rjust 11,"$""##,
        r##""戦闘妖精".rjust 11,"123""##,
    ]);
    run_test_error(r##""戦闘妖精".rjust"##);
    run_test_error(r##""戦闘妖精".rjust 8, """##);
}

#[test]
fn with() {
    run_tests(&[
        r##""string".start_with?("str")"##,
        r##""string".start_with?("ing")"##,
        r##""string".start_with?("jng", "hng", "ing")"##,
        // Regexp argument
        r##""string".start_with?(/str/)"##,
        r##""string".start_with?(/ing/)"##,
        r##""hello".delete_prefix("hel")"##,
        r##""hello".delete_prefix("her")"##,
        r##"s = "hello"; [s.delete_prefix!("hel"), s]"##,
        r##"s = "hello"; [s.delete_prefix!("her"), s]"##,
        r##""string".end_with?("str")"##,
        r##""string".end_with?("ing")"##,
        r##""string".end_with?("jng", "hng", "ing")"##,
        // Explicit UTF-8 string with force_encoding: boundary check works
        r#""\xC3\xA9".force_encoding("UTF-8").end_with?("\xA9".force_encoding("UTF-8"))"#,
        r#""\xC3\xA9".force_encoding("UTF-8").start_with?("\xC3".force_encoding("UTF-8"))"#,
        // start_with? with Regexp sets/clears $~
        r#""test-123".start_with?(/test/); $~[0]"#,
        r#""test-123".start_with?(/xxx/); $~"#,
        // Binary string start_with?/end_with?
        r#""\xC3".b.start_with?("\xC3".b)"#,
        r#""\xC3".b.end_with?("\xC3".b)"#,
        r##""string".include?("str")"##,
        r##""string".include?("ing")"##,
        r##""string".include?("ingi")"##,
        // start_with? UTF-8 character boundary check
        r#""\xC3\xA9".start_with?("\xC3")"#,
        // end_with? UTF-8 character boundary check
        r#""\xC3\xA9".end_with?("\xA9")"#,
        r#""\xe3\x81\x82".end_with?("\x82")"#,
    ]);

    run_test_error(r##""string".start_with?("jng", 3, "ing")"##);
    run_test_error(r##""string".end_with?("jng", 3, "ing")"##);
    // end_with? with Regexp raises TypeError
    run_test_error(r#""hello".end_with?(/lo/)"#);
}

#[test]
fn lines_keeps_its_separators_bytes() {
    // The separator used to be read through a Rust `String`, so a
    // Shift_JIS one arrived as replacement characters and matched
    // nothing. It is searched for in the receiver's own bytes now,
    // and an encoding it cannot be read against is the same
    // `Encoding::CompatibilityError` `#split` already raises
    // (#1502).
    run_test_once(
        r#"
              def sj(s) = s.dup.force_encoding("Shift_JIS")
              r = sj("X\x82bY")
              u = "aあb"
              [
                r.lines(sj("\x82b")).map(&:bytes),
                r.lines(sj("\x82b"), chomp: true).map(&:bytes),
                sj("a\x82\xa0b").lines(sj("\x82\xa0")).map(&:bytes),
                (r.lines("あ") rescue $!.class.name),
                (r.lines("\xff".dup.force_encoding("ASCII-8BIT")) rescue $!.class.name),
                (u.lines(sj("\x82\xa0")) rescue $!.class.name),
                u.lines("b".dup.force_encoding("ASCII-8BIT")).map(&:bytes),
              ]
            "#,
    );
}

#[test]
fn lines_chomps_the_default_separator_either_way() {
    // `rb_str_enumerate_lines` takes the same branch for an
    // explicit `"\n"` as for the default one, so `chomp` removes
    // the `\r` in front of it — and a bare `\r` that ends the
    // receiver is not a line terminator, so it stays. A `nil`
    // separator makes the whole receiver one line, which
    // `rb_ary_push`es even when it is empty (#1502).
    run_test_once(
        r#"
              [
                ["".lines, "".lines(nil), "".lines(""), "".lines("x"), "".each_line(nil).to_a],
                ["a".lines(nil), "a\n".lines(nil), "a".lines(nil, chomp: true)],
                ["a\r".lines("\n", chomp: true), "a\r\n".lines("\n", chomp: true),
                 "a\r\nb".lines("\n", chomp: true), "a\rb\r".lines("\n", chomp: true)],
                ["a\r\n".lines(chomp: true), "a\r".lines(chomp: true)],
                ["ab".lines("b", chomp: true), "a\rb".lines("b", chomp: true)],
              ]
            "#,
    );
}

#[test]
fn lines_does_not_cut_a_character_in_half() {
    // In Shift_JIS a trail byte can be an ASCII letter, so a
    // one-character separator can match in the middle of a
    // character. CRuby notices and then advances its *line start*
    // past the hit, throwing the text before it away — `"X\x82bY"`
    // comes back as `["Y"]` there, and the third case comes back
    // empty. monoruby steps over the hit and the line runs on, so
    // nothing is lost; this is a **deliberate divergence** (#1502),
    // which is why it is not compared against the oracle.
    //
    // `#index` / `#include?` / `#scan` agree that the separator is
    // not there; `#split` and `#scan` raise on a broken one, where
    // `#lines` answers one line.
    run_test_no_result_check(
        r##"
              def sj(s) = s.dup.force_encoding("Shift_JIS")
              got = [
                sj("X\x82bY").lines("b").map(&:bytes),
                sj("\x82b\x82bX").lines("b").map(&:bytes),
                sj("a\xE3\x81\x82b").lines("b").map(&:bytes),
                sj("a\x82bc").lines("bc").map(&:bytes),
                sj("\x82\xa0\x82\xa1").lines(sj("\x82")).map(&:bytes),
                sj("").lines(sj("\x82")).map(&:bytes),
              ]
              want = [
                [[88, 130, 98, 89]],
                [[130, 98, 130, 98, 88]],
                [[97, 227, 129, 130, 98]],
                [[97, 130, 98, 99]],
                [[130, 160, 130, 161]],
                [],
              ]
              raise "#{got.inspect} != #{want.inspect}" unless got == want
              # The rest of the family on the same receiver and needle.
              r = sj("X\x82bY")
              raise unless r.index("b").nil?
              raise unless r.include?("b") == false
              raise unless r.scan("b") == []
            "##,
    );
}

#[test]
fn lines_paragraph_mode() {
    // Paragraph mode (empty separator). Differential against CRuby:
    // leading newline runs form their own `"\n\n"` paragraph, a lone
    // leading newline stays attached, runs of 3+ keep only two, and
    // the final (end-of-string) paragraph is never chomped.
    run_tests(&[
        r##""\n\nlead\n\nbody".lines("")"##,
        r##""\n\n\nfoo".lines("")"##,
        r##""\nx\n\ny".lines("")"##,
        r##""\n\n".lines("")"##,
        r##""body\n\nmore".lines("")"##,
        r##""\nfoo".lines("")"##,
        r##""foo\n\n\n\nbar".lines("")"##,
        r##""".lines("")"##,
        r##""\n".lines("")"##,
        r##""\n\n\n".lines("")"##,
        r##""a\n\n\n\nb\n\nc".lines("")"##,
        r##""\n\nabc".lines("")"##,
        r##""x\ny\n\nz".lines("")"##,
        r##""\n\n\n\nq".lines("")"##,
        // chomp: trailing `\n\n` terminator removed, but a lone
        // trailing `\n` on the final paragraph survives.
        r##""\n\nlead\n\nbody".lines("", chomp: true)"##,
        r##""\nx\n\ny".lines("", chomp: true)"##,
        r##""\n\n\n".lines("", chomp: true)"##,
        r##""abc\n".lines("", chomp: true)"##,
        r##""abc\n\n".lines("", chomp: true)"##,
        r##""\n\n\n\nq".lines("", chomp: true)"##,
        // each_line parity (block form goes through the same path).
        r##"r = []; "\n\nlead\n\nbody".each_line("") { |p| r << p }; r"##,
        r##"r = []; "abc\n".each_line("", chomp: true) { |p| r << p }; r"##,
    ]);
}

#[test]
fn lines_scan_chars_cow() {
    // lines / each_line return zero-copy shared (CoW) line views;
    // scan returns shared match views; chars classify their code
    // range up front. Verify CRuby-identical results, snapshot
    // semantics (a block mutating the receiver mid-iteration does not
    // disturb the already-built views), and CoW mutation isolation.
    run_tests(&[
        // lines: separators, chomp, paragraph mode, multibyte
        r##"(("x"*40 + "\n") * 20).lines.length"##,
        r##""a\nb\nc\n".lines(chomp: true)"##,
        r##""a\r\nb\r\n".lines(chomp: true)"##,
        r##""foo|bar|baz|".lines("|", chomp: true)"##,
        r##""p1\n\np2\n\n\np3".lines("")"##,
        r##""あ\nい\nう\n".lines.map(&:bytes)"##,
        // each_line block + receiver mutation mid-iteration (snapshot)
        r##"t = "p\nq\nr\n".dup; g = []; t.each_line { |l| g << l; t << "X" }; g"##,
        // lines CoW isolation: mutate a long line, source intact
        r##"s = (("z"*50 + "\n") * 4).dup; ls = s.lines; ls[0].setbyte(0, 89); [s.getbyte(0), ls[0].getbyte(0)]"##,
        // scan: groups, named captures, block, multibyte, $~
        r##""foo bar baz".scan(/\w+/)"##,
        r##""a1b2c3".scan(/([a-z])(\d)/)"##,
        r##""no match".scan(/xyz/)"##,
        r##"r=[]; "foo bar".scan(/\w+/){|m| r<<m.upcase}; r"##,
        r##""x1y2".scan(/\d/); $~[0]"##,
        r##""café résumé".scan(/\w+/).map(&:bytes)"##,
        // scan CoW isolation on a long match
        r##"src = ("TOK_" + "q"*40 + " ") * 4; t = src.scan(/\S+/); t[0].setbyte(0, 88); [src.getbyte(0), t[0].getbyte(0)]"##,
        // chars: code-range-dependent queries
        r##""café".chars.map(&:bytes)"##,
        r##"["a".chars[0].valid_encoding?, "あ".chars[0].valid_encoding?]"##,
        r##""aé".chars.map(&:ascii_only?)"##,
        r##"("a\xFFb").dup.force_encoding("UTF-8").chars.map(&:valid_encoding?)"##,
        r##"c=[]; "xyz".each_char { |ch| c << ch.upcase }; c"##,
    ]);
}

#[test]
fn bytes_keeps_a_live_index_and_returns_the_receiver() {
    run_test_once(
        r#"
        class ByteString < String
          def bytesize = raise("unexpected bytesize")
          def getbyte(*) = raise("unexpected getbyte")
          def each_byte = raise("unexpected each_byte")
        end
        def scan(s)
          seen = []
          result = s.bytes do |b|
            seen << b
            s << "c" if b == 97
            s.replace("abX") if b == 98
          end
          [seen, s.bytes, result.equal?(s)]
        end
        160.times { scan("ab".dup) }
        s = ByteString.new("ab")
        m = s.method(:bytes)
        a = "abcd".dup
        read = []
        a.bytes { |b| read << b; a.clear }
        [scan(s), read, "α".bytes, "".bytes, "".bytes { raise },
         "ab".bytes { |b| break b }, m.arity, m.parameters]
        "#,
    );
}

#[test]
fn lines_bytes_getbyte_group() {
    run_tests(&[
        r##""aa\nbb\ncc\n".lines"##,
        r##""hello\nworld\n".lines"##,
        r##""aa\nbb\ncc\n".bytes"##,
        r##""ABC".getbyte(0)"##,
        r##""ABC".getbyte(2)"##,
        r##""ABC".getbyte(-1)"##,
        r##""ABC".getbyte(3)"##,
        r##""ABC".getbyte(-4)"##,
    ]);
}

#[test]
fn setbyte() {
    run_tests(&[
        r##"s = "ABC"; s.setbyte(0, 90); s"##,
        r##"s = "ABC"; s.setbyte(-1, 90); s"##,
        r##"s = "ABC"; s.setbyte(0, 255); s.getbyte(0)"##,
        r##"s = "ABC"; s.setbyte(0, -1); s.getbyte(0)"##,
        r##"s = "ABC"; s.setbyte(0, 256); s.getbyte(0)"##,
        r##"s = "ABC"; s.setbyte(0, -129); s.getbyte(0)"##,
    ]);
    run_test_error(r##""ABC".setbyte(3, 0)"##);
    run_test_error(r##""ABC".setbyte(-4, 0)"##);
}

#[test]
fn byteslice() {
    run_tests(&[
        r##""hello".byteslice(1)"##,
        r##""hello".byteslice(-1)"##,
        r##""hello".byteslice(5)"##,
        r##""hello".byteslice(-6)"##,
        r##""hello".byteslice(1, 2)"##,
        r##""hello".byteslice(1, 0)"##,
        r##""hello".byteslice(1, -1)"##,
        r##""hello".byteslice(1..3)"##,
        r##""hello".byteslice(1...3)"##,
        r##""hello".byteslice(-3..-1)"##,
        r##""hello".byteslice(0, 5)"##,
        r##""hello".byteslice(0, 100)"##,
        r##"
    text = "Hello\nこんにちは\nWorld\n世界\n"
    res = []
    text.each_line do |line|
        res << line
    end
    res
    "##,
        r##"
    text = "Hello\nこんにちは\nWorld\n世界\n"
    res = []
    text.each_line("o") do |line|
        res << line
    end
    res
    "##,
    ]);
}

#[test]
fn split() {
    //run_test(r##""   a \t  b \n  c".split(nil)"##);
    run_tests(&[
        r##""   a \t  b \n  c".split(/\s+/)"##,
        r##""   a \t  b \n  c  ".split(' ')"##,
        r##""   a \t  b \n  c  ".split(' ', -1)"##,
        r##""   a \t  b \n  c ".split(' ', -1)"##,
        r##""   a \t  b \n  c".split(' ', -1)"##,
        r##""   a \t  b \n  c  ".split(' ', 0)"##,
        r##""   a \t  b \n  c  ".split(' ', 2)"##,
        r##""   a \t  b \n  c".split"##,
        r##""hello world".split"##,
        r##""  hello  world  ".split"##,
        r##""\t\n hello \t world \n".split"##,
        r##""".split"##,
        r##""   ".split"##,
        r##"'1-10,20'.split(/([-,])/)"##,
        r##"'hi there'.split(/\s*/).join(':')"##,
        r##"'hi there'.split(//).join(':')"##,
        r##""a,b,c,,,".split(/,/, 0)"##,
        r##""a,b,c,,,".split(/,/)"##,
        r##""a,b,c,d,e".split(/,/, 1)"##,
        r##""a,b,c,d,e".split(/,/, 2)"##,
        r##""a,b,c,d,e".split(/,/, 3)"##,
        r##""a,b,c,d,e".split(/,/, 4)"##,
        r##""a,b,c,d,e".split(/,/, 5)"##,
        r##""a,b,c,d,e".split(/,/, 6)"##,
        r##""a,b,c,d,e".split(/,/, 7)"##,
        r##""a,b,c,d,e".split(/,/, -1)"##,
        r##""foo\n".chomp"##,
        r##""foo\n".chomp("\n")"##,
        r##""foo\r\n".chomp("\r\n")"##,
        r##""string\n".chomp(nil)"##,
        r##""foo\r\n\n".chomp("")"##,
        r##""foo\n\r\n".chomp("")"##,
        r##""foo\n\r\r".chomp("")"##,
        // Default separator removes exactly one \n, \r\n, or \r
        r##""hello\n\n".chomp"##,
        r##""hello\r\n\r\n".chomp"##,
        r##""hello\r\r".chomp"##,
        r##""hello\n\r\n".chomp"##,
        r##""hello".chomp"##,
        r##"
        s = "foo\n"
        [s.chomp!, s]
        "##,
        r##"
        s = "foo\n"
        [s.chomp!("\n"), s]
        "##,
        r##"
        s = "foo\r\n"
        [s.chomp!("\r\n"), s]
        "##,
        r##"
        s = "string\n"
        [s.chomp!(nil), s]
        "##,
        r##"
        s = "foo\r\n\n"
        [s.chomp!(""), s]
        "##,
        r##"
        s = "foo\n\r\n"
        [s.chomp!(""), s]
        "##,
        r##"
        s = "foo\n\r\r"
        [s.chomp!(""), s]
        "##,
        // Zero-width regexp matches split between characters.
        r##""hello".split(//, 2)"##,
        r##""hello".split(//, -1)"##,
        r##""hello".split(//, 6)"##,
        r##""hello".split(//, 7)"##,
        // Captures (including empty ones) are kept in the result.
        r##""hi!".split(/()/)"##,
        r##""hi!".split(/()/, -1)"##,
        r##""hello".split(/(el)/)"##,
        r##""hello".split(/((el))()/)"##,
        r##""AabB".split(/([a-z])+/)"##,
        // Limit counts split substrings, not captures.
        r##""aBaBa".split(/(B)()()/, 2)"##,
        // Empty receiver: always [] (even with negative limit).
        r##""".split(%r!/+!, -1)"##,
        r##""".split(/x/, -1)"##,
        r##""".split"##,
        // AWK-mode collapses runs of whitespace; positive limit
        // keeps the unsplit remainder verbatim.
        r##"" now's  the time  ".split(' ')"##,
        r##"" now's  the time  ".split(' ', -1)"##,
        r##"" now's  the time  ".split(' ', 3)"##,
        r##""\t\n a\t\tb \n\r\r\nc\v\vd\v ".split(' ')"##,
        r##""a\x00a b".split(' ')"##,
        // A Regexp `/ /` is a literal-" " split (NOT AWK).
        r##"" now's  the time".split(/ /)"##,
        // `limit == 1` returns the whole string as one field.
        r##""a,b,c".split(",", 1)"##,
        r##""".split(",", 1)"##,
        // Default field separator falls back to `$;`.
        r##"
        begin
          $; = ","
          "x,y,z,,,".split(nil)
        ensure
          $; = nil
        end
        "##,
        r##"
        begin
          $; = ","
          "x,y,z,,,".split(nil, -1)
        ensure
          $; = nil
        end
        "##,
        // Limit larger than a C int raises RangeError.
        r##"begin; "a,b".split(" ", 2147483649); rescue RangeError; :range_error; end"##,
    ]);
}

#[test]
fn to_i() {
    run_tests(&[
        r"'42581'.to_i",
        r"'-42581'.to_i",
        r"'_-42581'.to_i",
        r"'-_42581'.to_i",
        r"'-42_581'.to_i",
        r"'-42_58__1'.to_i",
        r"'4a5f1'.to_i(16)",
        r"'4258159248352010254587519982001542568633842205196875555'.to_i",
        r"'42581592483edrcs0254587519982001ipgomrn568633842205196875555'.to_i(36)",
        r"'42581592483edr_cs02545875199_82001ipgomrn56863384220_5196_875555'.to_i(36)",
        r"'42581592483edr__cs02545875199_82001ipgomrn56863384220_5196_875555'.to_i(36)",
        r"'-42581592483edr_cs02545875199_82001ipgomrn56863384220_5196_875555'.to_i(36)",
        r"'_-42581592483edr_cs02545875199_82001ipgomrn56863384220_5196_875555'.to_i(36)",
    ]);
    run_test_error(r"'42581'.to_i(-10)");
    run_test_error(r"'42581'.to_i(100)");
}

#[test]
fn hex_oct_tof_case_group() {
    run_tests(&[
        r#""0x0a".hex"#,
        r#""ff".hex"#,
        r#""0xFF".hex"#,
        r#""-0x7f".hex"#,
        r#""+0x7f".hex"#,
        r#""  -0xFF".hex"#,
        r#""0".hex"#,
        r#""".hex"#,
        r#""xyz".hex"#,
        r#""10".hex"#,
        r#""CE".hex"#,
        r#""0xdeadbeef".hex"#,
        r#""77".oct"#,
        r#""0o77".oct"#,
        r#""077".oct"#,
        r#""-077".oct"#,
        r#""0x1f".oct"#,
        r#""-0x1f".oct"#,
        r#""0b1010".oct"#,
        r#""-0b1010".oct"#,
        r#""0d99".oct"#,
        r#""-0d99".oct"#,
        r#""0".oct"#,
        r#""".oct"#,
        r#""xyz".oct"#,
        // A (second) sign in the digit portion is invalid → 0.
        r#""0x-1".hex"#,
        r#""0x-10".hex"#,
        r#""+-5".hex"#,
        r#""-+5".hex"#,
        r#""+-5".oct"#,
        r#""0x-7".oct"#,
        r"'4285'.to_f",
        r"'-4285'.to_f",
        r"'428.55'.to_f",
        r"'-428.55'.to_f",
        r"'-428.55e12'.to_f",
        r"'-428.55e-12'.to_f",
        r"'RubyAndRust'.to_sym",
        r"'Jane12345'.intern",
        r"'AkrFj妖精u35]['.upcase",
        r"'AkrFj妖精u35]['.downcase",
        r"s = 'AkrFj妖精u35]['; [s.upcase!, s]",
        r"s = 'RUBY'; [s.upcase!, s]",
        r"s = 'AkrFj妖精u35]['; [s.downcase!, s]",
        r"s = 'rust'; [s.downcase!, s]",
        r"'hello'.capitalize",
        r"'HELLO'.capitalize",
        r"'hELLO'.capitalize",
        r"s = 'hello'; [s.capitalize!, s]",
        r"s = 'Hello'; [s.capitalize!, s]",
        r"'Hello'.swapcase",
        r"'hELLO'.swapcase",
        r"s = 'Hello'; [s.swapcase!, s]",
        r"s = 'hello'; [s.swapcase!, s]",
        r#""abc".casecmp("ABC")"#,
        r#""abc".casecmp("abd")"#,
        r#""abc".casecmp?("ABC")"#,
        r#""abc".casecmp?("abd")"#,
        r#""abc".casecmp(42)"#,
        r#""abc".casecmp?(42)"#,
    ]);
}

#[test]
fn case_methods_option_group() {
    run_tests(&[
        // `:ascii` skips non-ASCII characters.
        r#""aßet".upcase(:ascii)"#,
        r#""ABCß".downcase(:ascii)"#,
        r#""aßet".capitalize(:ascii)"#,
        r#""aßET".swapcase(:ascii)"#,
        r#""i".upcase(:turkic)"#,
        r#""I".downcase(:turkic)"#,
        r#""İ".downcase(:turkic)"#,
        r#""aiS".swapcase(:turkic)"#,
        // `ß` folds to `ss` for downcase only.
        r#""ß".downcase(:fold)"#,
        r#""Straße".downcase(:fold)"#,
        // Lithuanian falls through to default mapping; combined with
        // turkic the turkic semantics apply.
        r#""i".upcase(:lithuanian)"#,
        r#""i".upcase(:lithuanian, :turkic)"#,
    ]);
}

#[test]
fn case_methods_rejects_invalid_options() {
    run_test_error(r#""abc".upcase(:fold)"#);
    run_test_error(r#""abc".upcase(:weird)"#);
    run_test_error(r#""abc".downcase(:weird)"#);
    run_test_error(r#""i".upcase(:turkic, :ascii)"#);
    run_test_error(r#""i".upcase(:lithuanian, :ascii)"#);
    run_test_error(r#""abc".capitalize(:fold)"#);
    run_test_error(r#""abc".swapcase(:fold)"#);
}

/// The two tables behind `capitalize` and `swapcase` (#1955), rebuilt
/// from the methods themselves and compared with CRuby's: every
/// character whose titlecase is not its uppercase, and every one
/// that swaps to something else than its upper- or its lowercase.
/// All of them live in the BMP (the whole codepoint space was swept
/// when the tables were generated).
#[test]
fn titlecase_tables_match() {
    assert!(super::TITLECASE.windows(2).all(|w| w[0].0 < w[1].0));
    assert!(super::SWAPCASE.windows(2).all(|w| w[0].0 < w[1].0));
    // A collection per safepoint makes the full scan an hour's work.
    let last = if cfg!(feature = "gc-stress") {
        "0x24F"
    } else {
        "0xFFFF"
    };
    run_test_once(&format!(
        r#"
            title = []; swap = []
            (0x80..{last}).each do |cp|
              next if cp >= 0xD800 && cp <= 0xDFFF
              s = [cp].pack("U")
              up = s.upcase
              cap = s.capitalize
              title << [cp, cap.unpack("U*")] if cap != up
              sw = s.swapcase
              swap << [cp, sw.unpack("U*")] if sw != (up != s ? up : s.downcase)
            end
            [title.size, swap.size, title, swap]
            "#
    ));
}

#[test]
fn capitalize_sum_chars_count_group() {
    run_tests(&[
        // `ß` upcases to `SS`; capitalize keeps the first uppercase
        // and lowercases the rest of that multi-char expansion.
        r#""ß".capitalize"#,
        r#""ßeT".capitalize"#,
        r#"File.read("../LICENSE-MIT").sum"#,
        r#"File.read("../LICENSE-MIT").sum(11)"#,
        r#"
        str = "foo"
        [str.replace("bar"), str]
        "#,
        r#"
        "hello世界".chars
        "#,
        r#"
        x = []
        ["hello world".chars do |c| x << c.upcase end, x]
        "#,
        r#"
        x = []; res = "hello世界".each_char {|c| x << c.upcase }; [res, x]
        "#,
        r#"
        x = []; "hello世界".each_char.each_with_index {|c, i| x << c + i.to_s }; x
        "#,
        r#"'abcdefg'.count('c') "#,
        r#"'123456789'.count('2378') "#,
        r#"'123456789'.count('2378', '2378') "#,
    ]);
}

#[test]
fn charset_ops_center_group() {
    run_tests(&[
        // Negation and a-z ranges, ASCII fast path.
        r#""hello, world".count("^a-z")"#,
        r#""hello, world".delete("^a-z")"#,
        r#""hello, world".tr("^a-z", "X")"#,
        // tr_s squeezes the *replacement region* — non-translated
        // chars in the middle break the run.
        r#""hello, world".tr_s("^a-z", "X")"#,
        // Multiple sets are intersected.
        r#""aeIou abcde".delete("a-y", "^x-z")"#,
        // Non-ASCII receivers fall back to the char-level slow path.
        r#""あいうあいう".count("あ")"#,
        r#""あいうあいう".delete("う")"#,
        r#""あいう".tr("あい", "AB")"#,
        r#""あいううあい".squeeze"#,
        // Non-ASCII chars in from-spec also force fallback.
        r#""hello".count("héllo")"#,
        // Pre-fix: `tr!("a","a")` returned nil because no byte's value
        // changed. CRuby reports modified whenever the from-set matched
        // any char — the new fast/slow paths follow that.
        r#"
              s = "aabb".dup
              [s.tr!("a", "a"), s]
            "#,
        r#"
              s = "a-b".dup
              [s.tr!("^a-z", "-"), s]
            "#,
        // tr_s: matched + squeezed run, no byte actually replaced.
        r#"
              s = "aabb".dup
              [s.tr_s!("a", "a"), s]
            "#,
        // No match still returns nil.
        r#"
              s = "aabb".dup
              [s.tr!("x", "y"), s]
            "#,
        r#"
              s = "abc".dup
              [s.tr!("^a-z", "X"), s]
            "#,
        // tr_s squeezes only the replacement region.
        r#""hello".tr_s("el", "ip")"#, // "hipo"
        r#""aXbXa".tr_s("a", "b")"#,   // "bXbXb" — X resets run
        r#""abcd".tr("abc", "AB")"#,   // "ABBd" — last_to fallback
        // Deletion via empty `to`.
        r#""aaabbb".tr_s("a", "")"#,
        // squeeze! returns nil when no run was collapsed.
        r#"
              s = "abcd".dup
              [s.squeeze!, s]
            "#,
        r#"
              s = "aabb".dup
              [s.squeeze!, s]
            "#,
        r#"
              s = "aabb".dup
              [s.squeeze!("a"), s]
            "#,
        // Fast path tags the result as the receiver's encoding.
        r#""hello".b.tr("e", "E").encoding.to_s"#,
        r#""hello".encode("US-ASCII").delete("aeiou").encoding.to_s"#,
        r#""hello".encode("US-ASCII").squeeze.encoding.to_s"#,
        r#""foo".center(10)"#,
        r#""foo".center(9)"#,
        r#""foo".center(8)"#,
        r#""foo".center(7)"#,
        r#""foo".center(3)"#,
        r#""foo".center(2)"#,
        r#""foo".center(1)"#,
        r#""foo".center(10, "*")"#,
    ]);
}

#[test]
fn index_assign() {
    run_tests(&[
        r#"buf = "string"; buf[0]="!!"; buf"#,
        r#"buf = "string"; buf[1]="!!"; buf"#,
        r#"buf = "string"; buf[5]="!!"; buf"#,
    ]);
    run_test_error(r#"buf = "string"; buf[10]="!!"; buf"#);
    run_test(r#"buf = "string"; buf[-1]="!!"; buf"#);
    run_test_error(r#"buf = "string"; buf[-10]="!!"; buf"#);
    run_tests(&[
        r#"buf = "string"; buf[1,3]="!!"; buf"#,
        r#"buf = "string"; buf[-1,3]="!!"; buf"#,
        r#"buf = "string"; buf[-1,10]="!!"; buf"#,
    ]);
    run_test_error(r#"buf = "string"; buf[-100,100]="!!"; buf"#);
    run_tests(&[
        r#"buf = "string"; buf[3,10]="!!"; buf"#,
        r#"buf = "string"; buf[3,0]="!!"; buf"#,
    ]);
    run_test_error(r#"buf = "string"; buf[3,-1]="!!"; buf"#);
    run_tests(&[
        // Range indexing
        r#"buf = "string"; buf[1..3]="!!"; buf"#,
        r#"buf = "string"; buf[1...3]="!!"; buf"#,
        r#"buf = "string"; buf[3..-1]=""; buf"#,
        r#"buf = "string"; buf[-3..-1]="!!"; buf"#,
        r#"buf = "hello world"; rindex = buf.rindex("\n"); s = rindex ? buf[rindex+1..-1] : buf; buf[rindex ? rindex+1..-1 : 0..-1] = ""; buf"#,
    ]);
}

#[test]
fn index_assign_binary_replacement() {
    // A replacement holding bytes >= 0x80 has to be spliced as bytes.
    // Routed through a Rust String it arrived as the *text* "\xFF",
    // four characters, and was spliced in literally.
    run_tests(&[
        r#"s = "\x00".b * 8; s[2, 4] = [255, 128, 64, 255].pack("C*"); s.bytes"#,
        r#"s = "\x00".b * 8; s[0] = 255.chr; s.bytes"#,
        r#"s = "\x00".b * 8; s[1..3] = [200, 201].pack("C*"); s.bytes"#,
        r#"s = "\x00".b * 8; s[2, 4] = [1, 2].pack("C*"); s.bytes"#,
        // A UTF-8 receiver demotes to ASCII-8BIT, as CRuby's does.
        r#"s = "abcdef"; s[2, 2] = [255, 128].pack("C*"); [s.bytes, s.encoding.to_s]"#,
        r#"s = "abcdef"; s["cd"] = [255, 128].pack("C*"); s.bytes"#,
        r#"s = "abcdef"; s[/cd/] = [255, 128].pack("C*"); s.bytes"#,
    ]);
}

#[test]
fn index_assign_encoding_and_code_range() {
    // The result's encoding and code range are as much part of the
    // splice as its bytes: `valid_encoding?` and `ascii_only?` read
    // the code range, `length` counts characters under the encoding,
    // and the receiver's encoding has to survive a splice that does
    // not force it to change.
    run_tests(&[
        r#"s = "abcdef"; s[2, 2] = [255, 128].pack("C*"); [s.encoding.to_s, s.valid_encoding?, s.ascii_only?, s.length, s.bytes]"#,
        r#"s = "abcdef"; s[2, 2] = "AB".b; [s.encoding.to_s, s.ascii_only?, s.length, s.bytes]"#,
        r#"s = "\x00".b * 6; s[2, 2] = "\u3042"; [s.encoding.to_s, s.valid_encoding?, s.length, s.bytes]"#,
        r#"s = "\x00".b * 6; s[2, 2] = "xy"; [s.encoding.to_s, s.ascii_only?, s.length, s.bytes]"#,
        r#"s = "abcdef"; s[2, 2] = "\u3042".encode("EUC-JP"); [s.encoding.to_s, s.length, s.bytes]"#,
        r#"s = "abc".encode("EUC-JP"); s[1] = "z"; [s.encoding.to_s, s.ascii_only?, s.bytes]"#,
        r#"s = "abc"; s[3] = [255, 128].pack("C*"); [s.encoding.to_s, s.ascii_only?, s.bytes]"#,
        r#"s = "abcdef"; s[2, 2] = ""; [s.encoding.to_s, s.ascii_only?, s.length, s.bytes]"#,
        r#"begin; s = "\u3042\u3044".dup; s[1] = [255].pack("C*"); rescue => e; e.class.to_s; end"#,
    ]);
}

#[test]
fn index_assign_to_str_replacement() {
    // The replacement is taken through `to_str`, and a binary string
    // handed back by it keeps its bytes just as a direct one does.
    run_tests(&[
        r#"class RA; def to_str; [255, 128].pack("C*"); end; end; s = "\x00".b * 6; s[2, 2] = RA.new; s.bytes"#,
        r#"class RB; def to_str; "XY"; end; end; s = "abcdef"; s[2, 2] = RB.new; [s, s.encoding.to_s]"#,
        r#"class RC; def to_str; [255, 128].pack("C*"); end; end; s = "abcdef"; s[2, 2] = RC.new; [s.encoding.to_s, s.bytes]"#,
        // Nothing to convert with still raises, as it did before.
        r#"begin; s = "abcdef"; s[2, 2] = 42; rescue => e; e.class.to_s; end"#,
    ]);
}

#[test]
fn slice_bang_on_binary_receiver() {
    // `slice!` shares index_assign's byte-splice path.
    run_tests(&[
        r#"s = [0, 255, 128, 3].pack("C*"); r = s.slice!(1, 2); [r.bytes, r.encoding.to_s, s.bytes]"#,
        r#"s = [0, 255, 128, 3].pack("C*"); r = s.slice!(1); [r.bytes, s.bytes]"#,
        r#"s = [0, 255, 128, 3].pack("C*"); r = s.slice!(1..2); [r.bytes, s.bytes]"#,
    ]);
}

#[test]
fn splice_keeps_a_broken_encoding() {
    // A splice that leaves the string invalid keeps the encoding
    // `compatible_encoding` negotiated: CRuby reports
    // `valid_encoding?` false rather than re-tagging it ASCII-8BIT,
    // which would also claim the result valid.
    run_tests(&[
        r#"s = [255, 97, 98].pack("C*").force_encoding("UTF-8"); s.bytesplice(1, 1, "z"); [s.encoding.to_s, s.valid_encoding?, s.bytes]"#,
        r#"s = [255, 97, 98].pack("C*").force_encoding("UTF-8"); s.bytesplice(1, 1, ""); [s.encoding.to_s, s.valid_encoding?, s.bytes]"#,
        // The same receiver through `[]=`, which splices the same way.
        r#"s = [255, 97, 98].pack("C*").force_encoding("UTF-8"); s[1] = "z"; [s.encoding.to_s, s.valid_encoding?, s.bytes]"#,
        // Negotiation still decides the encoding where it applies.
        r#"s = "abcdef".b; s.bytesplice(2, 2, "\u3042"); [s.encoding.to_s, s.valid_encoding?, s.bytes]"#,
        r#"s = "abcdef".dup; s.bytesplice(2, 2, [255, 128].pack("C*")); [s.encoding.to_s, s.bytes]"#,
        // And an incompatible pair still raises rather than demoting.
        r#"begin; s = [255, 97, 98].pack("C*").force_encoding("UTF-8"); s.bytesplice(1, 1, [255, 128].pack("C*")); rescue => e; e.class.to_s; end"#,
        // `bytesplice` keeps rejecting a non-boundary offset.
        r#"begin; s = "\u3042\u3044".dup; s.bytesplice(1, 1, "z"); rescue => e; e.class.to_s; end"#,
    ]);
}

#[test]
fn index_assign_special_int_cases() {
    // CRuby permits `""[0] = "..."` (zero index on an empty
    // string) and `s[length] = "..."` (append at end).
    run_tests(&[r#"s = ""; s[0] = "bam"; s"#, r#"s = "abc"; s[3] = "d"; s"#]);
}

#[test]
fn index_assign_string_index() {
    run_tests(&[
        r#"s = "abcde"; s["cd"] = "ghi"; s"#,
        r#"s = "abcde"; s["bcd"] = "f"; s"#,
        r#"s = "abcde"; s["cd"] = ""; s"#,
        // Multibyte source / replacement.
        r#"s = "ありgaとう"; s["ga"] = "が"; s"#,
        r#"s = "ありがとう"; s["が"] = "ga"; s"#,
        r#"s = "ありがとう"; s["が"] = "か"; s"#,
    ]);
    // Missing substring → IndexError.
    run_test_error(r#"s = "abcde"; s["g"] = "h""#);
}

#[test]
fn index_assign_regexp() {
    run_tests(&[
        r#"s = "abc"; s[/b/] = "X"; s"#,
        r#"s = "abc"; s[/ab/] = "Z"; s"#,
        // Multibyte.
        r#"s = "ありgaとう"; s[/ga/] = "が"; s"#,
    ]);
    // No match → IndexError.
    run_test_error(r#"s = "hello"; s[/y/] = "bam""#);
    run_tests(&[
        // Capture-index form.
        r#"s = "aaa bbb ccc"; s[/a (bbb) c/, 1] = "ddd"; s"#,
        r#"s = "abcd"; s[/(a)(b)(c)(d)/, -2] = "e"; s"#,
    ]);
    // Out-of-range capture → IndexError, both positive and
    // negative-resolving-to-zero.
    run_test_error(r#"s = "aaa bbb ccc"; s[/a (bbb) c/,  2] = "ddd""#);
    run_test_error(r#"s = "aaa bbb ccc"; s[/a (bbb) c/, -2] = "ddd""#);
    // Optional capture that didn't participate → IndexError
    // before the replacement is applied.
    run_test(
        r#"
            s1 = "a b c"
            s2 = s1.dup
            ok = false
            begin
              s2[/a (b) (Z)?/, 2] = "d"
            rescue IndexError
              ok = true
            end
            [ok, s2]
            "#,
    );
}

#[test]
fn sub_without_block_or_replacement_raises() {
    run_test_error(r#""abc".sub(/a/)"#);
    run_test_error(r#""abc".sub!(/a/)"#);
}

#[test]
fn gsub_hash_reads_the_map_like_rb_hash_aref() {
    // `gsub(regex, Hash)` looks the matched text up the way CRuby's
    // `str_gsub` does — `rb_hash_aref`, then `rb_obj_as_string`:
    // the map is read directly (a redefined `Hash#[]`, on the class,
    // a subclass or a singleton, is never consulted), a miss runs
    // the hash's `default` (the stored value or the default proc
    // while `default` is the builtin, the redefinition otherwise),
    // and a non-String value goes through `to_s`. The plain shape
    // (builtin `default`, no default proc, String / nil values) is
    // matched in place with one `$~` for the last match; the rest
    // takes the generic path against a snapshot. Both must agree
    // with CRuby on every case here.
    run_tests(&[
        r##"h = { "a" => "1", "b" => "2" }; "abcab".gsub(/[ab]/, h)"##,
        r##"h = { "a" => "1", "b" => "2" }; s = +"abcab"; [s.gsub!(/[ab]/, h), s]"##,
        r##"h = { "a" => "1", "b" => "2" }; s = +"xyz"; [s.gsub!(/[ab]/, h), s, $~]"##,
        // `$~` after the scan: the last match, with its groups and
        // its Regexp.
        r##"h = { "a" => "1", "b" => "2" }; "abcab".gsub(/(a)(b)?/, h); [$~.to_a, $&, $`, $', $1, $2, $~.pre_match, $~.regexp.source, Regexp.last_match(1)]"##,
        r##"h = { "a" => "1" }; "abcab" =~ /c/; "zzz".gsub(/[ab]/, h); $~"##,
        r##""a1b2".gsub(/([a-z])(\d)/, "a1" => "A", "b2" => "B"); [$1, $2, $~.begin(0), $~.end(0)]"##,
        // Misses: nil, a String default, a non-String default (to_s).
        r##"h = { "a" => "1", "b" => "2" }; "abcab".gsub(/[abc]/, h)"##,
        r##"h = { "a" => "1", "b" => "2" }; "abcab".gsub(/[abc]/, Hash.new("D").merge(h))"##,
        r##"h = { "a" => "1", "b" => "2" }; "abcab".gsub(/[abc]/, Hash.new(7).merge(h))"##,
        // Non-String values and a nil value.
        r##""abcab".gsub(/[ab]/, "a" => 1, "b" => :sym)"##,
        r##""abcab".gsub(/[ab]/, "a" => nil, "b" => "B")"##,
        // The default proc, including one that reads `$~` (the
        // generic path saves it per match) and one that mutates the
        // receiver (`RuntimeError: string modified`).
        r##""abcab".gsub(/[abc]/, Hash.new { |h, k| k.upcase * 2 })"##,
        r##""abc".gsub(/[ab]/, Hash.new { |h, k| $~ ? $~[0] * 2 : "nil" })"##,
        r##"s = +"abcab"; begin; s.gsub!(/[abc]/, Hash.new { |h, k| s << "!"; "X" }); rescue => e; e.class; end"##,
        // A redefined `[]` is ignored (subclass, singleton, `Hash`
        // itself); a redefined `default` is honoured on a miss.
        r##"class SubH < Hash; def [](k); "S#{k}"; end; end; "abcab".gsub(/[ab]/, SubH.new)"##,
        r##"class SubH2 < Hash; def [](k); "S#{k}"; end; end; h = SubH2.new; h["a"] = "1"; "abcab".gsub(/[ab]/, h)"##,
        r##"h = { "a" => "1", "b" => "2" }; def h.[](k); "G#{k}"; end; "abcab".gsub(/[ab]/, h)"##,
        r##"
            h = { "a" => "1", "b" => "2" }
            Hash.class_eval { alias_method :__orig_idx, :[]; def [](k); "R#{k}"; end }
            r = "abcab".gsub(/[abc]/, h)
            Hash.class_eval { alias_method :[], :__orig_idx }
            [r, "abcab".gsub(/[abc]/, h)]
            "##,
        r##"
            h = { "a" => "1", "b" => "2" }
            Hash.class_eval { alias_method :__orig_def, :default; def default(k = nil); "D#{k}"; end }
            r = "abcab".gsub(/[abc]/, h)
            Hash.class_eval { alias_method :default, :__orig_def }
            [r, "abcab".gsub(/[abc]/, h)]
            "##,
        r##"class SubD < Hash; def default(k); "D#{k}"; end; end; h = SubD.new; h["a"] = "1"; "abcab".gsub(/[abc]/, h)"##,
        r##"h = { "a" => "1" }; def h.default(k); "D#{k}"; end; "abcab".gsub(/[abc]/, h)"##,
        // Zero-width matches, multibyte subjects, identity keys,
        // long (buffer-sharing) keys.
        r##""abc".gsub(//, "" => "-")"##,
        r##""aab".gsub(/a*/, "aa" => "X", "" => "-")"##,
        r##""ぱabぱ".gsub(/[ぱa]/, "ぱ" => "P", "a" => "A")"##,
        r##""ぱb".gsub(/x*/, "" => "-").bytes"##,
        r##"h = { "a" => "1" }.compare_by_identity; "abc".gsub(/a/, h)"##,
        r##"k = "x" * 40; (k + "y" + k).gsub(/x+/, k => "K")"##,
        r##""\xff\xfeab".b.gsub(/a/n, "a" => "Z").bytes"##,
        r##"s = "abc".freeze; begin; s.gsub!(/a/, "a" => "b"); rescue => e; e.class; end"##,
    ]);
}

#[test]
fn gsub_hash_single_byte_class_scan() {
    // A pattern that is one ASCII character from a fixed set (an
    // alternation of single characters, a bracket class, `\d` and
    // friends, case-folded under `i`) over an ASCII-only subject is
    // scanned with a byte table, never entering the regex engine;
    // `$~` still describes the last match. Patterns the recognizer
    // must decline (quantifiers, groups, `.`, anchors, POSIX
    // classes, `x` mode) and subjects it must decline (non-ASCII,
    // where a negated class matches whole characters) take the
    // engine, with the same answers.
    run_tests(&[
        r##"s = '{"a":"<b>&c</b>"}'; [s.gsub(/>|<|&/, ">" => "G", "<" => "L", "&" => "A"), $~.to_a, $~.begin(0), $~.regexp.source]"##,
        r##""aAbBcC".gsub(/[ab]/i, "a" => "1", "A" => "2", "b" => "3", "B" => "4")"##,
        r##""aAbB".gsub(/a|B/i, "a" => "1", "A" => "2", "b" => "3", "B" => "4")"##,
        r##""a1b22c".gsub(/\d/, "1" => "one", "2" => "two")"##,
        r##""a1b2".gsub(/\D/, "a" => "A")"##,
        r##""a b\tc\nd".gsub(/\s/, " " => "_", "\t" => "T", "\n" => "N")"##,
        r##""a-b*c d/e".gsub(/[^*\-.0-9A-Z_a-z]/, " " => "%20", "/" => "%2F")"##,
        r##""a bücあ".gsub(/[^*\-.0-9A-Z_a-z]/, " " => "%20", "ü" => "U", "あ" => "A")"##,
        r##""aüb".gsub(/[^a-z]/, {})"##,
        r##""a.b-c]d[e\\f".gsub(/[\.\-\]\[\\]/, "." => "1", "-" => "2", "]" => "3", "[" => "4", "\\" => "5")"##,
        r##""a-z_".gsub(/[a-]/, "a" => "A", "-" => "D")"##,
        r##""A\x02b".gsub(/\x41|\x2/, "A" => "x", "\x02" => "y")"##,
        r##""a b".gsub(/a | b/x, "a" => "1", "b" => "2")"##,
        r##""aab".gsub(/a+/, "aa" => "X", "a" => "Y")"##,
        r##""ab".gsub(/(a)/, "a" => "X"); [$1, $~.to_a]"##,
        r##""a\nb".gsub(/./, "a" => "1", "b" => "2")"##,
        r##""a1".gsub(/[[:alpha:]]/, "a" => "X")"##,
        r##""aa".gsub(/^a/, "a" => "X")"##,
        r##""".gsub(/a/, "a" => "X")"##,
        r##""xyz".gsub(/[ab]/, "a" => "X"); $~"##,
        r##""a-b-c".gsub(/-/, "-" => "+"); [$~.begin(0), $~.end(0), $`, $', $&]"##,
        r##"s = "a-b".freeze; begin; s.gsub!(/-/, "-" => "+"); rescue => e; e.class; end"##,
        r##"("<" * 20 + ">" * 20).gsub(/<|>/, "<" => "L", ">" => "G")"##,
        r##""aé".gsub(/[aé]/, "a" => "1", "é" => "2")"##,
        r##""a".gsub(/a/, "a" => "é").encoding.to_s"##,
        // A BINARY replacement with non-ASCII content: the result
        // takes its encoding (`splice_all`).
        r##"r = "a-b".gsub(/-/, "-" => "\xff".b); [r.bytes, r.encoding.to_s]"##,
        r##"r = "a-b".gsub(/-/, "-" => "\xff".b, "b" => "c"); [r.bytes, r.encoding.to_s]"##,
        r##"begin; "a-bé".gsub(/-/, "-" => "\xff".b); rescue => e; e.class; end"##,
    ]);
}

#[test]
fn gsub_without_block_succ_group() {
    run_tests(&[
        r#"e = "abca".gsub(/a/); e.is_a?(Enumerator)"#,
        r#""abca".gsub(/a/).to_a"#,
        r#""abca".gsub!(/a/).to_a"#,
        r#####"
        [
            "aa".succ,
            "88".succ.succ,
            "99".succ,
            "９９".succ,
            "z９9".succ,
            "zz".succ,
            "ZZ".succ,
            "ＺＺ".succ,
            "ｚｚ".succ,
            "Ｚｚ".succ,
            "Ｚ＃ｚ".succ,
            "a9".succ,
            "-9".succ,
            "9".succ,
            "09".succ,
            "1.9.9".succ,
            "v9.9.9".succ,
            ".".succ,
            "".succ,
            "AZ".succ,
            "1##9".succ,
            "1&&Z".succ,
            "z&&Z".succ,
            "Ρ".succ,
            "を".succ,
            "9Zz9".succ,
            "###".succ
        ]"#####,
        r#"12.times.reduce("ン"){|c|c.succ}"#,
    ]);
}

#[test]
fn pack_unpack() {
    run_tests(&[
        r#"
        [
            "\x00\x01\x02\x03\x04\x05\x06\x07\x08".unpack('csl'),
            "\x00\x01\x02\x03\x04\x05\x06".unpack1('q'),
            "\x00\x01\x02\x03\x04\x05\x06".unpack1('Q'),
            "\x00\x01\x02\x03\x04\x05\x06\x07".unpack1('q'),
            "\x00\x01\x02\x03\x04\x05\x06\x07".unpack1('Q'),
            "\x00\x01\x02\x03\x04\x05\x06\x07\x08".unpack1('q'),
            "\x00\x01\x02\x03\x04\x05\x06\x07\x08".unpack1('Q'),
            "\x00\x01\x02".unpack1('l'),
            "\x00\x01\x02".unpack1('L'),
            "\x00\x01\x02\x03".unpack1('l'),
            "\x00\x01\x02\x03".unpack1('L'),
            "\x00\x01\x02\x03\x04".unpack1('l'),
            "\x00\x01\x02\x03\x04".unpack1('L'),
            "\x00".unpack1('s'),
            "\x00".unpack1('S'),
            "\x00\x01".unpack1('s'),
            "\x00\x01".unpack1('S'),
            "\x00\x01\x02".unpack1('s'),
            "\x00\x01\x02".unpack1('S'),
            "\x00".unpack1('c'),
            "\x00".unpack1('C'),
            "\x00\x01".unpack1('c'),
            "\x00\x01".unpack1('C'),
            "\x01\xFE".unpack1("c*"),
            "Ruby".unpack("c*"),
            "Ruby".unpack1("c*"),
            "戦闘妖精雪風".unpack("c*"),
            "戦闘妖精雪風".unpack1("c*"),
            "\x01\xFE".unpack1("C*"),
            "Ruby".unpack("C*"),
            "Ruby".unpack1("C*")
        ]"#,
        r#"
        [
            "\x01\xFE".unpack("c*"),
            [1, -2].pack("c*"),
            [1, 254].pack("c*"),
            "\x01\xFE".unpack("C*"),
            [1, -2].pack("C*"),
            [1, 254].pack("C*"),
            "\x01\x02\xFE\xFD".unpack("s*"),
            [513, 65022].pack("s*"),
            [513, -514].pack("s*"),
            "\x01\x02\xFE\xFD".unpack("s*"),
            [258, 65277].pack("s*"),
            [258, -259].pack("s*"),
            [0,1,-1,32767,-32768,65535].pack("n*"),
            "\x00\x00\x00\x01\xFF\xFF\x7F\xFF\x80\x00\xFF\xFF".unpack("n*"),
            [0,1,-1].pack("N*"),
            "\x00\x00\x00\x00\x00\x00\x00\x01\xFF\xFF\xFF\xFF".unpack("N*"),
            [97, 98].pack("CxC"),
            [97, 98].pack("Cx3C"),
            [97, 98].pack("Cx*C"),
            "abc".unpack("CxC"),
            [97, 98, 99].pack("CCXC"),
            "abcdef".unpack("x*XC"),
            "\x01\xFE".unpack("h*"),
            "\x01\xFE".unpack("h3"),
            "\x01\xFE".unpack("H*"),
            "\x01\xFE".unpack("H3"),
            [0,1,65535].pack("v*"),
            "\x01\x00\xFF\x7F\x00\x80".unpack("v*"),
            [0,1,4294967295].pack("V*"),
            "\x01\x00\x00\x00\xFF\xFF\xFF\x7F\x00\x00\x00\x80".unpack("V*"),
            [0x1234].pack("v"),
            [0x12345678].pack("V")
        ]"#,
    ]);

    run_test_error(r#""abc".unpack("Cx3C")"#);
}

#[test]
fn unpack1g_dump_group() {
    run_tests(&[
        r#"'a'.b.encoding.inspect"#,
        r#""abc\r\n\f\x70'\b10\\\"魁\u1234".dump"#,
        r#""abc\r\n\f\x80'\b10\\\"魁\u1234".b"#,
    ]);
}

#[test]
fn unpack1_offset() {
    run_tests(&[
        r#""\x01\x02\x03\x04\x05\x06\x07\x08".unpack1("L", offset: 4)"#,
        r#""\x01\x02\x03\x04\x05\x06\x07\x08".unpack1("L", offset: 0)"#,
        r#""\x01\x02\x03\x04\x05\x06\x07\x08".unpack("CC", offset: 2)"#,
        r#""\x01\x02\x03\x04".unpack1("L")"#,
        r#""\x01\x02".unpack("CC")"#,
    ]);
    run_test_error(r#""\x01\x02\x03".unpack1("C", offset: 10)"#);
    run_test_error(r#""\x01\x02\x03".unpack("C", offset: -1)"#);
    // CRuby distinguishes the negative-offset message from the
    // out-of-range one.
    run_tests(&[
        r#"begin; "a".unpack("C", offset: -1); rescue ArgumentError => e; e.message; end"#,
        r#"begin; "a".unpack("C", offset: 5); rescue ArgumentError => e; e.message; end"#,
    ]);
}

#[test]
fn pack_unpack_float() {
    run_tests(&[
        r#"[1.5].pack("E")"#,
        r#"[1.5].pack("E").unpack1("E")"#,
        r#"[1.5, -2.25, 0.0].pack("E*").unpack("E*")"#,
        r#"[1.5].pack("e")"#,
        r#"[1.5].pack("e").unpack1("e")"#,
        r#"[1.5, -2.25].pack("e*").unpack("e*")"#,
        r#"[1.5].pack("G")"#,
        r#"[1.5].pack("G").unpack1("G")"#,
        r#"[1.5].pack("g")"#,
        r#"[1.5].pack("g").unpack1("g")"#,
        r#"[3.14].pack("d").unpack1("d")"#,
        r#"[3.14].pack("D").unpack1("D")"#,
        r#"[3.14].pack("f").unpack1("f")"#,
        r#"[3.14].pack("F").unpack1("F")"#,
    ]);
}

#[test]
fn string_bytesplice() {
    run_tests(&[
        // bytesplice(index, length, str)
        r#"s = "hello world"; s.bytesplice(5, 1, "---"); s"#,
        r#"s = "hello"; s.bytesplice(0, 1, "H"); s"#,
        r#"s = "hello"; s.bytesplice(5, 0, " world"); s"#,
        r#"s = "hello world"; s.bytesplice(-5, 5, "WORLD"); s"#,
        // bytesplice(index, length, str, str_index, str_length)
        r#"s = "hello world"; s.bytesplice(0, 5, "HELLO WORLD", 0, 5); s"#,
        r#"s = "hello world"; s.bytesplice(6, 5, "BEAUTIFUL WORLD", 10, 5); s"#,
        // bytesplice(range, str)
        r#"s = "hello world"; s.bytesplice(0..4, "HELLO"); s"#,
        r#"s = "hello world"; s.bytesplice(0...5, "HELLO"); s"#,
        // bytesplice(range, str, str_range)
        r#"s = "hello world"; s.bytesplice(0..4, "HELLO WORLD", 0..4); s"#,
        // return value is self
        r#"s = "hello"; r = s.bytesplice(0, 1, "H"); r.equal?(s)"#,
        // negative index
        r#"s = "hello"; s.bytesplice(-5, 5, "HELLO"); s"#,
        // insert at end
        r#"s = "hello"; s.bytesplice(5, 0, "!"); s"#,
        // UTF-8 splice at character boundary
        r#"s = "あいう"; s.bytesplice(0, 3, "X"); s"#,
        r#"s = "あいう"; s.bytesplice(3, 3, "X"); s"#,
        r#"s = "あいう"; s.bytesplice(6, 3, "え"); s"#,
        // UTF-8 splice at boundary, replace with ASCII
        r#"s = "あいう"; s.bytesplice(3, 3, "B"); s"#,
    ]);
    // UTF-8 + ASCII-8BIT (ascii-only) at char boundary
    run_test(
        r##"
            s = "あいう"
            s.bytesplice(0, 3, "AB".force_encoding("ASCII-8BIT"))
            [s, s.encoding == Encoding::UTF_8]
        "##,
    );
    // ASCII-8BIT string: no boundary check, splice freely
    run_test(
        r##"
            s = "\xe3\x81\x82\xe3\x81\x84".force_encoding("ASCII-8BIT")
            s.bytesplice(1, 2, "AB")
            s.bytes.to_a
        "##,
    );
    // src string UTF-8, valid boundary in src range
    run_test(r#"s = "hello"; s.bytesplice(0, 5, "あいう", 0, 3); s"#);
    // bytesplice(range, str, str_range) with valid boundaries
    run_test(r#"s = "hello"; s.bytesplice(0..4, "あいう", 0..2); s"#);
}

#[test]
fn string_bytesplice_boundary_error() {
    // UTF-8: start offset not on character boundary
    run_test_error(r#"s = "あいう"; s.bytesplice(1, 2, "X")"#);
    // UTF-8: end offset not on character boundary
    run_test_error(r#"s = "あいう"; s.bytesplice(0, 2, "X")"#);
    // UTF-8 range form: start not on boundary
    run_test_error(r#"s = "あいう"; s.bytesplice(1..2, "X")"#);
    // UTF-8 range form: end not on boundary
    run_test_error(r#"s = "あいう"; s.bytesplice(0..1, "X")"#);
    // src string UTF-8: non-boundary in src range (index, length form)
    run_test_error(r#"s = "hello"; s.bytesplice(0, 5, "あいう", 1, 2)"#);
    // src string UTF-8: non-boundary in src range (range form)
    run_test_error(r#"s = "hello"; s.bytesplice(0..4, "あいう", 1..2)"#);
    // wrong number of arguments (1 arg)
    run_test_error(r#""hello".bytesplice("x")"#);
    // wrong number of arguments (4 args)
    run_test_error(r#""hello".bytesplice(0, 1, "x", 0)"#);
    // Range with negative end (exclude_end=false)
    run_test(r#"s = "hello world"; s.bytesplice(0..-6, "HELLO"); s"#);
    run_test(r#"s = "hello world"; s.bytesplice(0..-1, "BYE"); s"#);
    // Range with negative end (exclude_end=true)
    run_test(r#"s = "hello world"; s.bytesplice(0...-6, "HELLO"); s"#);
    run_test(r#"s = "hello world"; s.bytesplice(0...-1, "HELLO"); s"#);
    // Negative end resolves to < start => len=0 (insert)
    run_test(r#"s = "hello"; s.bytesplice(0..-7, "X"); s"#);
    run_test(r#"s = "hello"; s.bytesplice(0...-7, "X"); s"#);
    run_test(r#"s = "hello"; s.bytesplice(0..-100, "X"); s"#);
    // Negative start out of range => RangeError
    run_test_error(r#"s = "hello"; s.bytesplice(-100..-1, "X")"#);
    // bytesplice(range, str, str_range) with negative end in str_range
    run_test(r#"s = "hello world"; s.bytesplice(0..4, "HELLO WORLD", 0..-7); s"#);
    run_test(r#"s = "hello world"; s.bytesplice(0..4, "HELLO WORLD", 0...-7); s"#);
    // str_range with very negative end => len=0
    run_test(r#"s = "hello world"; s.bytesplice(0..4, "ABCDE", 0..-100); s"#);
    // str_range with negative start out of range => RangeError
    run_test_error(r#"s = "hello"; s.bytesplice(0..4, "AB", -100..-1)"#);
}

#[test]
fn string_casecmp() {
    run_tests(&[
        // string_casecmp_invalid_utf8
        r#""\xc3".casecmp("\xe3")"#,
        r#""\xc3".casecmp("\xc3")"#,
        r#""a".casecmp("A")"#,
        r#""abc".casecmp("ABC")"#,
        // string_casecmp_p_encoding
        // Binary vs binary: ASCII-only case-insensitive comparison
        r#""\x41".b.casecmp?("\x61".b)"#,
        // Binary vs binary: non-ASCII bytes are compared as-is
        r#""\xC3".b.casecmp?("\xE3".b)"#,
        // Binary vs UTF-8: incompatible encodings return nil
        r#""\xC3".b.casecmp?("abc")"#,
        // UTF-8 vs UTF-8: Unicode case folding
        r#""ä".casecmp?("Ä")"#,
    ]);
}

/// `#casecmp?` compares *folded* text, and `#downcase(:fold)` is
/// what folds it (#1425). Folding is not lowercasing: `ß` and `ss`
/// are the same string, both sigmas fold to one, and the micro sign
/// folds to mu — 297 characters where `char::to_lowercase` is not
/// the answer.
#[test]
fn string_case_folding() {
    let mut v: Vec<String> = vec![];
    // A character from each shape the table has: an expansion, a
    // one-for-one remap, a decomposition, and the sigmas.
    for cp in [
        0xDF, 0xB5, 0x149, 0x17F, 0x1F0, 0x345, 0x390, 0x3B0, 0x3C2, 0x3C3, 0x1E9E, 0x1C4, 0x1C5,
        0x1C6, 0xFB00, 0xFB05, 0xFB06, 0xFB17, 0x130, 0x131, 0x4D0,
    ] {
        v.push(format!(
            r#"[0x{cp:X}].pack("U").downcase(:fold).codepoints"#
        ));
        v.push(format!(r#"[0x{cp:X}].pack("U").downcase.codepoints"#));
        v.push(format!(r#"[0x{cp:X}].pack("U").upcase.codepoints"#));
    }
    for (a, b) in [
        (r"ss", r"ß"),
        (r"SS", r"ß"),
        (r"ẞ", r"ß"),
        (r"µ", r"μ"),
        (r"ς", r"σ"),
        (r"ﬀ", r"ff"),
        (r"straße", r"STRASSE"),
        (r"abc", r"ABC"),
        (r"abc", r"abd"),
    ] {
        v.push(format!(r#""{a}".casecmp?("{b}")"#));
        v.push(format!(r#""{b}".casecmp?("{a}")"#));
        v.push(format!(r#""{a}".casecmp("{b}")"#));
    }
    let refs: Vec<&str> = v.iter().map(|s| s.as_str()).collect();
    run_tests(&refs);
}

/// A grapheme cluster is a run of *characters* (#1425): the bytes
/// that spell them are the encoding's business, and a byte that
/// spells none stands alone.
#[test]
fn string_grapheme_clusters_broken_and_wide() {
    run_tests(&[
        // A byte that is not a character is its own cluster…
        r#"[0xA4].pack("C").force_encoding("UTF-8").grapheme_clusters.map(&:bytes)"#,
        r#"[0x61, 0xFF, 0x62].pack("C*").force_encoding("UTF-8").grapheme_clusters.map(&:bytes)"#,
        // …but a sequence that merely ran out of bytes is nobody's:
        // the walk stops there, as CRuby's does.
        r#"[0x61, 0xC3].pack("C*").force_encoding("UTF-8").grapheme_clusters.map(&:bytes)"#,
        r#"[0x07, 0xE4, 0xBB].pack("C*").force_encoding("UTF-8").grapheme_clusters.map(&:bytes)"#,
        r#"[0x5D, 0x9E, 0x09, 0x46, 0xC3, 0xCC].pack("C*").force_encoding("UTF-8")
                 .each_grapheme_cluster.to_a.map(&:bytes)"#,
        // The wide encodings cluster like UTF-8 and hand back their
        // own code units: the flag is one cluster of six characters.
        r#"%w[UTF-16LE UTF-16BE UTF-32LE UTF-32BE].map { |e|
                 [0x61, 0x62, 0x1F3F3, 0xFE0F, 0x200D, 0x1F308, 0x1F43E].pack("U*").encode(e)
                   .grapheme_clusters.map(&:bytesize)
               }"#,
        r#"s = [0x61, 0x62, 0x1F3F3, 0xFE0F, 0x200D, 0x1F308, 0x1F43E].pack("U*")
               s.encode("UTF-16LE").grapheme_clusters.map { |c| c.encode("UTF-8") } ==
                 s.grapheme_clusters"#,
        // A code unit cut short at the end is nobody's cluster, and
        // neither is a high surrogate whose low half went with it —
        // the same "it merely ran out of bytes" rule the UTF-8 walk
        // follows, one and two levels up.
        r#"%w[UTF-16LE UTF-16BE UTF-32LE UTF-32BE].map { |e|
                 b = [0x61, 0x1F3F3].pack("U*").encode(e).bytes
                 (1..3).map { |cut| b[0, b.size - cut].pack("C*").force_encoding(e)
                                     .grapheme_clusters.map(&:bytesize) }
               }"#,
        r#"[0x61, 0x00, 0x62].pack("C*").force_encoding("UTF-16LE")
                 .grapheme_clusters.map(&:bytes)"#,
        r#"[0x61, 0, 0, 0, 0x62].pack("C*").force_encoding("UTF-32LE")
                 .grapheme_clusters.map(&:bytes)"#,
        // …and a pure-ASCII Emacs-Mule string, whose length is its
        // byte count and needs no walk at all.
        r#"s = "a\tb\n".dup.force_encoding("Emacs-Mule")
               [s.length, s.valid_encoding?, s.chars, s.scrub("?").bytes]"#,
        r#"e = "".dup.force_encoding("Emacs-Mule"); [e.length, e.valid_encoding?]"#,
        // A *lone* surrogate is deliberately not pinned here: CRuby
        // re-syncs its UTF-16 walk a byte at a time there, so it
        // answers `[[0], [216, 97]]` for `00 D8 61 00` and drops
        // the last byte. Nothing depends on that, and no spec
        // covers it.
    ]);
}

#[test]
fn string_casecmp_p_invalid_utf8() {
    // `"\xc3"` is a UTF-8 tagged string with an invalid byte sequence
    // (matching CRuby's source-encoding semantics), so casecmp? raises
    // ArgumentError just as CRuby does.
    run_test_error(r#""\xc3".casecmp?("\xc3")"#);
    run_test_error(r#""\xc3".casecmp?("\xe3")"#);
    run_test(r#""a".casecmp?("A")"#);
    run_test(r#""abc".casecmp?("ABC")"#);
}

#[test]
fn string_xnn_literal_is_utf8() {
    run_tests(&[
        // Source-file `\xNN` escapes inherit the source (UTF-8) encoding
        // regardless of whether the resulting bytes form valid UTF-8,
        // matching CRuby.
        r#""\xC3\xA9".encoding.name"#,
        r#""\xC3\xA9".valid_encoding?"#,
        r#""\xA9".encoding.name"#,
        r#""\xA9".valid_encoding?"#,
        r#""\xe3\x81\x82".encoding.name"#,
        r#""\xe3\x81\x82".valid_encoding?"#,
    ]);
}

#[test]
fn string_multibyte_char_boundary_check() {
    run_tests(&[
        // é (UTF-8 0xC3 0xA9) is a single character; start_with?/end_with?
        // on a mid-character byte must return false even though the byte
        // literally matches.
        r#""\xC3\xA9".start_with?("\xC3")"#,
        r#""\xC3\xA9".end_with?("\xA9")"#,
        // 3-byte sequence for あ (UTF-8 0xE3 0x81 0x82)
        r#""\xe3\x81\x82".end_with?("\x82")"#,
        r#""\xe3\x81\x82".start_with?("\xe3")"#,
        // Full-character match still succeeds.
        r#""\xC3\xA9".start_with?("\xC3\xA9")"#,
        r#""\xC3\xA9".end_with?("\xC3\xA9")"#,
    ]);
}

#[test]
fn string_index_at_end() {
    run_tests(&[
        r#""blablabla".index("", 9)"#,
        r#""blablabla".index("", 10)"#,
        r#""abc".index("", 3)"#,
        r#""abc".index("", 0)"#,
    ]);
}

#[test]
fn string_rindex_zero_width() {
    run_tests(&[
        r#""blablabla".rindex(/.{0}/)"#,
        r#""blablabla".rindex(/.*/)"#,
        r#""hello".rindex(/.{0}/)"#,
    ]);
}

#[test]
fn string_rindex_string() {
    run_tests(&[
        // string_rindex_string_basic
        r#""hello".rindex("l")"#,
        r#""hello".rindex("ll")"#,
        r#""hello".rindex("z")"#,
        r#""ababab".rindex("ab")"#,
        r#""hello".rindex("hello")"#,
        // Long haystack with many occurrences: the previous
        // implementation paid a regex match per char boundary.
        r#"("foo bar baz " * 50).rindex("bar")"#,
        // string_rindex_string_with_pos
        // pos clamps the maximum match-start position.
        r#""hello".rindex("l", 2)"#,
        r#""hello".rindex("l", 1)"#,
        r#""hello".rindex("l", 100)"#,    // positive clamp
        r#""hello".rindex("hello", -1)"#, // negative-but-in-range
        r#""hello".rindex("a", -100)"#,   // negative overflow → nil
        r#""ababab".rindex("ab", 3)"#,
        // string_rindex_string_empty_needle
        // Empty needle returns `pos` (capped at char_len).
        r#""hello".rindex("")"#,
        r#""hello".rindex("", 3)"#,
        r#""hello".rindex("", 100)"#,
        r#""".rindex("")"#,
        // string_rindex_string_utf8
        // Char-level positions on multibyte strings.
        r#""あいうあいう".rindex("いう")"#,
        r#""あいうあいう".rindex("いう", 2)"#,
        r#""あいうあいう".rindex("い")"#,
        // Match at the start.
        r#""あいう".rindex("あ")"#,
    ]);
}

#[test]
fn string_rindex_string_invalid_utf8() {
    // CRuby allows String needles on broken-UTF-8 receivers (only
    // the Regexp path raises): the search runs on encoding-aware
    // character boundaries, counting each broken byte as one char.
    run_tests(&[
        r#""\xC3".dup.force_encoding("UTF-8").rindex("a")"#,
        r#""ab\xC3cd".dup.force_encoding("UTF-8").rindex("c")"#,
    ]);
}

#[test]
fn string_split_invalid_utf8() {
    run_test_error(r#""\xDF".force_encoding("UTF-8").split"#);
    run_test_error(r#""\xDF".force_encoding("UTF-8").split(":")"#);
}

#[test]
fn implicit_to_str_include() {
    run_test(
        r#"
            class MyStr
              def to_str
                "world"
              end
            end
            "hello world".include?(MyStr.new)
            "#,
    );
}

#[test]
fn implicit_to_str_start_with() {
    run_test(
        r#"
            class MyStr
              def to_str
                "hel"
              end
            end
            "hello".start_with?(MyStr.new)
            "#,
    );
}

#[test]
fn implicit_to_str_end_with() {
    run_test(
        r#"
            class MyStr
              def to_str
                "llo"
              end
            end
            "hello".end_with?(MyStr.new)
            "#,
    );
}

#[test]
fn to_int_conversion() {
    run_test(
        r#"
            class MyInt
              def to_int
                3
              end
            end
            "abc" * MyInt.new
            "#,
    );
    run_test(
        r#"
            class MyInt
              def to_int
                10
              end
            end
            "hello".ljust(MyInt.new, ".")
            "#,
    );
    run_test(
        r#"
            class MyInt
              def to_int
                10
              end
            end
            "hello".center(MyInt.new, ".")
            "#,
    );
    run_test(
        r#"
            class MyInt
              def to_int
                1
              end
            end
            "hello".getbyte(MyInt.new)
            "#,
    );
}

#[test]
fn succ_bang_pack_group() {
    run_tests(&[
        r#"s = "a"; s.succ!; s"#,
        r#"s = "az"; s.succ!; s"#,
        r#"s = "zz"; s.succ!; s"#,
        r#"s = "9"; s.succ!; s"#,
        r#""hello".insert(0, "X")"#,
        r#""hello".insert(2, "X")"#,
        // pack 'a' — null padded
        r#"["abc"].pack("a")"#,
        r#"["abc"].pack("a3")"#,
        r#"["abc"].pack("a5")"#,
        r#"["abc"].pack("a*")"#,
        r#"["a", "b"].pack("a3a3")"#,
        // unpack 'a' — raw bytes
        r#""abc\0\0".unpack("a3")"#,
        r#""abc\0\0".unpack("a*")"#,
        r#""abc\0\0".unpack("a5")"#,
        r#""abc".unpack("a")"#,
        r#""abcdef".unpack("a3a3")"#,
        // pack 'A' — space padded
        r#"["abc"].pack("A")"#,
        r#"["abc"].pack("A3")"#,
        r#"["abc"].pack("A5")"#,
        r#"["abc"].pack("A*")"#,
        // unpack 'A' — strips trailing spaces and nulls
        r#""abc  ".unpack("A5")"#,
        r#""abc\0\0".unpack("A5")"#,
        r#""abc  ".unpack("A*")"#,
        r#""abc".unpack("A")"#,
        // pack 'Z' — null-terminated
        r#"["abc"].pack("Z")"#,
        r#"["abc"].pack("Z5")"#,
        r#"["abc"].pack("Z*")"#,
        // unpack 'Z' — stops at null
        r#""abc\0def".unpack("Z*")"#,
        r#""abc\0def".unpack("Z3")"#,
        r#""abc\0def".unpack("Z5")"#,
        // Base64
        r#"["hello"].pack("m")"#,
        r#"["hello"].pack("m0")"#,
        r#"["hello"].pack("m").unpack("m")"#,
        r#"[""].pack("m")"#,
        r#"["a"].pack("m")"#,
        r#"["ab"].pack("m")"#,
        r#"["abc"].pack("m")"#,
        // MIME quoted-printable
        r#"["hello"].pack("M")"#,
        r#"["hello=world"].pack("M")"#,
        r#"["hello"].pack("M").unpack("M")"#,
        // UU encoding
        r#"["hello"].pack("u")"#,
        r#"["hello"].pack("u").unpack("u")"#,
        r#"["abc"].pack("u")"#,
        // BER compressed integer
        r#"[0].pack("w")"#,
        r#"[127].pack("w")"#,
        r#"[128].pack("w")"#,
        r#"[16384].pack("w")"#,
        r#"[0, 127, 128, 16384].pack("w*")"#,
        r#"[0, 127, 128, 16384].pack("w*").unpack("w*")"#,
        r#""\x00\x7f\x81\x00\x81\x80\x00".unpack("w*")"#,
    ]);
}

#[test]
fn pack_unpack_at_pos() {
    // @ template (AtPos) in pack and unpack
    run_test_no_result_check(
        r#"
            packed = [65].pack("C@3")
            raise "expected 3 bytes" unless packed.bytesize == 3
            raise "expected 65 at pos 0" unless packed.bytes[0] == 65
            "#,
    );
}

#[test]
fn pack_template_huge_count_raises_rangeerror() {
    // security/cve_2018_8778: an overflow-scale count in a pack/unpack
    // template raises RangeError "pack length too big" (CRuby caps the
    // count at a C long). Previously the unchecked digit accumulation
    // overflowed usize and aborted the process via a non-unwinding
    // panic. In-range templates keep working.
    run_test(
        r#"
            r = []
            [["@99999999999999999999999999", :unpack],
             ["a99999999999999999999999999", :unpack],
             ["@18446744073709551615",       :unpack]].each do |tmpl, _|
              begin
                "a".unpack(tmpl)
                r << :no_raise
              rescue RangeError => e
                r << e.message
              end
            end
            begin
              [1].pack("C99999999999999999999999999")
              r << :no_raise
            rescue RangeError => e
              r << e.message
            end
            r << "ab".unpack("@1a1")
            r
            "#,
    );
}

#[test]
fn pack_template_comments() {
    // # starts a comment until end of line
    run_test(r#"[65, 66].pack("C # first byte\nC")"#);
}

#[test]
fn pack_template_whitespace() {
    // Whitespace in templates is ignored
    run_test(r#"[65, 66].pack("C C")"#);
}

#[test]
fn pack_pointer_error() {
    // p/P should raise an error
    run_test_error(r#"[1].pack("p")"#);
    run_test_error(r#"[1].pack("P")"#);
}

#[test]
fn pack_unpack_j_big_m_group() {
    run_tests(&[
        // j/J templates (intptr_t / uintptr_t, same as q/Q on x86-64)
        r#"[42].pack("j").unpack1("j")"#,
        r#"[42].pack("J").unpack1("J")"#,
        r#"[-1].pack("j").unpack1("j")"#,
        // M unpack: =\n is a soft line break (removed)
        r#""hello=\nworld".unpack("M")"#,
        // =\r\n is also a soft line break
        r#""hello=\r\nworld".unpack("M")"#,
        // =\r alone is NOT a soft line break (kept as-is)
        r#""hello=\rworld".unpack("M")"#,
        // =XX hex decoding
        r#""=41=42=43".unpack("M")"#,
        // Mixed content
        r#""line1=\r\nline2=\nline3".unpack("M")"#,
    ]);
}

#[test]
fn to_str_coercion() {
    // String.new calls to_str
    run_test(
        r#"
            class Foo; def to_str; "hello"; end; end
            String.new(Foo.new)
            "#,
    );
    // String#replace calls to_str
    run_test(
        r#"
            class Foo; def to_str; "world"; end; end
            s = "hello"
            s.replace(Foo.new)
            s
            "#,
    );
    // Array#join calls to_str on separator
    run_test(
        r#"
            class Foo; def to_str; "-"; end; end
            [1, 2, 3].join(Foo.new)
            "#,
    );
    // String#chomp calls to_str on separator
    run_test(
        r#"
            class Foo; def to_str; "lo"; end; end
            "hello".chomp(Foo.new)
            "#,
    );
    // String#ljust calls to_str on padding
    run_test(
        r#"
            class Foo; def to_str; "*"; end; end
            "hi".ljust(10, Foo.new)
            "#,
    );
    // String#center calls to_str on padding
    run_test(
        r#"
            class Foo; def to_str; "-"; end; end
            "hi".center(10, Foo.new)
            "#,
    );
}

#[test]
fn to_int_coercion() {
    // Float#ceil calls to_int on ndigits
    run_test(
        r#"
            class Foo; def to_int; 2; end; end
            3.14159.ceil(Foo.new)
            "#,
    );
    // Float#round calls to_int on ndigits
    run_test(
        r#"
            class Foo; def to_int; 1; end; end
            3.14159.round(Foo.new)
            "#,
    );
    // Float#truncate calls to_int on ndigits
    run_test(
        r#"
            class Foo; def to_int; 2; end; end
            3.14159.truncate(Foo.new)
            "#,
    );
}

#[test]
fn string_implicit_conversions() {
    // String#<=> with to_str
    run_test_with_prelude(
        r#""hello" <=> o"#,
        r#"class C; def to_str; "hello"; end; end; o = C.new"#,
    );
    run_test_with_prelude(
        r#""abc" <=> o"#,
        r#"class C; def to_str; "def"; end; end; o = C.new"#,
    );
}

#[test]
fn string_shl_to_str_coercion() {
    // String#<< should call to_str on non-String arguments
    run_test_with_prelude(
        r#"s = "hello"; s << o; s"#,
        r#"class C; def to_str; " world"; end; end; o = C.new"#,
    );
}

#[test]
fn string_split_to_str_coercion() {
    // String#split should call to_str on separator argument
    run_test_with_prelude(
        r#""a,b,c".split(o)"#,
        r#"class C; def to_str; ","; end; end; o = C.new"#,
    );
}

#[test]
fn string_split_empty_sep_with_limit() {
    // sep "" + negative limit: yields every character and a
    // trailing empty element (CRuby parity), with and without a
    // block.
    run_tests(&[
        r##""abcde".split("", -1)"##,
        r##""abcde".split("", -3)"##,
        // Block form returns self; capture yielded chars in an
        // array so the test result reflects what the block saw.
        r##"a = []; "abcde".split("", -1) {|c| a << c }; a"##,
        r##"a = []; "abc".split("", -2) {|c| a << c }; [a, "abc".split("", -2) {}]"##,
        // sep "" + limit ≤ string length: take (limit-1) chars,
        // last element is the remainder.
        r##""abcde".split("", 3)"##,
        r##""abcde".split("", 1)"##,
        r##""abcde".split("", 5)"##,
        r##"a = []; "abcde".split("", 3) {|c| a << c }; a"##,
        r##"a = []; "hello".split("", 2) {|c| a << c }; [a, "hello".split("", 2) {}]"##,
    ]);
}

#[test]
fn string_split_with_block() {
    // Non-empty plain-String separator with block: block runs
    // once per piece and the call returns self (CRuby ≥ 1.9).
    run_tests(&[
        r##"a = []; "a,b,c,,,".split(",") {|p| a << p }; a"##,
        r##"a = []; "a,b,c,,,".split(",", -1) {|p| a << p }; a"##,
        r##"a = []; "a,b,c".split(",") {|p| a << p }; "a,b,c".split(",") {}"##,
        // Whitespace splitter with block (sep = " ")
        r##"a = []; "  hello  world  ".split(" ") {|p| a << p }; a"##,
    ]);
}

#[test]
fn string_split_to_str_with_block() {
    // sep that is neither String nor Regexp but defines #to_str
    // must be coerced before splitting; the block then runs on
    // the resulting pieces.
    run_test_with_prelude(
        r##"a = []; "a,b,c".split(o) {|p| a << p }; a"##,
        r##"class C; def to_str; ","; end; end; o = C.new"##,
    );
    run_test_with_prelude(
        r##"a = []; "a,b,c,,".split(o, -1) {|p| a << p }; a"##,
        r##"class C; def to_str; ","; end; end; o = C.new"##,
    );
    // The call should return self (the receiver), not the array,
    // when a block is given.
    run_test_with_prelude(
        r##""a,b,c".split(o) {|_| }"##,
        r##"class C; def to_str; ","; end; end; o = C.new"##,
    );
}

#[test]
fn string_sub_gsub_to_str_coercion() {
    // String#sub and String#gsub should call to_str on pattern argument
    run_test_with_prelude(
        r#""abcde".sub(o, "XX")"#,
        r#"class C; def to_str; "bc"; end; end; o = C.new"#,
    );
    run_test_with_prelude(
        r#""abcbc".gsub(o, "XX")"#,
        r#"class C; def to_str; "bc"; end; end; o = C.new"#,
    );
}

#[test]
fn string_index_with_string() {
    run_tests(&[
        // String#[] with a String argument should return substring or nil
        r#""abcde"["bc"]"#,
        r#""abcde"["xy"]"#,
    ]);
}

#[test]
fn string_index_to_int_coercion() {
    // String#[] should call to_int on non-integer arguments
    run_test_with_prelude(
        r#""abcde"[o]"#,
        r#"class C; def to_int; 2; end; end; o = C.new"#,
    );
}

#[test]
fn string_scan_to_str_coercion() {
    // String#scan should call to_str on pattern argument
    run_test_with_prelude(
        r#""abcabc".scan(o)"#,
        r#"class C; def to_str; "bc"; end; end; o = C.new"#,
    );
}

#[test]
fn string_each_line_to_str_coercion() {
    // String#each_line should call to_str on separator argument
    run_test_with_prelude(
        r#"r = []; "a,b,c".each_line(o) { |l| r << l }; r"#,
        r#"class C; def to_str; ","; end; end; o = C.new"#,
    );
}

#[test]
fn string_byteindex() {
    run_test(r#""hello".byteindex("ll")"#);
    run_test(r#""hello".byteindex("ll", 3)"#);
    run_test(r#""hello".byteindex("o")"#);
    run_test(r#""hello".byteindex("h")"#);
    run_test(r#""hello".byteindex("x")"#);
    run_test(r#""hello".byteindex("lo", -3)"#);
    // Multibyte: offset on char boundary should work
    run_test(r#""わたし".byteindex("た")"#);
    // Multibyte: offset inside a multibyte char should raise IndexError
    run_test_error(r#""わたし".byteindex(/た/, 1)"#);
    // Type errors must use CRuby's "no implicit conversion" wording.
    run_test_error(r#""abc".byteindex(nil)"#);
    run_test_error(r#""abc".byteindex(true)"#);
    run_test_error(r#""abc".byteindex(:a)"#);
    run_test_error(r#""abc".byteindex(97)"#);
}

#[test]
fn string_byterindex() {
    run_tests(&[
        // string_byterindex_basics
        // String pattern, default offset (= bytesize): last occurrence.
        r#""blablabla".byterindex("a")"#,
        r#""blablabla".byterindex("la")"#,
        r#""blablabla".byterindex("bla")"#,
        r#""blablabla".byterindex("abla")"#,
        r#""blablabla".byterindex("blablabla")"#,
        // No match.
        r#""blablabla".byterindex("z")"#,
        r#""blablabla".byterindex("blablablabla")"#,
        // Empty pattern returns the offset (or bytesize if not given).
        r#""blablabla".byterindex("")"#,
        r#""blablabla".byterindex("", 0)"#,
        r#""blablabla".byterindex("", 5)"#,
        r#""blablabla".byterindex("", 10)"#, // clamped
        // string_byterindex_with_offset
        r#""blablabla".byterindex("blab", 0)"#,
        r#""blablabla".byterindex("blab", 3)"#,
        r#""blablabla".byterindex("blab", 6)"#,
        // Negative offset: counts from end.
        r#""blablabla".byterindex("bla", -1)"#,
        r#""blablabla".byterindex("bla", -100)"#, // out of range -> nil
        // string_byterindex_regex
        r#""blablabla".byterindex(/bla/)"#,
        r#""blablabla".byterindex(/.{1}/)"#,
        r#""blablabla".byterindex(/.l./)"#,
        r#""blablabla".byterindex(/bla|a/)"#,
        // Anchors.
        r#""blablabla".byterindex(/\A/)"#,
        r#""blablabla".byterindex(/\z/)"#,
        r#""blablabla\n".byterindex(/\Z/)"#,
        // string_byterindex_multibyte
        r#""ありがりがとう".byterindex("が")"#,    // 12
        r#""ありがりがとう".byterindex(/が/)"#,    // 12
        r#""ありがりがとう".byterindex("が", 9)"#, // 6
    ]);
}

#[test]
fn string_byterindex_type_errors() {
    run_test_error(r#""abc".byterindex(nil)"#);
    run_test_error(r#""abc".byterindex(true)"#);
    run_test_error(r#""abc".byterindex(false)"#);
    run_test_error(r#""abc".byterindex(:a)"#);
    run_test_error(r#""abc".byterindex(97)"#);
    run_test_error(r#""abc".byterindex("a", nil)"#);
}

#[test]
fn string_byterindex_offset_in_multibyte_raises() {
    run_test_error(r#""わ".byterindex("", 1)"#);
    run_test_error(r#""わ".byterindex("", 2)"#);
    run_test_error(r#""わ".byterindex("", -1)"#);
    run_test_error(r#""わ".byterindex("", -2)"#);
}

#[test]
fn string_to_c_r() {
    run_tests(&[
        // string_to_c
        r#""1+2i".to_c.inspect"#,
        r#""3".to_c.inspect"#,
        r#""i".to_c.inspect"#,
        r#""".to_c.inspect"#,
        r#""-3+4i".to_c.inspect"#,
        // string_to_r
        r#""1/3".to_r.inspect"#,
        r#""0.5".to_r.inspect"#,
        r#""1".to_r.inspect"#,
        r#""".to_r.inspect"#,
    ]);
}

#[test]
fn slice_bang_with_string() {
    run_tests(&[
        r#"s = "hello world"; s.slice!("world"); s"#,
        r#"s = "hello"; s.slice!("xyz")"#,
        r#"s = "abcabc"; s.slice!("bc"); s"#,
    ]);
}

#[test]
fn slice_bang_with_to_int() {
    run_test(
        r#"
            class MyIdx; def to_int; 1; end; end
            s = "hello"
            s.slice!(MyIdx.new)
            "#,
    );
}

#[test]
fn string_mul_overflow() {
    run_test_no_result_check(
        r#"
            begin
              "abc" * (2**62)
            rescue ArgumentError => e
              raise "wrong error" unless e.message.include?("too big")
            end
            "#,
    );
    run_test(r#""" * 1000000"#);
    run_test(r#""ab" * 3"#);
}

#[test]
fn unicode_normalize() {
    run_tests(&[
        r##""café".unicode_normalize(:nfc).bytes.to_a"##,
        r##""café".unicode_normalize(:nfd).bytes.to_a"##,
        r##""café".unicode_normalize(:nfkc).bytes.to_a"##,
        r##""café".unicode_normalize(:nfkd).bytes.to_a"##,
        r##""café".unicode_normalize.bytes.to_a"##,
        r##""ABC".unicode_normalize"##,
    ]);
    run_test(
        r#"
            s = "café".dup
            s.unicode_normalize!(:nfd)
            s.bytes.to_a
            "#,
    );
    run_test_error(r#""café".unicode_normalize(:bad)"#);
}

#[test]
fn string_hash() {
    // Hash values differ between monoruby and CRuby, so assert the
    // Object#hash contract (equal content -> equal hash) instead.
    run_tests(&[
        r#""hello".hash == "hello".hash"#,
        r#""b".hash == "b".hash"#,
        r#"s1 = "hello"; s2 = "hel" + "lo"; s1.hash == s2.hash"#,
        r#""".hash == "".hash"#,
        r#""café".hash == "café".hash"#,
        r#""a".hash == "b".hash"#,
        r#""hello".hash.is_a?(Integer)"#,
    ]);
}

#[test]
fn string_inspect() {
    run_tests(&[
        // ASCII
        r##""hello".inspect"##,
        r##""line1\nline2".inspect"##,
        r##""tab\there".inspect"##,
        r##""quote\"here".inspect"##,
        r##""back\\slash".inspect"##,
        // UTF-8 printable chars displayed inline
        r##""café".inspect"##,
        r##""André".inspect"##,
        r##""日本語".inspect"##,
        r##""emoji: 🎉".inspect"##,
        // Control characters use \uNNNN in UTF-8
        r##""\x00".inspect"##,
        r##""\x01".inspect"##,
        r##""\x1f".inspect"##,
        // Named escapes
        r##""\a\b\t\n\v\f\r\e".inspect"##,
        // Empty string
        r##""".inspect"##,
    ]);
}

#[test]
fn string_chr() {
    run_tests(&[
        r##""hello".chr"##,
        r##""".chr"##,
        r##""日本語".chr"##,
        r##""\u{77082}abc".chr"##,
    ]);
}

#[test]
fn string_append_as_bytes() {
    run_test(
        r##"
            s = "hello".b
            s.append_as_bytes("\xE2\x82", 12, 43, "\xAC")
            [s.bytes, s.encoding.to_s]
            "##,
    );
    run_test(
        r##"
            s = +""
            s.append_as_bytes(0x131, 0x232, 0x333)
            s.bytes
            "##,
    );
    run_test(
        r##"
            s = "".b
            s.append_as_bytes(-1)
            s.bytes
            "##,
    );
    run_test_error(
        r##"
            s = "x".freeze
            s.append_as_bytes("y")
            "##,
    );
    run_test_error(r##""hello".append_as_bytes(:sym)"##);
}

#[test]
fn string_unicode_normalized_p() {
    run_tests(&[
        r##""abc".unicode_normalized?"##,
        r##""".unicode_normalized?"##,
        r##""ẛ̣".unicode_normalized?(:nfc)"##,
        r##""ẛ̣".unicode_normalized?(:nfd)"##,
        r##""ẛ̣".unicode_normalized?(:nfc)"##,
    ]);
    run_test_error(r##""abc".unicode_normalized?(:wat)"##);
}

#[test]
fn string_grapheme_clusters() {
    run_tests(&[
        r##""hello".grapheme_clusters"##,
        r##""".grapheme_clusters"##,
        // Combining mark + base character form one cluster
        r##""ábc".grapheme_clusters"##,
        // Each ASCII char is its own cluster
        r##""hello".each_grapheme_cluster.to_a"##,
        // Each-with-block returns self
        r##"a = []; "abc".each_grapheme_cluster {|g| a << g }; a"##,
    ]);
}

#[test]
fn string_to_i_prefix() {
    run_tests(&[
        // 0d / 0D (decimal prefix) is recognised by `to_i(0)` and
        // by default base too.
        r##""+0d56".to_i"##,
        r##""0d11".to_i(0)"##,
        r##""0D19A".to_i(0)"##,
        // 0o / 0b / 0x with auto-detect
        r##""0o17".to_i(0)"##,
        r##""0b11".to_i(0)"##,
        r##""0xFA".to_i(0)"##,
        r##""0o178".to_i(0)"##,
        // Bare leading 0 with auto-detect ⇒ octal
        r##""01778".to_i(0)"##,
        // No leading prefix ⇒ decimal
        r##""1234567890ABC".to_i(0)"##,
        // Explicit base only strips the matching prefix
        r##""0b11".to_i(2)"##,
        r##""0b11".to_i(8)"##,
        r##""0b11".to_i(16)"##,
        // Sign handling: invalid combinations return 0
        r##""++2".to_i"##,
        r##""+-2".to_i"##,
        r##""--2".to_i"##,
        r##""0b-1".to_i(2)"##,
        // Octal literal in source
        r##"0777"##,
        r##"0_777"##,
    ]);
}

#[test]
fn string_uplus_mutability_at_one_site() {
    run_test_once(
        r#"
        def positive(x) = +x
        mutable = String.new("abc")
        frozen = ("x" * 128).freeze
        sources = [mutable, frozen, "literal", :symbol.to_s]
        result = []
        600.times do |i|
          s = sources[i & 3]
          t = positive(s)
          result << [t.equal?(s), t.frozen?, t == s]
          t << "!" unless t.equal?(s)
        end
        before = positive(mutable).equal?(mutable)
        mutable.freeze
        [result.uniq, sources.map(&:bytesize), before, positive(mutable).equal?(mutable)]
        "#,
    );
}

#[test]
fn string_uplus_temporary_lock() {
    // The lock shares MUTATION_CHECK with chilled strings but must
    // preserve identity, even when it appears after JIT compilation.
    run_test_once(
        r#"
        def positive(x) = +x
        s = String.new("mutable")
        400.times { positive(s) }
        locked = IO::Buffer.for(s) { |buf| positive(s).equal?(s) }
        s.freeze
        [locked, positive(s).equal?(s), positive(s).frozen?]
        "#,
    );
}

#[test]
fn string_uplus_pic_and_alias() {
    run_test_once(
        r#"
        class String
          alias unary_copy +@
        end
        class Sub < String; end
        def positive(x) = +x
        def via_alias(x) = x.unary_copy
        sources = [String.new("a"), 3, "b".freeze, Sub.new("sub").freeze]
        result = []
        400.times do |i|
          s = sources[i & 3]
          t = positive(s)
          result << [t.class.name, t.equal?(s), t.frozen?]
          result << via_alias(s).equal?(s) if String === s
        end
        class String
          def +@ = :changed
        end
        [result.uniq, positive(sources[0]), positive(3), via_alias(sources[0]).equal?(sources[0])]
        "#,
    );
}

#[test]
fn string_uminus_uplus_dedup() {
    run_tests(&[
        // Frozen string passed through `-@` returns the same instance
        r##"a = "foo".freeze; b = a.-@; a.equal?(b)"##,
        // Unfrozen string yields a frozen copy
        r##"a = +"foo"; b = a.-@; b.frozen?"##,
        // `+@` on a frozen string returns an unfrozen copy
        r##"a = "x".freeze; b = a.+@; b.frozen?"##,
        // dedup is an alias of -@
        r##""abc".dedup.frozen?"##,
    ]);
}

#[test]
fn string_slice_range_endless_beginless() {
    run_tests(&[
        r##""hello there"[(2..)]"##,
        r##""hello there"[(2...)]"##,
        r##""hello there"[(-4..)]"##,
        r##""hello there"[(..5)]"##,
        r##""hello there"[(...5)]"##,
        r##""hello there"[(...-4)]"##,
        r##""hello there"[(...nil)]"##,
    ]);
    run_test_error(r##""hello"[1..2, 1]"##);
    run_test_error(r##""hello"["", 0]"##);
}

#[test]
fn string_byteslice_range_endless_beginless() {
    run_tests(&[
        r##""hello there".byteslice(2..)"##,
        r##""hello there".byteslice(..5)"##,
        r##""hello there".byteslice(...nil)"##,
    ]);
    run_test_error(r##""hello".byteslice(1..2, 1)"##);
}

#[test]
fn string_lines_each_line() {
    run_tests(&[
        // Default newline separator
        r##""one\ntwo\r\nthree".lines"##,
        // Custom separator
        r##""one\ntwo\r\nthree".lines("\n")"##,
        r##""hello\nworld".lines("l")"##,
        // chomp keyword
        r##""hello \nworld\n".lines(chomp: true)"##,
        r##""hello \r\nworld\r\n".lines(chomp: true)"##,
        r##""hello world".lines(" ", chomp: true)"##,
        // nil sep ⇒ whole string
        r##""one\ntwo".lines(nil)"##,
        // Paragraph mode
        r##""hello\nworld\n\n\nand\nuniverse\n\n\n\n\n".lines("")"##,
        // Block form returns self for each_line
        r##"a = []; "a\nb".each_line {|s| a << s }; a"##,
        // Enumerator (no-block) path must preserve the `chomp:` keyword
        // (issue #742): it was previously dropped, leaving trailing
        // separators on each yielded line.
        r##""foo\nbar\nbaz\n".each_line(chomp: true).to_a"##,
        r##""foo\nbar\nbaz\n".each_line.to_a"##,
        r##""a-b-c-".each_line("-", chomp: true).to_a"##,
        r##""a-b-c-".each_line("-").to_a"##,
        r##"e = "foo\nbar\n".each_line(chomp: true); [e.next, e.next]"##,
        r##""hello \r\nworld\r\n".each_line(chomp: true).to_a"##,
    ]);
    run_test_error(r##""hello".lines(:sym)"##);
    run_test_error(r##""hello".lines(false)"##);
}

#[test]
fn string_each_line_to_a_gc() {
    // Regression for a GC use-after-free: `each_line`/`lines` build all
    // line views eagerly into a `Vec<Value>`, then drive the block from
    // it. The not-yet-yielded views must stay rooted — otherwise an
    // allocation inside the block (here, `l[dedent..-1]` and the `map`
    // result) can trigger a GC that sweeps a pending line, leaving a
    // dangling pointer once it is finally collected into the result
    // array. Reliably aborts under `--features gc-stress` without the
    // fix (a remembered old array ends up holding a dead element).
    run_test(
        r##"
            def fmt(ruby)
              lines = ruby.each_line.to_a
              dedent = 2
              lines.map { |l| l[dedent..-1] }.join
            end
            r = ""
            200.times { |i| r = fmt("      a#{i}\n      b\n") }
            r
            "##,
    );
}

#[test]
fn string_shared_root_old_to_young_gc() {
    // Regression for a generational-GC use-after-free in the CoW
    // shared-string root edge. When an already-old String is first
    // turned into a sharer (`scan`/`lines`/`[]` taking a long view via
    // `ensure_shared_root`), it gains an edge to a freshly allocated
    // (young) hidden root. That store must be write-barriered, and
    // `young_child_exists` must report the root — otherwise a minor GC
    // reclaims the root while the old sharer still views its buffer, and
    // a later mark walks the freed root ("Dead object"). Aging the
    // parents first, then sharing, then churning young allocations is
    // what exposes it under `--features gc-stress`/`gc-verify`.
    run_test(
        r##"
            parents = []
            300.times { |i| parents << ("hello world " * 12 + i.to_s) }
            8.times { GC.start }
            parents.each { |s| s.scan(/\w+/) }
            junk = []
            400.times { |i| junk << ("z" * 70 + i.to_s) }
            GC.start
            parents.map { |s| s.length }.sum
            "##,
    );
}

#[test]
fn string_chomp_record_separator() {
    // No-argument chomp/chomp! use `$/` (default "\n") as the separator.
    run_test(r#""abc\n".chomp"#);
    run_test(r#"$/ = "cdef"; r = "abcdef".chomp; $/ = "\n"; r"#);
    run_test(r#"$/ = "cde"; s = +"abcde"; r = s.chomp!; $/ = "\n"; [r, s]"#);
    run_test(r#"$/ = "xyz"; r = "abcde".chomp!; $/ = "\n"; r"#);
}

#[test]
fn string_match_operator() {
    // `=~` returns the character (not byte) index of the match start.
    run_test(r#"("こにちわ" =~ /に/)"#);
    run_test(r#"("hello" =~ /l/)"#);
    run_test(r#"("hello" =~ /z/)"#);
    // A String rhs raises TypeError.
    run_test(r#"("a" =~ "b" rescue $!.class)"#);
}

#[test]
fn string_plus_returns_string() {
    run_test(r#"class StrPlusSub < String; end; (StrPlusSub.new("a") + "b").instance_of?(String)"#);
    run_test(r#"("foo" + "bar")"#);
}

#[test]
fn string_index_regexp_clears_backref() {
    // index with a Regexp updates `$~`: a match sets it, a miss clears it.
    run_test(r#""a".index(/a/); $~.nil?"#);
    run_test(r#"s = "blablabla"; s.index(/bla/, s.length + 1); $~.nil?"#);
    run_test(r#""hello".index(/z/); $~.nil?"#);
}

#[test]
fn string_lines_each_line_record_separator() {
    // No-argument lines/each_line default to `$/`.
    run_test(r#"$/ = "l"; r = "hello".lines; $/ = "\n"; r"#);
    run_test(r#"$/ = "l"; a = []; "hello".each_line { |x| a << x }; $/ = "\n"; a"#);
    run_test(r#"$/ = nil; r = "one\ntwo".lines; $/ = "\n"; r"#);
}

#[test]
fn string_tr_family() {
    run_tests(&[
        // Basic replacement, range notation, padding with last char of `to`
        r##""hello".tr('aeiou', '*')"##,
        r##""hello".tr('a-y', 'b-z')"##,
        r##""hello".tr('a-z', 'A-H.')"##,
        // ^ negation
        r##""hello".tr('^aeiou', '*')"##,
        r##""hello ^-^".tr('^---l-o', 'x')"##,
        // tr_s squeezes consecutive translated chars
        r##""hello".tr_s('l', 'r')"##,
        // tr! returns nil when nothing changed
        r##"s = +"hello"; s.tr!('z', 'q')"##,
        r##"s = +"hello"; s.tr!('l', 'L'); s"##,
        r##"s = +"aabbcc"; s.tr_s!('a-c', 'x'); s"##,
    ]);
    run_test_error(r##""hello".tr('z-a', 'q')"##);
}

#[test]
fn string_count_with_sets() {
    run_tests(&[
        r##""hello\nworld\x00\x00".count("lo")"##,
        r##""hello\nworld\x00\x00".count("l", "lo")"##,
        r##""^hello\nworld\x00\x00".count("^leh")"##,
        r##""hel-[()]-lo012^".count("e-h")"##,
        r##""hel-[()]-lo012^".count("^e-h")"##,
        r##""abcdefgh".count("a-ce-fh")"##,
    ]);
    run_test_error(r##""hello".count"##);
    run_test_error(r##""hello".count("h-e")"##);
}

#[test]
fn string_squeeze_with_sets() {
    run_tests(&[
        r##""yellow moon".squeeze"##,
        r##""  now   is  the".squeeze(" ")"##,
        r##""putters shoot balls".squeeze("m-z")"##,
        r##""aabbcc".squeeze("^b")"##,
        // squeeze! returns nil when no change
        r##"s = +"abc"; s.squeeze!"##,
        r##"s = +"aabbcc"; s.squeeze!; s"##,
    ]);
}

#[test]
fn string_undump_roundtrip() {
    run_tests(&[
        r##""foo".dump.undump"##,
        r##""\nbar\t".dump.undump"##,
        r##""日本語".dump.undump"##,
        // undump understands all dump escapes
        r##"'"\\a\\b\\t\\n\\v\\f\\r\\e"'.undump"##,
        r##"'"\\""'.undump"##,
        r##"'"\\\\"'.undump"##,
        r##"'"\\#@a"'.undump"##,
    ]);
    // Unbalanced quotes are rejected
    run_test_error(r##""foo".undump"##);
    run_test_error(r##""\\".undump"##);
}

#[test]
fn string_unpack_directive_message() {
    // Unknown directive in unpack reports "unknown unpack directive ..."
    // (not the pack form). Verified by raising and capturing the message.
    run_tests(&[
        r##"begin; "abcdefgh".unpack("a K"); rescue ArgumentError => e; e.message; end"##,
        r##"begin; "abcdefgh".unpack("a 0"); rescue ArgumentError => e; e.message; end"##,
        // pack still says "unknown pack directive"
        r##"begin; [1].pack("K"); rescue ArgumentError => e; e.message; end"##,
    ]);
}

#[test]
fn string_unpack_pads_with_nil() {
    // Past the end of the source, unpack pads with nil for each
    // element still requested (CRuby behavior).
    run_tests(&[
        r##""".unpack("C3")"##,
        r##""".unpack("S3")"##,
        r##""".unpack("L3")"##,
        r##""".unpack("Q3")"##,
        r##""".unpack("D3")"##,
        r##""".unpack("F3")"##,
        r##""\x01".unpack("C3")"##,
        r##""\x01\x02\x03".unpack("L2")"##,
    ]);
}

#[test]
fn string_unpack_q_msb() {
    // Q / J unpack must preserve the full u64 range — values with
    // the high bit set must come back positive, not as a negative
    // i64 reinterpretation.
    run_tests(&[
        r##""\xFE\xDC\xBA\x98\x76\x54\x32\x10".unpack("Q<")"##,
        r##""\xFE\xDC\xBA\x98\x76\x54\x32\x10".unpack("Q>")"##,
        r##""\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF".unpack("Q")"##,
        r##""\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF".unpack("J")"##,
        // q (signed) still wraps to the negative value
        r##""\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF".unpack("q")"##,
    ]);
}

#[test]
fn string_modulo_c_format() {
    // %c accepts integers, strings (first char), and any object
    // whose to_int / to_str returns the right type.
    run_tests(&[
        r##""%c" % 97"##,
        r##""%c" % "a""##,
        r##""%c" % "abc""##,
        r##""%c" % """##,
        r##"begin; "%c" % nil; rescue TypeError => e; e.message; end"##,
        r##"begin; "%c" % [[]]; rescue TypeError => e; e.message; end"##,
    ]);
}

#[test]
fn string_modulo_c_coerces_to_int() {
    // %c with an arbitrary object: to_int is tried first. If it
    // returns an Integer, that codepoint is used.
    run_test_with_prelude(
        r##""%c" % MyInt.new"##,
        r##"
                class MyInt
                  def to_int; 90; end
                end
            "##,
    );
    // to_int may also return a value pointing at a non-ASCII
    // codepoint — the result is the corresponding character.
    run_test_with_prelude(
        r##""%c" % HiroChar.new"##,
        r##"
                class HiroChar
                  def to_int; 0x3042; end
                end
            "##,
    );
}

#[test]
fn string_modulo_c_coerces_to_str() {
    // %c with an arbitrary object that responds only to to_str:
    // the returned String's first char becomes the output.
    run_test_with_prelude(
        r##""%c" % MyStr.new"##,
        r##"
                class MyStr
                  def to_str; "abc"; end
                end
            "##,
    );
    run_test_with_prelude(
        r##""%c" % EmptyStr.new"##,
        r##"
                class EmptyStr
                  def to_str; ""; end
                end
            "##,
    );
    // A class without to_int / to_str / Integer-like behavior
    // raises TypeError mentioning Integer (the first conversion
    // tried).
    run_test_with_prelude(
        r##"begin; "%c" % Plain.new; rescue TypeError => e; e.message =~ /Integer/ ? "ok" : e.message; end"##,
        r##"
                class Plain; end
            "##,
    );
}

#[test]
fn string_modulo_int_precision() {
    // d / i / u / b / B / o / x / X all honor precision; precision 0
    // applied to value 0 yields the empty string.
    run_tests(&[
        r##""%.0d" % 0"##,
        r##""%.0i" % 0"##,
        r##""%.0u" % 0"##,
        r##""%.5d" % 12"##,
        r##""%.5d" % -12"##,
        r##""%.5d" % 0"##,
        r##""%.6b" % 10"##,
        r##""%.6B" % 10"##,
        r##""%.5o" % 87"##,
        r##""%.5x" % 196"##,
        r##""%.5X" % 196"##,
    ]);
}

#[test]
fn string_modulo_inf_nan() {
    // %f / %e / %E / %g / %G surface "Inf" / "NaN" instead of Rust's
    // lowercase "inf".
    run_tests(&[
        r##""%f" % Float::INFINITY"##,
        r##""%f" % (-Float::INFINITY)"##,
        r##""%f" % Float::NAN"##,
        r##""%e" % Float::INFINITY"##,
        r##""%E" % Float::INFINITY"##,
        r##""%g" % Float::INFINITY"##,
        r##""%G" % (-Float::INFINITY)"##,
    ]);
}

#[test]
fn string_scrub_default() {
    // scrub with no argument replaces invalid UTF-8 with U+FFFD.
    run_tests(&[
        r##""foo".scrub"##,
        r##"x81 = [0x81].pack("C").force_encoding("utf-8"); ("abc" + x81).scrub"##,
        // An incomplete multi-byte sequence at the end is one
        // "subpart" — one replacement, not one per byte.
        r##"[0xE3, 0x80].pack("CC").force_encoding("utf-8").scrub"##,
        // Already-valid string is returned as a copy with the same
        // bytes and encoding.
        r##""abcあ".scrub"##,
    ]);
}

#[test]
fn string_scrub_custom_replacement() {
    run_tests(&[
        r##""foo".scrub("*")"##,
        r##"x81 = [0x81].pack("C").force_encoding("utf-8"); ("abc" + x81).scrub("*")"##,
        r##"[0xE3, 0x80].pack("CC").force_encoding("utf-8").scrub("*")"##,
    ]);
}

#[test]
fn string_scrub_bang() {
    // scrub! mutates self.
    run_tests(&[
        r##"s = +"foo"; s.scrub!; s"##,
        r##"x81 = [0x81].pack("C").force_encoding("utf-8"); s = +("abc" + x81); s.scrub!("*"); s"##,
    ]);
}

#[test]
fn string_initialize_replaces() {
    // initialize is a private method and replaces self when
    // called via send.
    run_tests(&[
        r##"s = +"hello"; s.send(:initialize, "world"); s"##,
        r##"s = +"hello"; s.send(:initialize); s"##,
        r##"String.private_instance_methods.include?(:initialize)"##,
    ]);
}

#[test]
fn string_index_named_capture() {
    // String#[regex, name] returns the named-capture match.
    run_tests(&[
        r##""hello"[/(?<x>l+)/, "x"]"##,
        r##""hello"[/(?<x>l+)/, :x]"##,
        r##""hello"[/(?<x>z+)/, "x"]"##,
        // Numeric group still works.
        r##""hello"[/(l+)/, 1]"##,
        r##""hello"[/(l+)/, 0]"##,
        // Unknown name raises IndexError.
        r##"begin; "hello"[/(?<x>l+)/, "y"]; rescue IndexError => e; e.message; end"##,
    ]);
}

#[test]
fn string_undump_x_byte() {
    // \xNN in a dumped string must yield the raw byte, not a
    // UTF-8 widening of the codepoint.
    run_tests(&[
        r##""\"\\x80\"".undump.bytes"##,
        r##""\"\\xFF\"".undump.bytes"##,
        r##""\"\\x00\"".undump.bytes"##,
    ]);
}

#[test]
fn string_undump_error_messages() {
    // Each malformed undump input maps to a specific message
    // CRuby's specs match against.
    run_tests(&[
        r##"begin; '"foo'.undump; rescue RuntimeError => e; e.message; end"##,
        r##"begin; '"\x"'.undump; rescue RuntimeError => e; e.message; end"##,
        r##"begin; '"\u"'.undump; rescue RuntimeError => e; e.message; end"##,
        r##"begin; "\"foo\0\"".undump; rescue RuntimeError => e; e.message; end"##,
        r##"begin; "\"あ\"".undump; rescue RuntimeError => e; e.message; end"##,
    ]);
}

#[test]
fn string_split_empty_separator_limit() {
    // With an empty separator, lim > char_length appends a
    // trailing empty field.
    run_tests(&[
        r##""hi!".split("")"##,
        r##""hi!".split("", -1)"##,
        r##""hi!".split("", 0)"##,
        r##""hi!".split("", 1)"##,
        r##""hi!".split("", 2)"##,
        r##""hi!".split("", 3)"##,
        r##""hi!".split("", 4)"##,
        r##""hi!".split("", 5)"##,
    ]);
}

#[test]
fn string_modulo_named_reference() {
    // %<name>type — named arg with a type spec. The token may
    // appear at any position within the spec.
    run_tests(&[
        r##""%<foo>d" % {foo: 123}"##,
        r##""%+20.10<foo>f" % {foo: 10.952}"##,
        r##""%+15<foo>.5f" % {foo: 10.952}"##,
        r##""%+<foo>15.5f" % {foo: 10.952}"##,
        r##""%<foo>+15.5f" % {foo: 10.952}"##,
    ]);
    // %{name} — named arg, to_s only. Width / precision still work.
    run_tests(&[
        r##""%{foo}" % {foo: 123}"##,
        r##""%{foo}d" % {foo: 123}"##,
        r##""%-20.5{foo}" % {foo: "123456789"}"##,
    ]);
    // Missing key raises KeyError.
    run_tests(&[
        r##"begin; "%{foo}" % {bar: 1}; rescue KeyError => e; e.message; end"##,
        r##"begin; "%<foo>d" % {bar: 1}; rescue KeyError => e; e.message; end"##,
    ]);
}

#[test]
fn string_scrub_block_form() {
    run_tests(&[
        // Block sees the offending bytes and its return value
        // becomes the replacement.
        r##"[0xE3, 0x80].pack("CC").force_encoding("utf-8").scrub { |b| "<#{b.unpack("H*")[0]}>" }"##,
        // Multi-byte invalid sequence at the end → one block call.
        r##"x81 = [0x81].pack("C").force_encoding("utf-8"); ("abc" + x81).scrub { |b| "*" }"##,
        // Block-form scrub! mutates self.
        r##"xE3x80 = [0xE3, 0x80].pack("CC").force_encoding("utf-8"); s = +xE3x80; s.scrub! { |b| "<#{b.unpack("H*")[0]}>" }; s"##,
        // Valid string returns a copy unchanged (block not invoked).
        r##""abcあ".scrub { |b| "X" }"##,
        // Non-UTF-8 encodings: the block must be invoked for each
        // invalid byte (Shift_JIS / EUC-JP), not silently passed
        // through.
        r##""a\x80b".dup.force_encoding("Shift_JIS").scrub { |bad| "<#{bad.unpack("H*")[0]}>" }"##,
        r##""\xA1\xA1\xFF".dup.force_encoding("EUC-JP").scrub { |bad| "?" }.bytes"##,
        r##"s = "abc\x80def".dup.force_encoding("Shift_JIS"); s.scrub! { |b| "" }; s"##,
    ]);
}

#[test]
fn string_encoding_compat_errors() {
    // Methods that compare strings should raise
    // Encoding::CompatibilityError when the encodings can't merge.
    run_tests(&[
        // include?
        r##"begin; a = "abc"; b = "abc".dup.force_encoding("UTF-16LE"); a.include?(b); rescue Encoding::CompatibilityError => e; "raised"; end"##,
        // index
        r##"begin; a = "abc"; b = "abc".dup.force_encoding("UTF-16LE"); a.index(b); rescue Encoding::CompatibilityError => e; "raised"; end"##,
        // rindex
        r##"begin; a = "abc"; b = "abc".dup.force_encoding("UTF-16LE"); a.rindex(b); rescue Encoding::CompatibilityError => e; "raised"; end"##,
        // center pad string
        r##"begin; a = "abc"; pad = "x".dup.force_encoding("UTF-16LE"); a.center(10, pad); rescue Encoding::CompatibilityError => e; "raised"; end"##,
    ]);
}

#[test]
fn encoding_canonical_name() {
    // Shift_JIS keeps its underscore; most others use hyphens.
    run_tests(&[
        r#"Encoding::SHIFT_JIS.name"#,
        r#"Encoding::SHIFT_JIS.to_s"#,
        r#"Encoding::EUC_JP.name"#,
        r#"Encoding::US_ASCII.name"#,
        r#"Encoding::UTF_8.name"#,
        r#"Encoding::ISO_8859_1.name"#,
        r#"Encoding::ISO_2022_JP.name"#,
        r#"Encoding::Windows_1252.name"#,
        r#"Encoding::Big5.name"#,
    ]);
}

#[test]
fn encoding_canonical_alias_identity() {
    // Constants whose canonical name differs from the Ruby
    // identifier (e.g. `Shift_JIS` vs `SHIFT_JIS`) must resolve
    // to the same Value, so `==` / `equal?` against an encoding
    // pulled out of a String agrees with the user-facing constant.
    run_tests(&[
        r#"Encoding::SHIFT_JIS.equal?(Encoding::Shift_JIS)"#,
        // `0x8140.chr(Encoding::SHIFT_JIS).encoding` and
        // `Encoding::SHIFT_JIS` are the same object.
        r#"0x8140.chr(Encoding::SHIFT_JIS).encoding.equal?(Encoding::SHIFT_JIS)"#,
        r#"0x8140.chr(Encoding::Shift_JIS).encoding == Encoding::SHIFT_JIS"#,
    ]);
}

#[test]
fn string_sub_gsub_pattern_coercion() {
    // The pattern argument to `sub` / `gsub` (and the block / hash
    // variants) accepts a Regexp, a String (treated as a literal
    // pattern), or any object whose `to_str` returns a String.
    // All four forms exercise the shared `with_coerced_regexp`
    // helper.
    run_test_with_prelude(
        r##"[
                # Replacement-string form.
                "hello".sub("l", "L"),
                "hello".sub(P.new, "L"),
                "hello".sub(/l/, "L"),
                "hello".gsub("l", "L"),
                "hello".gsub(P.new, "L"),
                "hello".gsub(/l/, "L"),
                # Block form.
                "hello".sub("l") { |m| m.upcase },
                "hello".sub(P.new) { |m| m.upcase },
                "hello".sub(/l/) { |m| m.upcase },
                "hello".gsub("l") { |m| m.upcase },
                "hello".gsub(P.new) { |m| m.upcase },
                "hello".gsub(/l/) { |m| m.upcase },
                # Hash form.
                "hello".sub("l", "l" => "L"),
                "hello".sub(P.new, "l" => "L"),
                "hello".sub(/l/, "l" => "L"),
                "hello".gsub("l", "l" => "L"),
                "hello".gsub(P.new, "l" => "L"),
                "hello".gsub(/l/, "l" => "L"),
            ]"##,
        r##"
                class P
                  def to_str; "l"; end
                end
            "##,
    );
}

#[test]
fn string_modulo_format_errors() {
    // Each error path inside `format_by_args` (`coerce.rs`)
    // raises an exception. Use `rescue => e; e.message` to compare
    // monoruby's wording against CRuby's.
    run_tests(&[
        // Incomplete spec — `%` at end of format.
        r##"begin; "%" % []; rescue => e; e.message; end"##,
        // Trailing escape — `%{name without closing brace.
        r##"begin; "%{foo" % {foo: 1}; rescue => e; e.message; end"##,
        // Trailing escape — `%<name>` without closing `>`.
        r##"begin; "%<foo" % {foo: 1}; rescue => e; e.message; end"##,
        // Too few arguments for a positional spec.
        r##"begin; "%d" % []; rescue => e; e.message; end"##,
        // Unknown directive char.
        r##"begin; "%Q" % 1; rescue => e; e.message; end"##,
    ]);
}

#[test]
fn string_modulo_c_coerce_failures() {
    // A String is asked for first (`to_str`), then a C `int` (#3095).
    run_test(
        r##"
        def m
          yield
        rescue => e
          [e.class.to_s, e.message]
        end
        objs = [
          Class.new { def to_str = "ab"; def to_int = 66 },
          Class.new { def to_str = nil; def to_int = 67 },
          Class.new { def to_str = "" },
          Class.new { def respond_to_missing?(n, p) = n == :to_str
                      def method_missing(n, *a) = n == :to_str ? "zq" : super },
          Class.new { def to_int = 2**70 },
        ].map(&:new)
        class BadStr; def to_str = 1; end
        class BadInt; def to_int = "not an integer"; end
        class NoConv; def to_i = 65; end
        objs += [BadStr.new, BadInt.new, NoConv.new, nil, true, :a, [], 65.9, -1.5, -1, 0x110000,
                 2**31, -2**31 - 1, 2**32, 2**64, 1e20, Float::NAN, 65r, Complex(65, 0), "\u3042b"]
        objs.map { |o| m { format("%c|%3c|%-3c", o, o, o) } }
        "##,
    );
}

#[test]
fn string_sub_gsub_pattern_invalid_type() {
    // Anything that isn't a Regexp / String / responds_to(:to_str)
    // raises TypeError. CRuby's wording is
    // "no implicit conversion of X into String" — match the kind
    // (regexp-vs-string) at least.
    run_tests(&[
        r##"begin; "abc".sub(123, "x"); rescue TypeError => e; "raised"; end"##,
        r##"begin; "abc".gsub(123, "x"); rescue TypeError => e; "raised"; end"##,
        r##"begin; "abc".sub(:l, "x"); rescue TypeError => e; "raised"; end"##,
        r##"begin; "abc".gsub(nil, "x"); rescue TypeError => e; "raised"; end"##,
    ]);
}

#[test]
fn string_pattern_broken_in_its_own_encoding() {
    // CRuby's `get_pat_quoted` validates a String pattern in the
    // encoding it is tagged with *before* comparing it with the
    // subject's, so a Shift_JIS string that is not valid Shift_JIS
    // is a broken pattern, not an encoding mismatch — even when
    // the subject is UTF-8 and would otherwise be incompatible.
    run_tests(&[
        r##"(("あ".sub("\x81".dup.force_encoding("Shift_JIS"), "z")); nil) rescue [$!.class, $!.message]"##,
        r##"(("あ".gsub("\x81".dup.force_encoding("Shift_JIS"), "z")); nil) rescue [$!.class, $!.message]"##,
        r##"(("あ".dup.sub!("\x81".dup.force_encoding("Shift_JIS"), "z")); nil) rescue [$!.class, $!.message]"##,
        r##"(("あ".dup.gsub!("\x81".dup.force_encoding("Shift_JIS"), "z")); nil) rescue [$!.class, $!.message]"##,
        r##"(("abc".sub("\x81".dup.force_encoding("Shift_JIS"), "z")); nil) rescue [$!.class, $!.message]"##,
        r##"(("あ".scan("\x81".dup.force_encoding("Shift_JIS"))); nil) rescue [$!.class, $!.message]"##,
        // `#match` / `#match?` go through `get_pat`, which compiles
        // the String into a Regexp and refuses the broken source
        // there.
        r##"(("あ".match("\x81".dup.force_encoding("Shift_JIS"))); nil) rescue [$!.class, $!.message]"##,
        r##"(("あ".match?("\x81".dup.force_encoding("Shift_JIS"))); nil) rescue [$!.class, $!.message]"##,
        r##"(("abc".match("\x81".dup.force_encoding("Shift_JIS"))); nil) rescue [$!.class, $!.message]"##,
        // The byte-search methods take `get_pat_quoted` *without*
        // the check flag, so a broken pattern is searched for as a
        // plain string: the encodings are compared as usual, and a
        // 7-bit subject simply reports no match.
        r##"(("あ".index("\x81".dup.force_encoding("Shift_JIS"))); nil) rescue [$!.class, $!.message]"##,
        r##""abc".index("\x81".dup.force_encoding("Shift_JIS")).inspect"##,
        r##""abc".rindex("\x81".dup.force_encoding("Shift_JIS")).inspect"##,
        r##""abc".start_with?("\x81".dup.force_encoding("Shift_JIS")).inspect"##,
    ]);
}

#[test]
fn sprintf_string_coerce_kernel_integer() {
    // sprintf integer specifiers (%b/%d/%i/%o/%u/%x/%X) on a
    // String operand parse the string the same way `Kernel#Integer`
    // does — including the `0x` / `0b` / `0o` prefixes, leading
    // zero octal, and underscore separators.
    run_tests(&[
        r##""%d" % "0x42""##,
        r##""%d" % "0b1101""##,
        r##""%o" % "0o777""##,
        r##""%x" % "0xff""##,
        r##""%b" % "0b101""##,
        r##""%d" % "1_000_000""##,
        r##""%d" % "  42  ""##,
    ]);
}

#[test]
fn sprintf_string_coerce_kernel_float() {
    // sprintf float specifiers (%e/%E/%f/%g/%G) on a String
    // operand mirror `Kernel#Float`: hex floats and underscore
    // separators are accepted.
    run_tests(&[
        r##""%f" % "0xA""##,
        r##""%f" % "0xA.B""##,
        r##""%e" % "0xA.Bp3""##,
        r##""%f" % "10_1_0.5_5_5""##,
        r##""%e" % "1.5e1_0""##,
    ]);
}

#[test]
fn sprintf_s_requires_to_s() {
    // `%s` always dispatches to `Object#to_s`. A receiver without
    // `to_s` (BasicObject) raises NoMethodError instead of
    // falling through to a C-level fallback.
    run_test_with_prelude(
        r##"begin; "%s" % obj; rescue NoMethodError => e; "raised"; end"##,
        r##"
                obj = BasicObject.new
                def obj.to_str; "abc"; end
            "##,
    );
}

#[test]
fn sprintf_p_calls_ruby_inspect() {
    // `%p` must dispatch to the user-defined `Object#inspect`
    // method, not to monoruby's internal C-level inspect.
    run_test_with_prelude(
        r##""%p" % M.new"##,
        r##"
                class M
                  def inspect; "<custom>"; end
                end
            "##,
    );
}

#[test]
fn sprintf_negative_radix_and_flags() {
    run_tests(&[
        // Negative two's-complement (`..`) with precision / width /
        // `0` flag (pads with the radix-1 fill digit).
        r##""%b" % -10"##,
        r##""%.8b" % -10"##,
        r##""%.10b" % -10"##,
        r##""%010b" % -10"##,
        r##""%-10b" % -10"##,
        r##""%#010b" % -10"##,
        r##""%.5o" % -10"##,
        r##""%08o" % -10"##,
        r##""%#o" % -10"##,
        r##""%.5x" % -10"##,
        r##""%08x" % -10"##,
        r##""%#010x" % -255"##,
        r##""%X" % -255"##,
        r##""% b" % -10"##,
        r##""%+x" % -10"##,
        // Negative BigInt two's-complement.
        r##""%b" % -(2**64 + 5)"##,
        r##""%o" % -(2**64 + 5)"##,
        r##""%x" % -(2**100)"##,
        r##""%X" % -(2**100)"##,
        r##""%.70b" % -(2**64 + 5)"##,
        r##""% x" % -(2**64 + 5)"##,
        // `%a` zero padding goes after the `0x` prefix.
        r##""%020a" % 195.625"##,
        r##""%020.3a" % 195.625"##,
        r##""%-20a" % 195.625"##,
        r##""%a" % -2.5"##,
        // `%s` / `%p` precision counts characters, not bytes.
        r##""%.2s" % "été""##,
        r##""%.5s" % "héllo wörld""##,
        r##""%.3p" % "abcdef""##,
        r##""[%.1p]" % [[1]]"##,
        // Non-finite floats are space-padded even with `0`.
        r##""%010E" % (-1e1020)"##,
        r##""%010E" % 1e1020"##,
        r##""%010f" % (1.0/0)"##,
        r##""%+010g" % (-1.0/0)"##,
        r##""%010E" % (0.0/0)"##,
        // `$DEBUG` true => ArgumentError for unused arguments.
        r##"
            begin
              $DEBUG = true
              "%s" % [1, 2, 3]
            rescue ArgumentError
              :arg_error
            ensure
              $DEBUG = false
            end
            "##,
        r##"
            begin
              $DEBUG = true
              "" % [1, 2, 3]
            rescue ArgumentError
              :arg_error
            ensure
              $DEBUG = false
            end
            "##,
    ]);
}

#[test]
fn cjk_double_byte_sets_have_a_character_walk() {
    // Nothing could tell a character from a stray byte in
    // GB18030 / Big5 / EUC-KR and their neighbours, so
    // `valid_encoding?` was `true` for any bytes at all — and
    // `#scrub`, `#length`, `#[]` and `#inspect` all read from the
    // same notion of a character (#1473).
    run_test_once(
        r#"
              encs = %w[EUC-KR CP949 Big5 GBK GB18030 GB2312 EUC-TW]
              encs.map do |e|
                singles = (0x00..0xff).count { |b| [b].pack("C").dup.force_encoding(e).valid_encoding? }
                pairs = 0
                (0x00..0xff).each do |a|
                  (0x00..0xff).each { |b| pairs += 1 if [a, b].pack("C*").dup.force_encoding(e).valid_encoding? }
                end
                [e, singles, pairs]
              end
            "#,
    );
    // The shapes each one accepts, and what every reader makes of
    // them: a complete cell, a lead with the wrong trail, a lone
    // lead, and GB18030's four-byte form.
    run_test_once(
        r#"
              rows = [
                ["EUC-KR",  [0xb0, 0xa1, 0x41, 0xb0, 0xa2]], ["EUC-KR",  [0xb0, 0x41]],
                ["CP949",   [0x81, 0x41, 0x42, 0x81, 0x61]], ["CP949",   [0x80, 0x41]],
                ["Big5",    [0xa4, 0x40, 0x41, 0xa4, 0x41]], ["Big5",    [0xa4, 0x20]],
                ["GBK",     [0x81, 0x40, 0x41, 0x81, 0x80]], ["GBK",     [0x41, 0xff, 0x42]],
                ["GB18030", [0x81, 0x30, 0x81, 0x30, 0x41]], ["GB18030", [0x41, 0x80, 0x42]],
                ["GB18030", [0x81, 0x30]],                   ["GB18030", [0x81, 0x30, 0x81, 0x41]],
                ["EUC-TW",  [0x8e, 0xa1, 0xa1, 0xa1, 0x41]], ["EUC-TW",  [0x8e, 0xa1, 0xa1, 0x41]],
                ["GB2312",  [0xb0, 0xa1, 0x41]],             ["GB2312",  [0xb0, 0x41]],
              ]
              rows.map do |e, bs|
                s = bs.pack("C*").dup.force_encoding(e)
                [e, bs, s.length, s.valid_encoding?, s.inspect, s.dump,
                 s.chars.map(&:bytes), s.scrub("?").bytes, s.reverse.bytes,
                 s[0].bytes, s[1..].bytes]
              end
            "#,
    );
}

#[test]
fn cjk_conversion_follows_the_character_walk() {
    // WHATWG's tables are wider than CRuby's: `windows-949` reads
    // EUC-KR's `B0 41`, `gbk` reads GB2312's, `gb18030` reads a
    // lone `0x80`. A conversion reads from the same walk as
    // `#valid_encoding?` now, so those are invalid sequences — and
    // a *well-formed* cell the codec cannot read is an undefined
    // conversion instead, which `invalid: :replace` does not cover
    // (#1473).
    run_test_once(
        r#"
              rows = [
                ["EUC-KR", [0xb0, 0x41]], ["EUC-KR", [0x41, 0x80, 0x42]], ["EUC-KR", [0xb0, 0xa1]],
                ["GB2312", [0xb0, 0x41]], ["GB18030", [0x41, 0x80, 0x42]], ["GB18030", [0x81, 0x40]],
                ["Big5", [0xa4, 0x20]], ["Big5", [0xa4, 0x40]],
                ["CP949", [0x81, 0x20]], ["CP949", [0x80]], ["CP949", [0xac, 0xf8]],
                ["EUC-KR", [0xac, 0xf8]],
                # EUC-JP and Shift_JIS read from the same walk, which
                # is where `encoding_rs` reading `0x80` as `U+0080`
                # stops (#1500).
                ["Shift_JIS", [0x41, 0x80, 0x42]], ["Windows-31J", [0x41, 0x80, 0x42]],
                ["EUC-JP", [0x41, 0x80, 0x42]], ["EUC-JP", [0xa4, 0xa2]],
                ["EUC-JP", [0x2f, 0xa2, 0xd6]], ["Shift_JIS", [0x49, 0xeb, 0xbc, 0x70]],
              ]
              rows.map do |e, bs|
                s = bs.pack("C*").dup.force_encoding(e)
                [e, bs, s.valid_encoding?,
                 (s.encode("UTF-8").bytes rescue $!.class.name.sub("Encoding::", "")),
                 (s.encode("UTF-8", invalid: :replace).bytes rescue $!.class.name.sub("Encoding::", "")),
                 (s.encode("UTF-8", invalid: :replace, undef: :replace, replace: "?").bytes rescue $!.class.name.sub("Encoding::", ""))]
              end
            "#,
    );
    // Every cell of the three that are now exact, counted: the
    // structure decides which byte pairs are cells, and the codec
    // decides which of those have a character.
    run_test_once(
        r#"
              %w[EUC-KR CP949 GB18030].map do |e|
                cells = 0
                unconvertible = 0
                (0x81..0xfe).each do |h|
                  (0x00..0xff).each do |l|
                    s = [h, l].pack("C*").dup.force_encoding(e)
                    next unless s.valid_encoding? && s.length == 1
                    cells += 1
                    begin
                      s.encode("UTF-8")
                    rescue
                      unconvertible += 1
                    end
                  end
                end
                [e, cells, unconvertible]
              end
            "#,
    );
}

#[test]
fn inspect_escape_picks_by_character_not_by_byte() {
    // CRuby's `rb_str_inspect` picks its escape by whether the
    // bytes form a character: an ill-formed byte is written on its
    // own (`\xNN`, one per byte, and a printable byte after the run
    // stays outside it), while a valid multi-byte character with no
    // rendering is written whole in one `\x{...}`. A one-byte
    // character (Shift_JIS halfwidth katakana) has nothing to group,
    // so it is `\xNN` too. `#dump` is byte-oriented either way.
    run_test_once(
        r#"(f=->(enc, *bytes){ s = bytes.pack("C*").force_encoding(enc); [s.inspect, s.dump] }; [
              f.call("EUC-JP", 0x41, 0x80, 0x42),
              f.call("EUC-JP", 0x41, 0x8F, 0xA1, 0x42),
              f.call("EUC-JP", 0x41, 0xA4, 0xA2, 0x42),
              f.call("EUC-JP", 0x8F, 0xA1, 0xA1),
              f.call("EUC-JP", 0x8E, 0xA1),
              f.call("EUC-JP", 0x8E),
              f.call("EUC-JP", 0x41, 0xFF, 0xFF, 0x42),
              f.call("Shift_JIS", 0x41, 0x81, 0x00),
              f.call("Shift_JIS", 0x41, 0x82, 0xA0, 0x42),
              f.call("Shift_JIS", 0x41, 0xA1, 0x42),
              f.call("Shift_JIS", 0x0A, 0xA1, 0xDF, 0xE0, 0x40),
              f.call("Emacs-Mule", 0x41, 0x81, 0xA0, 0x42),
              f.call("Emacs-Mule", 0x41, 0x80, 0x42),
              f.call("Emacs-Mule", 0x41, 0x0A, 0x1B, 0x80, 0x92, 0xA0, 0xB0),
            ])"#,
    );
}

#[test]
fn inspect_named_escapes_and_hash_lookahead() {
    // The ASCII-incompatible byte encodings escape every byte, even
    // printable ASCII — but a control character that has a named
    // escape keeps it (`\e`, not `\x1B`). And the `#` before `$`,
    // `@` or `{` is escaped in *every* ASCII-compatible encoding,
    // not only UTF-8, so the inspected form never reads back as an
    // interpolation.
    run_test_once(
        r##"(g=->(enc){ s = [0x23,0x24,0x61,0x23,0x40,0x23,0x7B].pack("C*").force_encoding(enc); [s.inspect, s.dump] }; [
              (0..0x20).to_a.pack("C*").force_encoding("ISO-2022-JP").inspect,
              [0x41,0x0A,0x09,0x1B,0x22,0x5C,0x7F,0x80].pack("C*").force_encoding("ISO-2022-JP").inspect,
              [0x41,0x0A,0x1B,0x2B,0x80].pack("C*").force_encoding("UTF-7").inspect,
              g.call("UTF-8"), g.call("US-ASCII"), g.call("ASCII-8BIT"),
              g.call("ISO-8859-1"), g.call("EUC-JP"), g.call("Shift_JIS"),
              g.call("Emacs-Mule"), g.call("ISO-2022-JP"),
              "#$x".inspect, [0x5C,0x23,0x24].pack("C*").force_encoding("ASCII-8BIT").inspect,
            ])"##,
    );
}

#[test]
fn inspect_and_case_map_by_encoding() {
    run_tests(&[
        // UTF-16/UTF-32: decode, ASCII escaped normally, non-ASCII
        // as \uXXXX / \u{XXXXX}.
        r#""\a".encode("UTF-16LE").inspect"#,
        r#""hello привет".encode("utf-16le").inspect"#,
        r#""\u{1F600}".encode("UTF-16LE").inspect"#,
        r#""\u{1F600}".encode("UTF-32BE").inspect"#,
        // ASCII-compatible non-Unicode multibyte: \x{..} per char.
        r#""\u{3042}".encode("EUC-JP").inspect"#,
        r#""aあb".encode("Shift_JIS").inspect"#,
        r#""あい".encode("EUC-JP").inspect"#,
        // US-ASCII / ASCII-8BIT / ISO-8859: per-byte, >=0x80 -> \xHH.
        r#""\xC2\xA9".dup.force_encoding("US-ASCII").inspect"#,
        r#""A\x80B".dup.force_encoding("US-ASCII").inspect"#,
        r#""\xA9".dup.force_encoding("ISO-8859-1").inspect"#,
        r#""\t\xA9z".dup.force_encoding("ASCII-8BIT").inspect"#,
        // Containers carry the element rule through.
        r#"["aあb".encode("EUC-JP")].inspect"#,
        r#"({ k: "x".encode("UTF-16BE") }).inspect"#,
        // In-place / pure case mapping on UTF-16 preserves the
        // encoding and matches the UTF-8 result.
        r#"a = "äÖü HeLLo".encode("utf-16le"); a.upcase!; a.encode("UTF-8")"#,
        r#"a = "äÖü HeLLo".encode("utf-16be"); a.downcase!; a.encode("UTF-8")"#,
        r#"a = "äÖü HeLLo".encode("utf-32le"); a.swapcase!; a.encode("UTF-8")"#,
        r#""äÖü heLLo".encode("utf-16le").capitalize.encode("UTF-8")"#,
        r#""abc".encode("utf-16le").upcase.encoding.name"#,
    ]);
}

#[test]
fn string_clear_in_place() {
    run_tests(&[
        r##"s = +"hello"; s.clear; s"##,
        r##"s = +"hello"; s.clear.equal?(s)"##,
        // clear preserves the encoding tag (this depends on
        // `bytesplice` not changing the encoding).
        r##"s = +"abc".dup.force_encoding("Shift_JIS"); s.clear; s.encoding.name"##,
    ]);
}

#[test]
fn string_upto_argument_handling() {
    // upto with a non-String argument that responds to `to_str`.
    run_test_with_prelude(
        r##""abc".upto(other).to_a"##,
        r##"
                other = Object.new
                def other.to_str; "abe"; end
            "##,
    );
    // upto with an Integer / Symbol raises TypeError.
    run_tests(&[
        r##"begin; "abc".upto(123) {}; rescue TypeError => e; "raised"; end"##,
        r##"begin; "a".upto(:c).to_a; rescue TypeError => e; "raised"; end"##,
    ]);
    // upto specials: digit-only / single-character ranges.
    run_tests(&[
        r##""8".upto("11").to_a"##,
        r##""9".upto("A").to_a"##,
        r##""z".upto("~").to_a"##,
    ]);
}

#[test]
fn string_replace_preserves_encoding() {
    run_tests(&[
        // `replace` copies bytes *and* encoding from the source.
        r##"s = +"abc"; t = "xyz".dup.force_encoding("Shift_JIS"); s.replace(t); s.encoding.name"##,
        r##"s = +"abc"; t = "xyz".dup.force_encoding("Shift_JIS"); s.replace(t); s"##,
    ]);
}

#[test]
fn string_new_no_arg_is_binary() {
    run_tests(&[
        // `String.new` (no arg) returns a BINARY-encoded empty
        // string per CRuby.
        r##"String.new.encoding.name"##,
        // With an argument, the source encoding is preserved.
        r##"String.new("abc").encoding.name"##,
        // `String.allocate` is also binary (String.new inherits the
        // allocator's default because no-arg #initialize is a no-op).
        r##"String.allocate.encoding.name"##,
        // `encoding:` forces the encoding of the fresh copy.
        r##"String.new("abc", encoding: "EUC-JP").encoding.name"##,
        r##"String.new(encoding: "UTF-8").encoding.name"##,
        // `capacity:` is accepted (pure allocation hint).
        r##"String.new("abc", capacity: 100)"##,
    ]);
}

#[test]
fn string_subclass_initialize_with_keywords() {
    // `String.new` routes through the generic `Class#new`, so a
    // subclass-overridden `initialize` — including keyword
    // parameters — must be dispatched (the Arel::Nodes::SqlLiteral
    // shape: `initialize(string, retryable: false)`).
    run_test_once(
        r##"
        class KwStr < String
          attr_reader :opt
          def initialize(s, opt: :none)
            super(s)
            @opt = opt
          end
        end
        s = KwStr.new("abc", opt: 42)
        [s, s.class.name, s.opt, s.encoding.name]
        "##,
    );
}

#[test]
fn string_to_f_underscores() {
    // `String#to_f` accepts underscores between two digits;
    // leading / trailing / consecutive underscores stop the run
    // (and any preceding digits are still returned).
    run_tests(&[
        r##""1_234_567.890_1".to_f"##,
        r##""-5_5e-5_0".to_f"##,
        r##""_9".to_f"##,
        r##""1__0".to_f"##,
        r##""1_".to_f"##,
        r##""1.".to_f"##,
        r##"" 1.2 ".to_f"##,
    ]);
}

#[test]
fn string_dump_and_inspect_codepoint_forms() {
    // `dump`: `#` followed by `$` / `@` / `{` is escaped to `\#`,
    // BMP non-ASCII uses `\uNNNN`, supplementary uses `\u{N}`.
    run_tests(&[
        r##""\u{0080}".dump"##,
        r##""\u{10000}".dump"##,
        r##"("#" + "$").dump"##,
        r##"("#" + "@").dump"##,
        r##"("#" + "{").dump"##,
    ]);
    // `inspect`: same codepoint-form rules (BMP `\uNNNN`, beyond
    // BMP `\u{N}`).
    run_tests(&[r##""\u{0080}".inspect"##, r##""\u{0001}".inspect"##]);
}

#[test]
fn string_encode_xml_option_validation() {
    // `:xml` option accepts only `:text` / `:attr`; anything else
    // raises ArgumentError before any conversion happens.
    run_tests(&[
        r##""abc".encode("UTF-8", xml: :text)"##,
        r##""abc".encode("UTF-8", xml: :attr)"##,
        r##"begin; "abc".encode("UTF-8", xml: :other); rescue ArgumentError => e; "raised"; end"##,
        r##"begin; (+"abc").encode!("UTF-8", xml: :other); rescue ArgumentError => e; "raised"; end"##,
    ]);
}

#[test]
fn string_interpolation_preserves_invalid_utf8_bytes() {
    // String interpolation `#{...}` must copy operand bytes
    // verbatim rather than route them through
    // `String::from_utf8_lossy`, which would silently rewrite
    // invalid UTF-8 sequences as U+FFFD.
    run_tests(&[
        // Single broken byte appended.
        r##"x81 = [0x81].pack("C").force_encoding("utf-8"); ("abc#{x81}").bytes"##,
        // Broken byte sandwiched between valid prefixes.
        r##"x80 = [0x80].pack("C").force_encoding("utf-8"); ("a#{x80}b").bytes"##,
        // Empty operand still works.
        r##"empty = "".dup.force_encoding("ASCII-8BIT"); ("abc#{empty}").bytes"##,
        // Valid multibyte UTF-8 operand.
        r##"jp = "あ"; ("hi#{jp}").bytes"##,
        // The result keeps the operand encoding when only one
        // string operand is non-empty.
        r##"x81 = [0x81].pack("C").force_encoding("utf-8"); ("#{x81}").encoding.name"##,
    ]);
}

#[test]
fn string_interpolation_formats_integers_in_place() {
    // A Fixnum operand is written into the result buffer directly
    // (no intermediate `to_s` String); the text must be exactly
    // `Integer#to_s`, and the result's encoding / code range must
    // negotiate as a 7-bit piece would.
    run_tests(&[
        r##"i = 0; ["#{i}", "#{-1}", "#{42}", "#{-9007199254740993}"]"##,
        r##"a = 2**62 - 1; b = -(2**62); c = 2**62; d = -(2**62) - 1; ["#{a}", "#{b}", "#{c}", "#{d}", "#{2**80}", "#{-(2**80)}"]"##,
        r##"s = "n#{1}#{22}#{333}"; [s, s.encoding.name, s.ascii_only?, s.valid_encoding?, s.frozen?]"##,
        r##"s = "あ#{1}い#{-2}う"; [s, s.encoding.name, s.ascii_only?, s.valid_encoding?, s.length]"##,
        r##"s = "v#{1.5}#{nil}#{true}#{:sym}#{2}"; [s, s.encoding.name]"##,
        // Results longer than the inline buffer.
        r##"s = "#{"x" * 30}#{123456789}#{"y" * 30}"; [s.bytesize, s.ascii_only?, s.valid_encoding?, s[28, 14]]"##,
        r##"x = "\xff".b; s = "#{x}#{7}"; [s.bytes, s.encoding.name, s.ascii_only?]"##,
        r##"e = "abc".encode("UTF-16LE"); s = "#{e}"; [s.encoding.name, s.bytesize]"##,
    ]);
    // A refined `Integer#to_s` still wins over the in-place path.
    run_test(
        r##"
            module IntTos
              refine Integer do
                def to_s; "<int>"; end
              end
            end
            using IntTos
            i = 5
            ["#{i}", "#{-1}#{i}", "#{2**70}"]
            "##,
    );
}

#[test]
fn string_interpolation_never_calls_to_s_on_a_string() {
    // CRuby's `objtostring` returns a `T_STRING` operand as it is,
    // so neither a refined `String#to_s` nor a subclass override is
    // called for the literal pieces or for a String value, while a
    // refined `Integer#to_s` still is.
    run_test(
        r##"
            module StrTos
              refine String do
                def to_s; "R"; end
              end
              refine Integer do
                def to_s; "I"; end
              end
            end
            using StrTos
            class SubStr < String
              def to_s; "SUB"; end
            end
            s = "abc"
            ["#{s}", "<#{s}>", "#{1}#{s}", "#{SubStr.new("q")}", "#{:sym}#{nil}"]
            "##,
    );
}

#[test]
fn string_interpolation_falls_back_when_to_s_returns_non_string() {
    // Exercises `concatenate_string_inner`'s else branch:
    // `tos_dispatch` returns the user-defined `to_s` result
    // verbatim, so a `to_s` override that returns a non-String
    // forces the bogus result to be discarded and replaced by
    // the default `Object#to_s` form (`#<ClassName:0xADDR>`),
    // matching CRuby's `rb_obj_as_string` semantics.
    //
    // Address bytes are non-deterministic, so each case asserts
    // structural shape via a regex match rather than the raw
    // concatenation.
    run_test(
        r##"
            class MTosInt; def to_s; 42; end; end
            class MTosNil; def to_s; nil; end; end
            class MTosAry; def to_s; [1, 2]; end; end
            class MTosNum; def to_s; 7; end; end
            class MTosOk;  def to_s; "ok"; end; end
            r1 = ("abc#{MTosInt.new}" =~ /\A abc\#<MTosInt:0x[0-9a-f]+> \z/x) ? "ok" : "fail"
            r2 = ("abc#{MTosNil.new}" =~ /\A abc\#<MTosNil:0x[0-9a-f]+> \z/x) ? "ok" : "fail"
            r3 = ("abc#{MTosAry.new}" =~ /\A abc\#<MTosAry:0x[0-9a-f]+> \z/x) ? "ok" : "fail"
            # Array instance with a singleton `to_s` falls back to its
            # real class (Array), not the singleton class.
            a = [1, 2]; def a.to_s; 99; end
            r4 = ("x#{a}y" =~ /\A x\#<Array:0x[0-9a-f]+>y \z/x) ? "ok" : "fail"
            # Sandwiched between String operands so the loop hits both
            # the String branch and the fallback branch in one call;
            # the fix must not desync the running encoding either.
            s = "lhs " + "rhs#{MTosNum.new}!"
            r5 = (s =~ /\A lhs\ rhs\#<MTosNum:0x[0-9a-f]+>! \z/x) ? "ok" : "fail"
            # Sanity: a `to_s` that *does* return a String still takes
            # the non-fallback (is_rstring_inner) path.
            r6 = "abc#{MTosOk.new}"
            [r1, r2, r3, r4, r5, r6]
            "##,
    );
}

// The 'R' / 'r' / '^' directives below are Ruby 4.1+ additions.
// Our reference Ruby (4.0.1) doesn't know them, so we exercise
// monoruby in isolation via `run_test_no_result_check` and use
// `raise` for failure detection — `run_test` would not be useful
// because every comparison would short-circuit on CRuby.

#[test]
fn string_unpack_uleb128_directive() {
    // 'R' decodes ULEB128 unsigned integers. Bit 7 of each byte
    // signals continuation; the payload is 7 bits per byte.
    run_test_no_result_check(
        r##"
            cases = [
                ["\x00",                                          [0]],
                ["\x01",                                          [1]],
                ["\x7f",                                          [127]],
                ["\x80\x01",                                      [128]],
                ["\xff\x7f",                                      [0x3fff]],
                ["\x80\x80\x01",                                  [0x4000]],
                ["\xff\xff\xff\xff\x0f",                          [0xffffffff]],
                ["\x80\x80\x80\x80\x10",                          [0x100000000]],
                # 64-bit max takes 10 bytes.
                ["\xff\xff\xff\xff\xff\xff\xff\xff\xff\x01",      [0xffff_ffff_ffff_ffff]],
                # '*' decodes until the source is exhausted.
                ["\x01\x02",     [1, 2],   "R*"],
                ["\x7f\x80\x01", [127, 128], "R*"],
                # Incomplete tail under a fixed count → nil; under
                # '*' the partial run is silently dropped.
                ["\xFF",         [nil]],
                ["\xFF",         [],       "R*"],
            ]
            cases.each do |bytes, expected, directive|
                directive ||= "R"
                got = bytes.unpack(directive)
                raise "unpack(#{directive.inspect}) on #{bytes.bytes.inspect} " \
                      "→ #{got.inspect}, expected #{expected.inspect}" unless got == expected
            end

            # Round-trip via `pack('R')` for a representative range,
            # including the i32 / u32 / u64 boundaries.
            [0, 1, 127, 128, 16384, 65535, 4294967295,
             18446744073709551615].each do |i|
                got = [i].pack("R").unpack("R")[0]
                raise "pack/unpack roundtrip failed for #{i}: got #{got.inspect}" unless got == i
            end

            # `pack('R*')` accepts a stream of values.
            packed = [0, 127, 128, 16384].pack("R*")
            got = packed.unpack("R*")
            raise "pack(R*)/unpack(R*) failed: #{got.inspect}" unless got == [0, 127, 128, 16384]
            "##,
    );
}

#[test]
fn string_modulo_to_ary_coercion() {
    // `String#%` calls `to_ary` on a non-Array, non-Hash argument
    // before falling back to "wrap in a singleton array". This
    // matches CRuby and lets a mock that defines `to_ary` drive
    // the splatted-arguments code path.
    run_test(
        r##"
            class MAry1; def to_ary; [3.14]; end; end
            class MAry2; def to_ary; [1, 2]; end; end
            class MAryBad; def to_ary; 5; end; end
            r1 = "%f" % MAry1.new
            r2 = "%d-%d" % MAry2.new
            r3 = begin
                   "%d" % MAryBad.new
                 rescue TypeError
                   "raised"
                 end
            [r1, r2, r3]
            "##,
    );
}

#[test]
fn string_unpack_sleb128_directive() {
    // 'r' decodes SLEB128 signed integers. Same continuation
    // layout as ULEB128, but bit 6 of the final byte is sign-
    // extended.
    run_test_no_result_check(
        r##"
            cases = [
                ["\x00",         [0]],
                ["\x01",         [1]],
                ["\x7f",         [-1]],
                ["\x7e",         [-2]],
                ["\xff\x00",     [127]],
                ["\x80\x01",     [128]],
                ["\x81\x7f",     [-127]],
                ["\x80\x7f",     [-128]],
                ["\x00\x01\x7f", [0, 1, -1], "r*"],
                ["\xFF",         [nil]],
                ["\xFF",         [],         "r*"],
            ]
            cases.each do |bytes, expected, directive|
                directive ||= "r"
                got = bytes.unpack(directive)
                raise "unpack(#{directive.inspect}) on #{bytes.bytes.inspect} " \
                      "→ #{got.inspect}, expected #{expected.inspect}" unless got == expected
            end

            # Round-trip through `pack('r')` for both signs and the
            # transition points where a continuation byte is required.
            [-1, 0, 1, -127, 127, 128, -128, 16384, -16385,
             0x7fff_ffff, -0x8000_0000,
             0x7fff_ffff_ffff_ffff, -0x8000_0000_0000_0000].each do |i|
                got = [i].pack("r").unpack("r")[0]
                raise "pack/unpack roundtrip failed for #{i}: got #{got.inspect}" unless got == i
            end

            # `pack('r*')` for multiple values.
            packed = [-1, 0, 1, 128, -128].pack("r*")
            got = packed.unpack("r*")
            raise "pack(r*)/unpack(r*) failed: #{got.inspect}" unless got == [-1, 0, 1, 128, -128]
            "##,
    );
}

#[test]
fn string_cmp_inverse_dispatch() {
    // When the rhs lacks `to_str`, `String#<=>` falls back to
    // `rhs.<=>(self)` and inverts the result. Returns nil if the
    // rhs lacks `<=>` too, or its `<=>` returns nil.
    run_test(
        r##"
            class MCmpNeg; def <=>(other); -1; end; end
            class MCmpZero; def <=>(other); 0; end; end
            class MCmpNil; def <=>(other); nil; end; end
            class MCmpStr; def to_str; "zzz"; end; end
            r1 = "abc" <=> MCmpNeg.new            # rhs.<=> -> -1, inverted -> 1
            r2 = "abc" <=> MCmpZero.new           # 0 inverts to 0
            r3 = ("abc" <=> MCmpNil.new).inspect  # nil
            r4 = ("abc" <=> Object.new).inspect   # neither to_str nor <=>
            r5 = "abc" <=> MCmpStr.new            # to_str path: "abc" < "zzz"
            [r1, r2, r3, r4, r5]
            "##,
    );
}

#[test]
fn string_unpack_offset_directive() {
    // '^' returns the current byte offset since the start of the
    // unpack walk. The offset reflects all preceding directives,
    // including `X` (back), and is added to the optional
    // `offset:` keyword.
    run_test_no_result_check(
        r##"
            cases = [
                # Empty input — offset is the base offset (0).
                [""                 , "^"     , [0]                 ],
                # `^` doesn't consume; after `CC` we're at byte 1
                # (only one byte was actually available).
                ["a"                , "CC^"   , [97, nil, 1]        ],
                # `offset:` keyword bumps the reported offset.
                ["abc"              , ["^", { offset: 1 }], [1]     ],
                # `X` walks back; the offset reflects that.
                ["\x01\x02\x03\x04", "C3X2^" , [1, 2, 3, 1]         ],
                # `x` skips forward.
                ["\x01\x02\x03\x04", "Cx2^"  , [1, 3]               ],
                # Fixed-width string directives consume their full
                # width.
                ["foo"              , "A4^"   , ["foo", 3]          ],
                ["foo"              , "a4^"   , ["foo", 3]          ],
                ["foo"              , "Z5^"   , ["foo", 3]          ],
                # `*` consumes everything remaining.
                ["foo   "           , "A*^"   , ["foo", 6]          ],
                ["foo\0"            , "Z*^"   , ["foo", 4]          ],
            ]
            cases.each do |input, directive, expected|
                got = if directive.is_a?(Array)
                          input.unpack(directive[0], **directive[1])
                      else
                          input.unpack(directive)
                      end
                raise "unpack(#{directive.inspect}) on #{input.inspect} " \
                      "→ #{got.inspect}, expected #{expected.inspect}" unless got == expected
            end

            # `^` is unpack-only; pack treats it as a no-op (the
            # accompanying values are still consumed for any
            # surrounding directives, but `^` itself emits nothing).
            raise "pack('^') should be empty" unless [].pack("^") == ""
            raise "pack('C^C') should ignore '^'" unless [1, 2].pack("C^C") == "\x01\x02".b
            "##,
    );
}

#[test]
fn string_eq_to_str_dispatch() {
    // `String#==` returns false for any non-String rhs that does
    // not respond to `to_str`. If the rhs *responds to* `to_str`,
    // `String#==` dispatches to `rhs == self` (without actually
    // calling to_str).
    run_test(
        r##"
            class MEqStrTrue; def to_str; "x"; end; def ==(o); true; end; end
            class MEqStrOnly; def to_str; "hello"; end; end
            r1 = "hello" == 5
            r2 = "hello" == :hello
            r3 = "hello" == Object.new
            r4 = "hello" == MEqStrTrue.new   # rhs#== returns true
            r5 = "hello" == MEqStrOnly.new   # rhs falls back to Object#== -> false
            [r1, r2, r3, r4, r5]
            "##,
    );
}

// ----- S2: encoding propagation through string-producing ops -----

#[test]
fn case_fast_path_basic() {
    // ASCII-only inputs cover the byte-level fast path; the slow
    // path is exercised via the UTF-8 / Turkic tests below.
    run_test(r#""Hello, World!".upcase"#);
    run_test(r#""Hello, World!".downcase"#);
    run_test(r#""Hello, World!".swapcase"#);
    run_test(r#""hello world".capitalize"#);
    run_test(r#""".upcase"#);
    run_test(r#""".downcase"#);
    run_test(r#""".capitalize"#);
    run_test(r#""".swapcase"#);
    // Mixed letters / digits / punctuation — non-letters pass through.
    run_test(r#""a1b2 c3!".upcase"#);
    run_test(r#""A1B2 C3!".downcase"#);
}

#[test]
fn case_fast_path_turkic_falls_back() {
    // Turkic mode on ASCII can still produce non-ASCII output
    // (`i` → `İ`, `I` → `ı`), so the fast path must punt.
    run_test(r#""istanbul".upcase(:turkic)"#);
    run_test(r#""ISTANBUL".downcase(:turkic)"#);
}

#[test]
fn case_fast_path_utf8_slow_path() {
    // Non-ASCII receivers always hit the slow path.
    run_test(r#""Café".upcase"#);
    run_test(r#""CAFÉ".downcase"#);
    run_test(r#""ß".downcase(:fold)"#);
}

#[test]
fn case_bang_fast_path_changed_vs_nil() {
    // CRuby contract: bang variants return self on change, nil on no-op.
    run_test(
        r#"
              s = "hello".dup
              [s.upcase!, s, s.upcase!]
            "#,
    );
    run_test(
        r#"
              s = "HELLO".dup
              [s.downcase!, s, s.downcase!]
            "#,
    );
    run_test(
        r#"
              s = "Hello".dup
              [s.swapcase!, s]
            "#,
    );
    run_test(
        r#"
              s = "hello".dup
              [s.capitalize!, s, s.capitalize!]
            "#,
    );
    // Pure non-letters: no change → nil from the bang variant.
    run_test(
        r#"
              s = "1234!".dup
              [s.upcase!, s]
            "#,
    );
}

#[test]
fn case_methods_preserve_encoding() {
    run_test(r#""hello".encode("US-ASCII").upcase.encoding.to_s"#);
    run_test(r#""HELLO".encode("US-ASCII").downcase.encoding.to_s"#);
    run_test(r#""hello".encode("US-ASCII").capitalize.encoding.to_s"#);
    run_test(r#""Hello".encode("US-ASCII").swapcase.encoding.to_s"#);
    // ASCII-8BIT receivers stay binary after case mapping.
    run_test(r#""abc".dup.force_encoding("ASCII-8BIT").upcase.encoding.to_s"#);
    // Bang variants too.
    run_test(
        r#"
              s = "hello".encode("US-ASCII")
              s.upcase!
              s.encoding.to_s
            "#,
    );
    run_test(
        r#"
              s = "Hello".encode("US-ASCII")
              s.swapcase!
              s.encoding.to_s
            "#,
    );
}

#[test]
fn padding_methods_preserve_encoding() {
    run_test(r#""abc".encode("US-ASCII").ljust(5).encoding.to_s"#);
    run_test(r#""abc".encode("US-ASCII").rjust(5).encoding.to_s"#);
    run_test(r#""abc".encode("US-ASCII").center(5).encoding.to_s"#);
    // Width <= length: still preserves encoding.
    run_test(r#""abc".encode("US-ASCII").ljust(2).encoding.to_s"#);
    run_test(r#""abc".encode("US-ASCII").rjust(2).encoding.to_s"#);
}

#[test]
fn pad_multibyte_pad_string() {
    // `ljust(N, "ab")` for the long-pad path — the partial cycle
    // at the end exercises the byte == char branch in `write_pad`.
    run_test(r#""x".ljust(10, "ab")"#);
    run_test(r#""x".rjust(10, "ab")"#);
    run_test(r#""x".center(10, "ab")"#);
    // Pad with multibyte chars: iter_char_bytes branch.
    run_test(r#""abc".ljust(5, "あ")"#);
    run_test(r#""abc".rjust(5, "あ")"#);
    run_test(r#""abc".center(5, "あ")"#);
    // Self multibyte + ASCII pad.
    run_test(r#""あ".ljust(5, "abc")"#);
    run_test(r#""あ".rjust(5, "abc")"#);
    run_test(r#""あい".center(7)"#);
    // Center asymmetric — extra char goes to the tail.
    run_test(r#""x".center(10, "ab")"#);
}

#[test]
fn pad_no_op_returns_fresh_string() {
    // CRuby returns a NEW object when width ≤ length.
    run_test(
        r#"
              s = "abc"
              [s.ljust(2).equal?(s), s.rjust(2).equal?(s), s.center(2).equal?(s)]
            "#,
    );
    run_test(r#""abc".ljust(3)"#);
    run_test(r#""abc".rjust(3)"#);
    run_test(r#""abc".center(3)"#);
    run_test(r#""abc".ljust(-5)"#);
}

#[test]
fn pad_encoding_compat_errors() {
    // Previously ljust/rjust silently accepted incompatible
    // encodings on the pad — the check now matches CRuby.
    run_test_error(
        r#"
              s = "abc".dup.force_encoding("EUC-JP")
              p = "x".dup.force_encoding("ISO-2022-JP")
              s.ljust(10, p)
            "#,
    );
    run_test_error(
        r#"
              s = "abc".dup.force_encoding("EUC-JP")
              p = "x".dup.force_encoding("ISO-2022-JP")
              s.rjust(10, p)
            "#,
    );
    run_test_error(
        r#"
              s = "abc".dup.force_encoding("EUC-JP")
              p = "x".dup.force_encoding("ISO-2022-JP")
              s.center(10, p)
            "#,
    );
}

#[test]
fn pad_zero_width_pad_raises() {
    run_test_error(r#""abc".ljust(5, "")"#);
    run_test_error(r#""abc".rjust(5, "")"#);
    run_test_error(r#""abc".center(5, "")"#);
}

#[test]
fn succ_walks_the_receivers_own_encoding() {
    // `#succ` used to increment a Unicode scalar and write its
    // UTF-8, whatever the receiver was labelled: an EUC-JP string
    // came back holding bytes that are not characters in EUC-JP.
    // CRuby carries in the receiver's own encoding — the successor
    // of Shift_JIS `0x7F` is `0xA1`, because `0x80..0xA0` lead
    // nothing there, and EUC-JP's carries instead.
    run_test_once(
        r##"(f=->(enc, *bytes){ s = bytes.pack("C*").force_encoding(enc); begin; [s.succ.bytes, s.succ.encoding.name]; rescue => e; [e.class.to_s, e.message]; end }; [
              f.call("EUC-JP", 0x00, 0x7F), f.call("Shift_JIS", 0x00, 0x7F),
              f.call("Emacs-Mule", 0x00, 0x7F), f.call("EUC-JP", 0x00, 0x80),
              f.call("Shift_JIS", 0x00, 0xDF), f.call("Shift_JIS", 0x00, 0xA0),
              f.call("EUC-JP", 0xA4, 0xA2), f.call("Shift_JIS", 0x82, 0xA0),
              f.call("EUC-JP", 0x8E, 0xA1), f.call("EUC-JP", 0x8F, 0xA1, 0xA1),
              f.call("EUC-JP", 0x5A), f.call("EUC-JP", 0x39),
              f.call("EUC-JP", 0x5A, 0xA4, 0xA2), f.call("Shift_JIS", 0x5A, 0x82, 0xA0),
              f.call("Emacs-Mule", 0x81, 0xA0, 0x5A), f.call("Emacs-Mule", 0x5A, 0x81, 0xFF),
              f.call("Shift_JIS", 0xB1), f.call("Shift_JIS", 0xDF),
              f.call("EUC-JP"), f.call("EUC-JP", 0x2D),
            ])"##,
    );
}

#[test]
fn succ_on_broken_and_byte_receivers() {
    // The same walk answers where the UTF-8 one raised — a broken
    // receiver has no UTF-8 view, and CRuby steps its characters
    // anyway — and stops a BINARY or US-ASCII receiver from
    // stepping bytes its encoding has no character for.
    run_test_once(
        r##"(f=->(enc, *bytes){ s = bytes.pack("C*").force_encoding(enc); begin; [s.succ.bytes, s.succ.encoding.name]; rescue => e; [e.class.to_s, e.message]; end }; [
              f.call("UTF-8", 0x41, 0xFF, 0x42), f.call("UTF-8", 0x41, 0xFF),
              f.call("UTF-8", 0xFF), f.call("UTF-8", 0x7F),
              f.call("ASCII-8BIT", 0xFF), f.call("ASCII-8BIT", 0x41, 0xFF),
              f.call("ASCII-8BIT", 0x7A), f.call("US-ASCII", 0x7F),
              f.call("US-ASCII", 0x41, 0x80), f.call("US-ASCII", 0x7A),
              f.call("ISO-8859-1", 0xFF), f.call("ISO-8859-1", 0x41, 0xFF),
              f.call("IBM437", 0x9A), f.call("KOI8-R", 0xFF),
              f.call("TIS-620", 0xDA), f.call("TIS-620", 0xF9),
              f.call("UTF-8", 0xDF, 0xBF), f.call("UTF-8", 0xEF, 0xBF, 0xBF),
              f.call("UTF-8", 0xF4, 0x8F, 0xBF, 0xBF),
              f.call("UTF-8", 0x77, 0xCD, 0x99), f.call("UTF-8", 0x77, 0xE0, 0xA4, 0x83),
            ])"##,
    );
}

#[test]
fn succ_walks_down_to_the_bottom_of_a_class() {
    // The carry is built from the smallest character of the class
    // the stepped one belongs to, which CRuby finds by walking
    // *down* (`enc_pred_char`). The walk crosses whatever byte
    // boundaries lie in the way — below NKO DIGIT ZERO the two-byte
    // UTF-8 tail has to borrow from the lead — and gives up when
    // the class holds one character only, leaving `#succ` to step
    // the character rather than the class.
    run_test_once(
        r##"(g=->(str){ begin; [str.succ.codepoints, str.succ.encoding.name]; rescue => e; [e.class.to_s, e.message]; end }; [
              g.call("߉"), g.call("߀"), g.call("٩"), g.call("٠"),
              g.call("၉"), g.call("၀"), g.call("９"), g.call("０"),
              g.call("ª"), g.call("µ"), g.call("ת"), g.call("ʰ"),
            ])"##,
    );
}

#[test]
fn succ_wraps_within_the_byte_width_it_started_in() {
    // Stepping off the top of a width wraps to the bottom of the
    // same one rather than carrying: the successor of the last
    // two-byte Emacs-Mule character is the first, and with no
    // alphanumeric anywhere the rightmost *character* steps.
    run_test_once(
        r##"(f=->(enc, *bytes){ s = bytes.pack("C*").force_encoding(enc); begin; [s.succ.bytes, s.succ.encoding.name]; rescue => e; [e.class.to_s, e.message]; end }; [
              f.call("Emacs-Mule", 0x8F, 0xFF), f.call("Emacs-Mule", 0x81, 0xA0),
              f.call("Emacs-Mule", 0x8F, 0xFE), f.call("Emacs-Mule", 0x5A, 0x8F, 0xFF),
              f.call("EUC-JP", 0xA1, 0xA1), f.call("Shift_JIS", 0x81, 0x40),
              f.call("Shift_JIS", 0xFC, 0xFC), f.call("EUC-JP", 0xFE, 0xFE),
              f.call("EUC-JP", 0x8F, 0xFE, 0xFE), f.call("Emacs-Mule", 0x80),
              f.call("UTF-8", 0xF4, 0x8F, 0xBF, 0xBF), f.call("UTF-8", 0xC2, 0x80),
            ])"##,
    );
}

#[test]
fn succ_asks_each_single_byte_encoding_its_own_table() {
    // Which high-half byte is a character at all, and which of them
    // Onigmo calls a letter, is per encoding: the ISO-8859 family
    // keeps C1 controls where the Windows pages put characters, an
    // undefined byte is no character, and Onigmo marks neither the
    // Hebrew of Windows-1255 nor the Arabic of Windows-1256 alpha,
    // so those step instead of wrapping.
    run_test_once(
        r##"(f=->(enc, *bytes){ s = bytes.pack("C*").force_encoding(enc); begin; [s.succ.bytes, s.succ.encoding.name]; rescue => e; [e.class.to_s, e.message]; end }; [
              f.call("ISO-8859-1", 0x9A), f.call("ISO-8859-2", 0xE1), f.call("ISO-8859-2", 0x9A),
              f.call("ISO-8859-3", 0xA5), f.call("ISO-8859-3", 0xE1), f.call("ISO-8859-15", 0xFF),
              f.call("Windows-1255", 0xE0), f.call("Windows-1256", 0xC1),
              f.call("Windows-1252", 0xFF), f.call("Windows-1250", 0xFF),
              f.call("KOI8-U", 0xFF), f.call("TIS-620", 0xFB),
              f.call("Windows-1258", 0xCC), f.call("Windows-1258", 0xEC),
              f.call("Windows-1258", 0xCB), f.call("Windows-1257", 0xFF),
              f.call("ISO-8859-3", 0xAE), f.call("ISO-8859-7", 0xD2),
            ])"##,
    );
}

#[test]
fn succ_preserves_encoding() {
    run_test(r#""a".encode("US-ASCII").succ.encoding.to_s"#);
    run_test(r#""z".encode("US-ASCII").next.encoding.to_s"#);
}

// ----- S3: encoding-aware == / casecmp -----

#[test]
fn equality_considers_encoding_compatibility() {
    // Same content + ASCII-compat encodings → equal.
    run_test(r#""hello".dup.force_encoding("UTF-8") == "hello".dup.force_encoding("ISO-8859-1")"#);
    // Both empty even with non-ASCII-compat → equal (compat returns the left).
    run_test(r#""".dup.force_encoding("UTF-16BE") == "".dup.force_encoding("UTF-8")"#);
}

#[test]
fn casecmp_returns_nil_on_incompatible_encoding() {
    // ASCII-only content with mismatched non-ASCII-compat side
    // → nil (encoding compat check).
    run_test(
        r#"
              a = "abc".dup.force_encoding("UTF-8")
              b = "abc".dup.force_encoding("UTF-16BE")
              a.casecmp(b)
            "#,
    );
}

#[test]
fn equality_fast_path_checks_encoding() {
    // The runtime `eq_values_bool` fast path used to skip the
    // encoding compat check, so non-ASCII bytes with different
    // encodings compared `true` even though they represent
    // different code points. CRuby returns `false`.
    run_test(r#""\xff".dup.force_encoding("UTF-8") == "\xff".dup.force_encoding("ISO-8859-1")"#);
    // The receiver's `==` and the bypass-able `send(:==, ...)`
    // path agree.
    run_test(
        r#"
              a = "\xff".dup.force_encoding("UTF-8")
              b = "\xff".dup.force_encoding("ISO-8859-1")
              [a == b, a.eql?(b), a.send(:==, b)]
            "#,
    );
}

// ----- S2 expansion: gsub / sub / scan / split / delete / tr / squeeze -----

#[test]
fn gsub_preserves_encoding() {
    // gsub with String pattern + String replacement.
    run_test(r#""abc".dup.force_encoding("US-ASCII").gsub("b", "x").encoding.to_s"#);
    // gsub with Regexp + String.
    run_test(r#""abc".dup.force_encoding("US-ASCII").gsub(/b/, "x").encoding.to_s"#);
    // gsub with Regexp + block.
    run_test(r#""abc".dup.force_encoding("US-ASCII").gsub(/b/) { |m| "X" }.encoding.to_s"#);
    // sub variants too.
    run_test(r#""abc".dup.force_encoding("US-ASCII").sub("a", "z").encoding.to_s"#);
    run_test(r#""abc".dup.force_encoding("US-ASCII").sub(/a/) { "Z" }.encoding.to_s"#);
}

#[test]
fn scan_preserves_encoding() {
    // Single-capture: each match string carries the receiver's encoding.
    run_test(
        r#"
              s = "abcabc".dup.force_encoding("US-ASCII")
              s.scan(/[ab]/).map(&:encoding).map(&:to_s).uniq
            "#,
    );
    // Multi-capture: nested array elements likewise.
    run_test(
        r#"
              s = "ab12cd34".dup.force_encoding("US-ASCII")
              s.scan(/(\w)(\d)/).flatten.map(&:encoding).map(&:to_s).uniq
            "#,
    );
}

#[test]
fn split_preserves_encoding() {
    run_test(
        r#""a,b,c".dup.force_encoding("US-ASCII").split(",").map(&:encoding).map(&:to_s).uniq"#,
    );
    run_test(r#""abc".dup.force_encoding("US-ASCII").split("").map(&:encoding).map(&:to_s).uniq"#);
    // Regexp split too.
    run_test(
        r#""a1b2c".dup.force_encoding("US-ASCII").split(/\d/).map(&:encoding).map(&:to_s).uniq"#,
    );
}

#[test]
fn delete_squeeze_tr_preserve_encoding() {
    run_test(r#""abcabc".dup.force_encoding("US-ASCII").delete("b").encoding.to_s"#);
    run_test(r#""aabbcc".dup.force_encoding("US-ASCII").squeeze.encoding.to_s"#);
    run_test(r#""abc".dup.force_encoding("US-ASCII").tr("ab", "xy").encoding.to_s"#);
    run_test(r#""abcc".dup.force_encoding("US-ASCII").tr_s("c", "X").encoding.to_s"#);
}

// ----- S2 broader rollout -----

#[test]
fn partition_preserves_encoding() {
    // Found-separator path: returns String pieces (already
    // encoding-correct via slicing) — sanity-check.
    run_test(
        r#"
              s = "ab,cd".dup.force_encoding("US-ASCII")
              s.partition(",").map(&:encoding).map(&:to_s)
            "#,
    );
    // Not-found path used to return UTF-8 empty strings.
    run_test(
        r#"
              s = "abc".dup.force_encoding("US-ASCII")
              s.partition("X").map(&:encoding).map(&:to_s)
            "#,
    );
    run_test(
        r#"
              s = "abc".dup.force_encoding("US-ASCII")
              s.rpartition("X").map(&:encoding).map(&:to_s)
            "#,
    );
}

#[test]
fn chilled_string_warns_on_singleton_and_ivar() {
    // CRuby runs the chilled check in `singleton_class_of` and
    // `rb_ivar_set` too, and adjacent string literals are folded
    // into one *literal* — so all of these warn. Execute-only: the
    // message text/stream differs from CRuby's.
    run_test_no_result_check(
        r#"
            Warning[:deprecated] = true
            cap = Object.new
            def cap.write(*a) (@b ||= +""); @b << a.join; end
            def cap.b; @b || ""; end
            def cap.clear; @b = +""; end
            old = $stderr
            $stderr = cap
            begin
              got = []
              [-> { "chilled".singleton_class },
               -> { "chilled".instance_variable_set(:@ivar, 42) },
               -> { s = "still" "+chilled"; s << "-mutated"; s },
               -> { s = "chilled"; def s.foo; end },
               -> { "chilled".extend(Module.new) },
               -> { :chilled.to_s.singleton_class },
               -> { :chilled.to_s.instance_variable_set(:@ivar, 42) }].each do |l|
                cap.clear
                l.call
                got << cap.b
              end
            ensure
              $stderr = old
            end
            got[0..4].each_with_index do |msg, i|
              raise "literal #{i}: #{msg.inspect}" unless msg.include?("literal string will be frozen")
            end
            got[5..6].each_with_index do |msg, i|
              raise "symbol #{i}: #{msg.inspect}" unless msg.include?("string returned by :chilled.to_s")
            end
            # The folded literal really is one string, not a concat.
            raise "not folded" unless ("still" "+chilled") == "still+chilled"
            :ok
            "#,
    );
}

#[test]
fn conversion_protocol_follows_check_funcall() {
    run_tests(&[
        // `to_str` reached through respond_to? + method_missing.
        r#"o = Object.new
               def o.respond_to?(a, *) true end
               def o.method_missing(*a) "o" end
               ["hello".rindex(o), "hello".byterindex(o), "hello".match(o)[0]]"#,
        // ... and a plain `to_str`.
        r#"o = Object.new; def o.to_str() "lo" end
               ["hello".rindex(o), "hello".byterindex(o), "hello".match(o)[0]]"#,
        // `String.try_convert` is `rb_check_convert_type`: no
        // `to_str` and a nil answer are both nil, only a non-nil
        // non-String is the TypeError.
        r#"o = Object.new; def o.to_str; nil; end
               [String.try_convert(o), String.try_convert(Object.new), String.try_convert("x")]"#,
        r#"o = Object.new; def o.to_str; 1; end
               begin; String.try_convert(o); rescue => e; [e.class.to_s, e.message]; end"#,
        // `String#[]` takes no `to_str`: `NUM2LONG`'s TypeError.
        r#"o = Object.new; def o.to_str; "ell"; end
               begin; "hello"[o]; rescue => e; [e.class.to_s, e.message]; end"#,
        r#"o = Object.new; def o.to_int; 1; end; "hello"[o]"#,
        // `insert` converts the replacement before range-checking.
        r#"[Object.new, []].map do |other|
                 begin; "abcd".insert(-6, other); rescue => e; [e.class.to_s, e.message]; end
               end"#,
        // `[]=` calls `to_str` exactly once.
        r#"n = 0
               rep = Object.new
               rep.define_singleton_method(:to_str) { n += 1; 42 }
               err = begin; s = "hello".dup; s[0, 2] = rep; nil; rescue => e; [e.class.to_s, e.message]; end
               [err, n]"#,
        // A Regexp subclass overriding #match sees String#match.
        r#"rec = []
               klass = Class.new(Regexp) do
                 define_method(:match) { |*args| rec << [:match, *args]; super(*args) }
               end
               ["hello".match(klass.new("."))[0], rec]"#,
    ]);
}

#[test]
fn to_c_parses_cruby_grammar() {
    run_tests(&[
        // Integer / Float / Rational parts keep their class.
        r#"["3", "-3", "2.3", "-2.3", "2e3+4i", "2E3+2E4i"].map { |s| c = s.to_c; [c.to_s, c.real.class.to_s, c.imaginary.class.to_s] }"#,
        r#"["2/3", "-2/3", "4+2/3i", "7-2/3i", "1/3", "4/2", "1.0/3", "1.5/2", "1e2/3", "1_0/2_0", "2/3i", "-2/3i"].map { |s| c = s.to_c; [c.to_s, c.real.class.to_s, c.imaginary.class.to_s] }"#,
        // Every imaginary unit letter, and the bare unit.
        r#"["79+4i", "79+4I", "79+4j", "79+4J", "79-i", "79+i", "i", "-i", "+i", "I"].map { |s| s.to_c.to_s }"#,
        // A leading letter that happens to be a unit is the unit.
        r#"["Infinity", "-Infinity", "Insecure", "-Insecure", "NaN", "ruby", ""].map { |s| s.to_c.to_s }"#,
        // Polar form.
        r#"["79@4", "-79@4", "79@-4"].map { |s| s.to_c.to_s }"#,
        // Underscores, surrounding space and trailing garbage.
        r#"["7_9+4_0i", "  79+4i", "79+4i  ", "79+4iruby", "7__9+4__0i", "1+2i+3i", "1i2"].map { |s| s.to_c.to_s }"#,
        // Incomplete tails fall back to what was read.
        r#"["1e", "1/", "1@", "3+", "3-", "2/-3", ".5", "-.5", ".5i", "5.", "+3"].map { |s| s.to_c.to_s }"#,
        // A zero denominator raises.
        r#"begin; "3/0".to_c; rescue => e; e.class.to_s; end"#,
    ]);
}

#[test]
fn index_assign_range_resolves_like_cruby() {
    run_tests(&[
        // A zero-width range inserts; the exclusive bound must be
        // folded *after* the negative bound, not before.
        r#"s = "hello".dup; s[0...0] = ""; s"#,
        r#"s = "hello".dup; s[0...0] = "X"; s"#,
        r#"s = "hello".dup; s[2...2] = "Y"; s"#,
        r#"s = "hello".dup; s[-1...-1] = "Z"; s"#,
        r#"s = "hello".dup; s[0..0] = ""; s"#,
        r#"s = "hello".dup; s[0...-1] = "X"; s"#,
        r#"s = "hello".dup; s[2..-99] = "X"; s"#,
        r#"s = "hello".dup; s[3..1] = "X"; s"#,
        // Beginless / endless ranges.
        r#"s = "hello".dup; s[..2] = "X"; s"#,
        r#"s = "hello".dup; s[2..] = "X"; s"#,
        r#"s = "hello".dup; s[..-4] = "X"; s"#,
        // An out-of-range begin raises, spelled with the range's
        // own dots.
        r#"begin; s = "hello".dup; s[6...7] = "X"; rescue => e; [e.class.to_s, e.message]; end"#,
        r#"begin; s = "hello".dup; s[-6..1] = "X"; rescue => e; e.message; end"#,
        // Non-UTF-8 receivers take the byte route through the same
        // resolution.
        r#"s = "abc".dup.force_encoding("euc-jp"); s[0...0] = "X"; [s.bytes, s.encoding.to_s]"#,
    ]);
}

#[test]
fn dump_and_undump_round_trip_the_encoding() {
    run_tests(&[
        r#""abc".encode("utf-16be").dump"#,
        r#""abc".encode("utf-16le").dump"#,
        r#"s = "abc".encode("utf-16be").dump.undump; [s.bytes, s.encoding.to_s]"#,
        r#"s = "¤¢".dup.force_encoding("euc-jp"); [s.dump, s.dump.undump.bytes]"#,
        r#"["abc".dump, "ÿ".b.dump, "aあ".dump]"#,
        r#"'"\x00a".force_encoding("UTF-16BE")'.undump.bytes"#,
        r#"begin; '"a".dup.force_encoding("nonexistent")'.undump; rescue => e; e.message; end"#,
        r#"begin; '"a".dup'.undump; rescue => e; e.message; end"#,
        r#"begin; '"abc'.undump; rescue => e; e.message; end"#,
        r#"begin; 'abc"'.undump; rescue => e; e.message; end"#,
        r#"'"\x2E force_encoding(\""'.undump.bytes"#,
    ]);
}

#[test]
fn prepend_snapshots_its_arguments() {
    run_tests(&[
        r#"s = "hello".dup; s.prepend(s, s); s"#,
        r#"s = "b".dup; [s.prepend("a"), s]"#,
        r#"s = "c".dup; [s.prepend("a", "b"), s]"#,
        r#"s = "a".dup; [s.prepend, s]"#,
    ]);
}

#[test]
fn sum_without_a_mask_and_scan_group_yield() {
    run_tests(&[
        // `n <= 0` (and a width at or past the accumulator's) means
        // no mask at all.
        r#"["hello".sum, "hello".sum(0), "hello".sum(-1), "hello".sum(4),
                "hello".sum(8), "hello".sum(64), "hello".sum(100)]"#,
        // `scan` yields the groups as one Array argument.
        r#"r = []; "hello world".scan(/(o)(r)?/) { |a| r << a }; r"#,
        r#"r = []; "hello world".scan(/(o)(r)?/) { |a, b| r << [a, b] }; r"#,
        r#"r = []; "hello".scan(/(l)/) { |a| r << a }; r"#,
        r#"r = []; "hello".scan(/l/) { |a| r << a }; r"#,
        r#"r = []; "hello".scan(/(h)(e)(l)/) { |*a| r << a }; r"#,
        r#""hello world".scan(/(o)(r)?/)"#,
    ]);
}

#[test]
fn pad_result_takes_the_negotiated_encoding() {
    run_tests(&[
        // Padding actually added negotiates with the pad's encoding …
        r#"s = "abc".dup.force_encoding("US-ASCII")
               [s.ljust(5, "\u3042").encoding.to_s,
                s.rjust(5, "\u3042").encoding.to_s,
                s.center(7, "\u3042").encoding.to_s]"#,
        // … while an unpadded copy and the default space keep self's.
        r#"s = "abc".dup.force_encoding("US-ASCII")
               [s.ljust(2, "\u3042").encoding.to_s, s.ljust(5).encoding.to_s]"#,
        r#""abc".dup.force_encoding("US-ASCII").ljust(5, "\u3042")"#,
        r#""\u3042\u3042".ljust(5, "x").encoding.to_s"#,
    ]);
}

#[test]
fn index_rindex_reject_an_incompatible_regexp() {
    run_tests(&[
        // A regexp pinned to a native codec compiles, and refuses a
        // subject in another encoding.
        r#"r = Regexp.new("\u308C".encode("euc-jp"))
               [r.source.bytes, r.encoding.to_s, r.fixed_encoding?]"#,
        r#"r = Regexp.new("\u308C".encode("euc-jp"))
               "\u3042\u308C".encode("euc-jp").index(r)"#,
        r#"r = Regexp.new("\u308C".encode("euc-jp"))
               begin; "\u3042\u308C".index(r); rescue => e; [e.class.to_s, e.message]; end"#,
        r#"r = Regexp.new("\u308C".encode("euc-jp"))
               begin; "\u3042\u308C".rindex(r); rescue => e; e.class.to_s; end"#,
        r#"r = Regexp.new("\u308C".encode("euc-jp"))
               begin; "\u3042\u308C".byteindex(r); rescue => e; e.class.to_s; end"#,
    ]);
}

#[test]
fn paragraph_mode_counts_crlf_as_one_newline() {
    run_tests(&[
        r#""hello\nworld\r\n\r\n\nand\nuniverse\n\r\n\n\n\n".lines("")"#,
        r#""hello\r\nworld\n\n\nand\nuniverse\n\n\n\r\n\r\ndog".lines("")"#,
        r#""hello\nworld\n\n\nand\nuniverse\n\n\n\n\n".lines("")"#,
        r#""hello\nworld\n\n\nand\nuniverse\n\n\n\n\ndog".lines("")"#,
        r#""a\r\n\r\nb".lines("", chomp: true)"#,
    ]);
}

#[test]
fn byteslice_range_end_below_zero_is_empty_not_nil() {
    run_tests(&[
        r#"["".byteslice(0..-1), "".byteslice(0...-1), "".byteslice(0..-5)]"#,
        r#"["hello".byteslice(0..-99), "hello".byteslice(2..-99), "hello".byteslice(-1..-99)]"#,
        // An out-of-range *begin* is still nil.
        r#"["hello".byteslice(-99..1), "hello".byteslice(6..-1)]"#,
        r#"["hello".byteslice(5..-1), "hello".byteslice(1..3)]"#,
    ]);
}

#[test]
fn string_subclass_conversions_return_plain_strings() {
    run_tests(&[
        r#"class MyStr1 < String; end
               s = MyStr1.new("hello")
               [s.to_s.class.to_s, s.to_str.class.to_s, s.to_s == "hello",
                s.partition("l").map { |x| x.class.to_s },
                s.partition("x").map { |x| x.class.to_s },
                s.rpartition("x").map { |x| x.class.to_s },
                s.partition(/l./).map { |x| x.class.to_s }]"#,
        // A plain String is still its own `to_s`.
        r#"s = "hello"; s.to_s.equal?(s)"#,
    ]);
}

#[test]
fn ord_and_chop_decode_fixed_width_encodings() {
    run_tests(&[
        // `ord` / `codepoints` decode a character, they do not
        // report its leading byte.
        r#""\n".encode("utf-32be").ord"#,
        r#""\n".encode("utf-16le").ord"#,
        r#""\u3042".encode("utf-16be").ord"#,
        r#""\u{1F600}".encode("utf-16le").ord"#,
        r#"s = "\u{1F600}a".encode("utf-16le"); [s.length, s.chars.map(&:bytes), s.reverse.bytes]"#,
        r#""\xD8".b.dup.force_encoding("utf-16le").length"#,
        r#""\u{1F600}".encode("utf-32be").codepoints"#,
        r#""ab".encode("utf-16be").codepoints"#,
        // ... so `chop` strips a whole CR LF in those encodings.
        r#""abc\r\n".encode("utf-32be").chop.bytes"#,
        r#""abc\r\n".encode("utf-16le").chop.bytes"#,
        r#"s = "abc\r\n".encode("utf-32be").dup; s.chop!; s.bytes"#,
        r#""abc\r\n".chop"#,
        // A frozen receiver raises even with nothing to chop.
        r#"begin; "".freeze.chop!; rescue => e; e.class.to_s; end"#,
        // An empty prefix / suffix is "no change" …
        r#"s = "hello".dup; [s.delete_prefix!(""), s.delete_suffix!(""), s]"#,
        // … but a frozen receiver still raises, match or not.
        r#"["", "xyz", "llo"].map do |suf|
                 begin; "hello".freeze.delete_suffix!(suf); rescue => e; e.class.to_s; end
               end"#,
        r#"["", "xyz", "hel"].map do |pre|
                 begin; "hello".freeze.delete_prefix!(pre); rescue => e; e.class.to_s; end
               end"#,
    ]);
}

#[test]
fn unpack_seek_directives_and_strict_base64() {
    run_tests(&[
        // '@' seeks absolutely: bare is 0, '*' does not move.
        r#""\x01\x02\x03\x04".unpack("C2@C")"#,
        r#""\x01\x02\x03\x04".unpack("C2@*C")"#,
        r#""\x01\x02\x03\x04".unpack("C2@4C")"#,
        r#""\x01\x02\x03\x04".unpack("C3@2C")"#,
        // 'X*' rewinds by the *unread* bytes, and may not pass the
        // start of the string.
        r#""abcd".unpack("C3X*C")"#,
        r#"begin; "abcd".unpack("CX*C"); rescue => e; e.class.to_s; end"#,
        r#""\x01\x02\x03\x04".unpack("C3XC")"#,
        r#""\x01\x02\x03\x04".unpack("C3X0C")"#,
        // 'm0' is strict base64; 'm' skips what it cannot read.
        r#""dGVzdA==".unpack("m0")"#,
        r#""dGV%zdA==".unpack("m")"#,
        r#"begin; "dGV%zdA==".unpack("m0"); rescue => e; [e.class.to_s, e.message]; end"#,
        r#"begin; "dGVzdA".unpack("m0"); rescue => e; e.class.to_s; end"#,
        r#"begin; "dGVzdA==\n".unpack("m0"); rescue => e; e.class.to_s; end"#,
        r#""".unpack("m0")"#,
        // Lenient 'm' (pack.c): a stray byte is skipped, a short final
        // group still yields its bytes, and '=' ends the stream.
        r#""%3D".unpack("m")"#,
        r#""eyJrZXkiOnsibiI6InR0dCJ9fQ".unpack("m")"#,
        r#""XU2VuZCByZWluZm9yY2VtZW50cw===".unpack("m")"#,
        r#""YQ=Zm9v".unpack("m")"#,
        r#""Y".unpack("m")"#,
        r#""YW\nJj".unpack("m")"#,
        // 'w' decodes a BER integer of any width.
        r#""\x84\x80\x80\x80\x80\x80\x80\x80\x80\x00".unpack("w")"#,
        r#""\x00\xce\x0f\x84\x80\x80\x80\x80\x80\x80\x80\x80\x00\x01\x00".unpack("w*")"#,
    ]);
}

#[test]
fn unpack_h_b_returns_us_ascii() {
    // CRuby tags `H`/`h`/`B`/`b` unpack results as US-ASCII,
    // regardless of the receiver's encoding. monoruby used to
    // return UTF-8.
    run_test(r#""\x01".unpack("H")[0].encoding.to_s"#);
    run_test(r#""\x01".unpack("h")[0].encoding.to_s"#);
    run_test(r#""\x01".unpack("B")[0].encoding.to_s"#);
    run_test(r#""\x01".unpack("b")[0].encoding.to_s"#);
    // Non-UTF-8 receiver still produces US-ASCII output.
    run_test(
        r#"
              s = "abc".dup.force_encoding("ASCII-8BIT")
              s.unpack("H4").first.encoding.to_s
            "#,
    );
}

#[test]
fn slice_regexp_preserves_encoding() {
    // `String#[]` / `slice` with a Regexp arg preserves the
    // receiver's encoding on the matched substring.
    run_test(
        r#"
              s = "hello".dup.force_encoding("US-ASCII")
              s[/ell/].encoding.to_s
            "#,
    );
    run_test(
        r#"
              s = "hello".dup.force_encoding("US-ASCII")
              s[/(ll)/, 1].encoding.to_s
            "#,
    );
    run_test(
        r#"
              s = "abc".dup.force_encoding("US-ASCII")
              s[/(?<x>b)/, "x"].encoding.to_s
            "#,
    );
    // String-substring form: the result inherits the
    // *argument's* encoding (matching CRuby —
    // `s[bin_string]` is BINARY even when `s` is US-ASCII).
    run_test(
        r#"
              s = "abcdef".dup.force_encoding("US-ASCII")
              arg = "bcd".dup.force_encoding("BINARY")
              s[arg].encoding.to_s
            "#,
    );
}

// ----- S3 broader rollout -----

#[test]
fn modulo_preserves_format_encoding() {
    // The format string's encoding wins when args are compat.
    run_test(r#"("abc %s".dup.force_encoding("US-ASCII") % "x").encoding.to_s"#);
    // Negotiation between BINARY/UTF-8: passing a non-ASCII
    // chr (0xC3 single byte = invalid UTF-8) keeps BINARY.
    run_test(r#"("hello %s" % 195.chr).encoding.to_s"#);
}

#[test]
fn modulo_raises_on_incompatible_encodings() {
    // UTF-8 format + UTF-16LE arg → CompatibilityError.
    run_test_error(r#""hello %s".encode("utf-8") % "world".encode("UTF-16LE")"#);
}

#[test]
fn cmp_breaks_ties_by_encoding() {
    // Same bytes, different non-ASCII encodings → encoding
    // ordinal breaks the tie. UTF-8 < ISO-8859-1.
    run_test(
        r#"
              a = [0xFF].pack("C").force_encoding("UTF-8")
              b = [0xFF].pack("C").force_encoding("ISO-8859-1")
              [a <=> b, b <=> a]
            "#,
    );
    // 7-bit ASCII content tied across encodings stays 0.
    run_test(
        r#"
              a = "abc".dup.force_encoding("UTF-8")
              b = "abc".dup.force_encoding("US-ASCII")
              a <=> b
            "#,
    );
    // Empty strings in incompatible encodings are 0
    // (compatible_encoding returns the left side).
    run_test(
        r#"
              ("" <=> "".dup.force_encoding("ISO-2022-JP"))
            "#,
    );
}

#[test]
fn upto_terminates_on_an_empty_receiver() {
    // `"".succ` is `""`, so a walk that stops when the current
    // value passes `max` never stops at all — `"".upto("")` ran
    // until the process died. CRuby walks until the current value
    // equals `max.succ` and stops as soon as the successor outgrows
    // `max` or comes back empty, which makes `"".upto("")` empty and
    // `"".upto("a")` exactly one yield.
    run_test_once(
        r##"(f=->(a, b, ex){ begin; a.upto(b, ex).to_a; rescue => e; [e.class.to_s, e.message]; end }; [
              f.call("", "", false), f.call("", "", true),
              f.call("", "a", false), f.call("", "a", true),
              f.call("a", "", false), f.call("a", "", true),
              f.call("a", "a", false), f.call("a", "a", true),
              f.call("a", "e", false), f.call("a", "e", true),
              f.call("y", "z", false), f.call("zz", "aaa", false),
              f.call("a9", "b1", false), f.call("8", "11", false),
              f.call("9", "A", false), f.call("Y", "b", false),
              f.call("08", "11", false), f.call("ab", "a", false),
              f.call("1.2", "1.4", false),
            ])"##,
    );
}

#[test]
fn upto_raises_on_incompatible_encodings() {
    run_test_error(
        r#"
              char1 = "a".dup.force_encoding("EUC-JP")
              char2 = "b".dup.force_encoding("ISO-2022-JP")
              char1.upto(char2) {}
            "#,
    );
}

#[test]
fn reverse_basic() {
    run_test(r#""".reverse"#);
    run_test(r#""a".reverse"#);
    run_test(r#""abc".reverse"#);
    run_test(r#""abcdefghij" * 5"#);
    run_test(r#"("Hello, World!" * 8).reverse"#);
}

#[test]
fn reverse_utf8() {
    run_test(r#""あいう".reverse"#);
    run_test(r#""日本語".reverse"#);
    // Combining-mark form: codepoint reverse swaps the base
    // letter and the combining acute (NOT a grapheme reverse).
    run_test(r#""é".reverse"#);
    run_test(r#""abcあいう".reverse"#);
}

#[test]
fn reverse_preserves_encoding() {
    run_test(r#""abc".reverse.encoding.to_s"#);
    run_test(r#""abc".b.reverse.encoding.to_s"#);
    run_test(r#""abc".encode("US-ASCII").reverse.encoding.to_s"#);
    run_test(r#""abcあ".reverse.encoding.to_s"#);
}

#[test]
fn reverse_broken_utf8_walks_per_byte() {
    // Truncated leading byte stays as its own char.
    run_test(r#""\xC3".dup.force_encoding("UTF-8").reverse.bytes"#);
    // Mixed valid + invalid: per-codepoint reverse keeps the
    // invalid byte in place between the two ASCII chars.
    run_test(r#""a\xC3z".dup.force_encoding("UTF-8").reverse.bytes"#);
    run_test(r#""a\xC3z".dup.force_encoding("UTF-8").reverse.valid_encoding?"#);
}

#[test]
fn reverse_bang_in_place_and_frozen() {
    run_test(
        r#"
              s = "abcあ".dup
              t = s.reverse!
              [s, t, s.equal?(t)]
            "#,
    );
    run_test_error(r#""abc".dup.freeze.reverse!"#);
}

#[test]
fn eucjp_sjis_char_width() {
    // Stateless multibyte (EUC-JP / Shift_JIS) character boundaries
    // must match CRuby (P0 of the per-encoding iteration layer).
    run_tests(&[
        r#""あい".encode("EUC-JP").length"#,
        r#""あい".encode("EUC-JP").each_char.map(&:bytesize)"#,
        r#""ｱｲ".encode("EUC-JP").length"#, // 0x8E kana
        r#""abc".force_encoding("EUC-JP").length"#,
        r#""あAい".encode("Shift_JIS").length"#,
        r#""あAい".encode("Shift_JIS").each_char.map(&:bytesize)"#,
        r#""ﾊﾝｶｸ".encode("Shift_JIS").length"#, // half-width kana
        r#""日本語".encode("EUC-JP").reverse.encode("UTF-8")"#,
        r#""日本語".encode("Shift_JIS").chars.map { |c| c.encode("UTF-8") }"#,
        // EUC-JP 0x8F lead = JIS X 0212 (3-byte char).
        r#"("\x8F\xA2\xAF".dup.force_encoding("EUC-JP")).length"#,
        r#"("\x8F\xA2\xAF" + "A").dup.force_encoding("EUC-JP").each_char.map(&:bytesize)"#,
        r#""".encode("EUC-JP").length"#,
    ]);
}

#[test]
fn eucjp_sjis_broken_input_walks() {
    // The lead byte alone does not settle the width: a lead whose
    // continuation is not a continuation leads nothing and stands
    // on its own, so `#length` / `#chars` / `#reverse` must stop
    // there instead of swallowing the next byte. And `#scrub`
    // replaces an ill-formed *run*, not one subpart per byte, so a
    // truncated EUC-JP tail is one replacement (`8F A1` -> "?").
    // Emacs-Mule rides along: it is a `NamedByte` encoding, but not
    // a byte-wide one, so `String#[]` has to walk it too.
    run_test_once(
        r#"
            res = []
            res << [0x8E, 0x20].pack("C*").force_encoding("EUC-JP").length
            res << [0x8E, 0x20].pack("C*").force_encoding("EUC-JP").chars.map(&:bytes)
            # 0x8E takes the whole A1..FE, not just the kana block.
            res << [0x8E, 0xFC].pack("C*").force_encoding("EUC-JP").valid_encoding?
            res << [0x8E, 0xFC].pack("C*").force_encoding("EUC-JP").length
            res << [0x8F, 0xA1].pack("C*").force_encoding("EUC-JP").scrub("?").bytes
            res << [0x8F, 0xA1, 0x41].pack("C*").force_encoding("EUC-JP").scrub("?").bytes
            res << [0xA1, 0x20, 0xA1, 0xA1].pack("C*").force_encoding("EUC-JP").scrub("?").bytes
            # the block form sees the same subparts the argument form replaces
            res << [].tap { |a|
              [0x8F, 0xA1, 0x41].pack("C*").force_encoding("EUC-JP").scrub { |b| a << b.bytes; "?" }
            }
            # a same-encoding `invalid: :replace` is #scrub, not a round trip
            res << [0xFC, 0xA1, 0xA1].pack("C*").force_encoding("EUC-JP")
                     .encode("EUC-JP", invalid: :replace, replace: "?").bytes
            res << [0x81, 0x00].pack("C*").force_encoding("Shift_JIS").length
            res << [0x81, 0x00].pack("C*").force_encoding("Shift_JIS").chars.map(&:bytes)
            res << [0x00, 0x80].pack("C*").force_encoding("Shift_JIS")
                     .encode("Shift_JIS", invalid: :replace, replace: "?").bytes
            res << [0x81, 0x00, 0x41].pack("C*").force_encoding("Shift_JIS").reverse.bytes
            res << [0x00, 0x8E, 0xA1, 0xA1].pack("C*").force_encoding("Emacs-Mule")[1].bytes
            res << [0x00, 0x8E, 0xA1, 0xA1].pack("C*").force_encoding("Emacs-Mule")[1, 2].bytes
            res
            "#,
    );
}

#[test]
fn eucjp_sjis_char_indexing() {
    // `String#[]` / `#slice` must index EUC-JP / Shift_JIS by
    // *character*, not byte (P1: get_range walks the encoding
    // iterator for variable-width encodings).
    run_tests(&[
        r#""あいうえお".encode("EUC-JP")[1].encode("UTF-8")"#,
        r#""あいうえお".encode("EUC-JP")[1, 2].encode("UTF-8")"#,
        r#""あいうえお".encode("EUC-JP")[1..3].encode("UTF-8")"#,
        r#""あいうえお".encode("EUC-JP")[-2].encode("UTF-8")"#,
        r#""あいうえお".encode("EUC-JP").slice(2, 2).encode("UTF-8")"#,
        r#""漢A字".encode("Shift_JIS")[0].encode("UTF-8")"#,
        r#""漢A字".encode("Shift_JIS")[1].encode("UTF-8")"#,
        r#""漢A字".encode("Shift_JIS")[2].encode("UTF-8")"#,
        r#""漢A字".encode("Shift_JIS")[1..].encode("UTF-8")"#,
        r#""漢A字".encode("Shift_JIS")[5]"#,
        r#""日本語".encode("EUC-JP")[0, 2].encode("UTF-8")"#,
        r#""日本語".encode("Shift_JIS")[1, 2].encode("UTF-8")"#,
    ]);
}

#[test]
fn eucjp_sjis_validity_and_scrub() {
    // P2: per-encoding validity + scrub for EUC-JP / Shift_JIS.
    run_tests(&[
        r#""あい".encode("EUC-JP").valid_encoding?"#,
        r#""漢字".encode("Shift_JIS").valid_encoding?"#,
        r#""abc".force_encoding("EUC-JP").valid_encoding?"#,
        r#""\xFF\xFEok".dup.force_encoding("EUC-JP").valid_encoding?"#,
        r#""a\x80b".dup.force_encoding("Shift_JIS").valid_encoding?"#,
        r#""\x8F\xA2\xAF".dup.force_encoding("EUC-JP").valid_encoding?"#, // JIS X 0212
        r#""a\x80b".dup.force_encoding("Shift_JIS").scrub("?")"#,
        // valid JIS X 0208 left unchanged (compare by bytes to
        // avoid String#inspect's non-UTF-8 rendering).
        r#""a\xA1\xA1b".dup.force_encoding("EUC-JP").scrub("?").bytes"#,
        // each lone invalid byte is its own replacement.
        r#"("\x82\xA0\xFF\xFE".dup.force_encoding("Shift_JIS")).scrub("?").encode("UTF-8")"#,
        // valid content is returned unchanged (scrub is a no-op).
        r#""漢字".encode("EUC-JP").scrub.encode("UTF-8")"#,
    ]);
}

#[test]
fn eucjp_sjis_case_mapping() {
    // P3: ASCII-only case mapping for EUC-JP / Shift_JIS;
    // multibyte characters (incl. Shift_JIS trail bytes that
    // fall in the ASCII range) are copied verbatim.
    run_tests(&[
        r#""AaＡあBc".encode("EUC-JP").upcase.encode("UTF-8")"#,
        r#""AaＡあBc".encode("EUC-JP").downcase.encode("UTF-8")"#,
        r#""AaＡあBc".encode("EUC-JP").swapcase.encode("UTF-8")"#,
        r#""aAＡあBc".encode("EUC-JP").capitalize.encode("UTF-8")"#,
        r#""ＸyＺz漢K".encode("Shift_JIS").upcase.encode("UTF-8")"#,
        r#""ＸyＺz漢K".encode("Shift_JIS").downcase.encode("UTF-8")"#,
        r#""ＸyＺz漢K".encode("Shift_JIS").swapcase.encode("UTF-8")"#,
        r#""ＸyＺz漢K".encode("Shift_JIS").capitalize.encode("UTF-8")"#,
        r#"(x = "ABc".encode("EUC-JP"); x.upcase!; x.encode("UTF-8"))"#,
        r#""ABC".encode("EUC-JP").upcase!"#, // no change -> nil
        r#""漢字abc".encode("Shift_JIS").upcase.encode("UTF-8")"#,
    ]);
}

#[test]
fn eucjp_sjis_split_empty_sep() {
    // P3 (step 2): `split("")` splits an EUC-JP / Shift_JIS
    // receiver into characters (was ArgumentError).
    run_tests(&[
        r#""aあbいc".encode("EUC-JP").split("").map { |x| x.encode("UTF-8") }"#,
        r#""aあbいc".encode("EUC-JP").split("", 3).map { |x| x.encode("UTF-8") }"#,
        r#""aあbいc".encode("EUC-JP").split("", -1).map { |x| x.encode("UTF-8") }"#,
        r#""".encode("EUC-JP").split("")"#,
        r#""漢A字".encode("Shift_JIS").split("").map { |x| x.encode("UTF-8") }"#,
        r#"(r = []; "aあb".encode("EUC-JP").split("") { |c| r << c.encode("UTF-8") }; r)"#,
        r#""aあbいc".encode("EUC-JP").split("", 1).map { |x| x.encode("UTF-8") }"#,
    ]);
}

#[test]
fn eucjp_sjis_count_delete() {
    // P3 (step 3): `count` / `delete` over a non-UTF-8 receiver
    // with ASCII-only sets (multibyte chars participate only via
    // a negated set); a non-ASCII set in a different encoding is
    // an Encoding::CompatibilityError.
    run_tests(&[
        r#""aあbいcaa".encode("EUC-JP").count("a")"#,
        r#""aあbいcaa".encode("EUC-JP").count("^a")"#,
        r#""aあbいcaa".encode("EUC-JP").delete("a").encode("UTF-8")"#,
        r#""aあbいcaa".encode("EUC-JP").delete("^a").encode("UTF-8")"#,
        r#"begin; "aあ".encode("EUC-JP").count("あ"); :no; rescue Encoding::CompatibilityError; :ce; end"#,
        r#"begin; "aあ".encode("EUC-JP").delete("あ"); :no; rescue Encoding::CompatibilityError; :ce; end"#,
        r#""AxＡあ".encode("Shift_JIS").count("A-Z")"#,
        r#""AxＡあ".encode("Shift_JIS").delete("a-z").encode("UTF-8")"#,
        r#""漢字".encode("EUC-JP").count("a")"#,
        r#""abcabc".encode("EUC-JP").delete("b").encode("UTF-8")"#,
        r#"(s = "abcあ".encode("EUC-JP"); s.delete!("b"); s.encode("UTF-8"))"#,
        r#""ac".encode("EUC-JP").delete!("z")"#, // no change -> nil
    ]);
}

#[test]
fn eucjp_sjis_tr_squeeze() {
    // P3 (step 4): `tr`/`tr_s`/`squeeze` over a non-UTF-8 receiver
    // with ASCII-only specs (multibyte kept verbatim unless a
    // negated `from` replaces/deletes it).
    run_tests(&[
        r#""aあbいcaabあ".encode("EUC-JP").squeeze.encode("UTF-8")"#,
        r#""aあbいcaabあ".encode("EUC-JP").squeeze("a").encode("UTF-8")"#,
        r#""aあbいcaabあ".encode("EUC-JP").tr("abc", "xyz").encode("UTF-8")"#,
        r#""aあbいcaabあ".encode("EUC-JP").tr("a-c", "A-C").encode("UTF-8")"#,
        r#""aあbいcaabあ".encode("EUC-JP").tr("^a", "_").encode("UTF-8")"#,
        r#""aあbいcaabあ".encode("EUC-JP").tr("a", "").encode("UTF-8")"#,
        r#""aあbいcaabあ".encode("EUC-JP").tr_s("a", "X").encode("UTF-8")"#,
        r#"begin; "aあ".encode("EUC-JP").tr("あ", "x"); :no; rescue Encoding::CompatibilityError; :ce; end"#,
        r#""AABBＸＸ".encode("Shift_JIS").squeeze.encode("UTF-8")"#,
        r#""abcabc".encode("Shift_JIS").tr("ac", "AC").encode("UTF-8")"#,
        r#"(x = "aabc".encode("EUC-JP"); x.squeeze!; x.encode("UTF-8"))"#,
        r#""abc".encode("EUC-JP").squeeze!"#, // no change -> nil
        r#"(y = "abcabc".encode("EUC-JP"); y.tr!("b", "B"); y.encode("UTF-8"))"#,
        r#""abc".encode("EUC-JP").tr!("z", "Z")"#, // no change -> nil
        // negated `from` with empty `to` deletes (incl. multibyte).
        r#""aあbいcaab".encode("EUC-JP").tr("^a", "").encode("UTF-8")"#,
        // tr_s! non-UTF-8: changed, then no-change -> nil.
        r#"(z = "aabいc".encode("EUC-JP"); z.tr_s!("a", "X"); z.encode("UTF-8"))"#,
        r#""abc".encode("EUC-JP").tr_s!("z", "Z")"#,
        // squeeze with a non-ASCII set in a different encoding.
        r#"begin; "aあ".encode("EUC-JP").squeeze("あ"); :no; rescue Encoding::CompatibilityError; :ce; end"#,
        // Map replacement that is a no-op but still "matched".
        r#""aaあ".encode("EUC-JP").tr("a", "a").encode("UTF-8")"#,
        // tr! non-UTF-8 on Shift_JIS (changed).
        r#"(q = "aabc".encode("Shift_JIS"); q.tr!("a", "A"); q.encode("UTF-8"))"#,
    ]);
}

#[test]
fn eucjp_sjis_index_rindex() {
    // P3 (step 5): `index`/`rindex` with a String needle over a
    // non-UTF-8 receiver — character index, matches constrained to
    // character boundaries; incompatible needle encoding raises.
    run_tests(&[
        r#""aあbいcあb".encode("EUC-JP").index("b")"#,
        r#""aあbいcあb".encode("EUC-JP").index("b", 4)"#,
        r#""aあbいcあb".encode("EUC-JP").index("z")"#,
        r#""aあbいcあb".encode("EUC-JP").rindex("b")"#,
        r#""aあbいcあb".encode("EUC-JP").rindex("b", 3)"#,
        r#""aあbいcあb".encode("EUC-JP").index("")"#,
        r#""aあbいcあb".encode("EUC-JP").index("", 99)"#,
        r#""aあbいcあb".encode("EUC-JP").rindex("")"#,
        r#"begin; "aあ".encode("EUC-JP").index("い"); :no; rescue Encoding::CompatibilityError; :ce; end"#,
        r#"begin; "aあ".encode("EUC-JP").rindex("い"); :no; rescue Encoding::CompatibilityError; :ce; end"#,
        // Shift_JIS: 'z' (0x7A) must not match a trail byte.
        r#""X漢Yz漢Y".encode("Shift_JIS").index("Y")"#,
        r#""X漢Yz漢Y".encode("Shift_JIS").rindex("Y")"#,
        r#""X漢Yz漢Y".encode("Shift_JIS").index("z")"#,
        r#""abcabc".encode("EUC-JP").index("bc", 2)"#,
    ]);
}

#[test]
fn eucjp_sjis_insert_aset_slice_bang() {
    // P3 (step 6): `insert` / `[]=` / `slice!` over a non-UTF-8
    // receiver (Integer / Integer+len / Range forms), character
    // indexed; `partition`/`rpartition` now work transitively.
    run_tests(&[
        r#""aあbいc".encode("EUC-JP").insert(2, "X").encode("UTF-8")"#,
        r#""aあbいc".encode("EUC-JP").insert(-1, "Z").encode("UTF-8")"#,
        r#"(t = "aあbいc".encode("EUC-JP"); t[1] = "Z"; t.encode("UTF-8"))"#,
        r#"(u = "aあbいc".encode("EUC-JP"); u[1, 2] = "QQ"; u.encode("UTF-8"))"#,
        r#"(v = "aあbいc".encode("EUC-JP"); v[1..3] = "-"; v.encode("UTF-8"))"#,
        r#"(z = "漢A字".encode("Shift_JIS"); z[1] = "b"; z.encode("UTF-8"))"#,
        r#"(w = "aあbいc".encode("EUC-JP"); r = w.slice!(1); [r.encode("UTF-8"), w.encode("UTF-8")])"#,
        r#"(x = "aあbいc".encode("EUC-JP"); r = x.slice!(1, 2); [r.encode("UTF-8"), x.encode("UTF-8")])"#,
        r#"(y = "aあbいc".encode("EUC-JP"); r = y.slice!(1..2); [r.encode("UTF-8"), y.encode("UTF-8")])"#,
        r#""aあbいc".encode("EUC-JP").partition("b").map { |x| x.encode("UTF-8") }"#,
        r#""aあbいcb".encode("EUC-JP").rpartition("b").map { |x| x.encode("UTF-8") }"#,
        r#"begin; "aあbいc".encode("EUC-JP").rpartition("い"); :no; rescue Encoding::CompatibilityError; :ce; end"#,
        r#"begin; ("ab".encode("EUC-JP"))[5] = "x"; :no; rescue IndexError; :ie; end"#,
    ]);
}

#[test]
fn start_end_with_char_boundary_by_encoding() {
    run_tests(&[
        // UTF-8: a suffix/prefix that splits a multibyte char does
        // not match (must align to a character head).
        r#""\xC3\xA9".end_with?("\xA9")"#,
        r#""\xe3\x81\x82".end_with?("\x82")"#,
        r#""café".end_with?("é")"#,
        r#""café".start_with?("c")"#,
        // UTF-16BE: a surrogate pair is ONE 4-byte character, so a
        // 2-byte suffix landing inside it must not match; an
        // aligned suffix does.
        r#"s = "\xd8\x00\xdc\x00".dup.force_encoding("UTF-16BE")
               s.end_with?("\xdc\x00".dup.force_encoding("UTF-16BE"))"#,
        r#"s = "\xd8\x00\xdc\x00".dup.force_encoding("UTF-16BE")
               s.end_with?("\x00\xdc\x00".dup.force_encoding("UTF-16BE"))"#,
        r#""abcd".encode("UTF-16BE").end_with?("cd".encode("UTF-16BE"))"#,
        r#""abcd".encode("UTF-16LE").start_with?("ab".encode("UTF-16LE"))"#,
        r#""abcd".encode("UTF-32BE").end_with?("d".encode("UTF-32BE"))"#,
    ]);
}

#[test]
fn byte_encoding_sub_gsub() {
    run_tests(&[
        // sub/gsub on 8-bit byte-oriented receivers: results keep
        // the receiver's bytes (surrogate-space round-trip) and
        // encoding.
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); r = l.gsub("h", "H"); [r.bytes, r.encoding.to_s]"#,
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); r = l.sub(/l+/, "L"); [r.bytes, r.encoding.to_s]"#,
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); r = l.gsub(/h/) { |m| m.upcase }; [r.bytes, r.encoding.to_s]"#,
        // Block sees the matched chunk in the receiver's encoding.
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); encs = []; l.gsub(/h/) { |m| encs << [m.bytes, m.encoding.to_s]; m }; l.gsub(/l+/) { |m| encs << [m.bytes, m.encoding.to_s]; m }; s = "h\xE9".dup.force_encoding("ISO-8859-1"); l.gsub(s) { |m| encs << [m.bytes, m.encoding.to_s]; m }; encs"#,
        // Hash replacement form.
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); r = l.gsub("l", "l" => "L"); [r.bytes, r.encoding.to_s]"#,
        // 8-bit pattern and replacement in the receiver's own
        // encoding splice byte-faithfully.
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); e = "\xE9".dup.force_encoding("ISO-8859-1"); c = "\xC9".dup.force_encoding("ISO-8859-1"); r = l.gsub(e, c); [r.bytes, r.encoding.to_s]"#,
        // Incompatible String pattern → CompatibilityError.
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); begin; "héllo".gsub(l, "x"); :no; rescue Encoding::CompatibilityError; :ce; end"#,
        // BINARY receivers.
        r#"b = "\xff\xfeAB".b; r = b.gsub("A", "a"); [r.bytes, r.encoding.to_s]"#,
        r#"b = "\xff\xfeAB".b; r = b.sub(/A/, "a"); [r.bytes, r.encoding.to_s]"#,
        // In-place variants.
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); l.gsub!("l", "L"); [l.bytes, l.encoding.to_s]"#,
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); [l.sub!("z", "Z"), l.bytes]"#,
    ]);
}

#[test]
fn byte_encoding_match_ops() {
    run_tests(&[
        // Matching/searching on 8-bit receivers: char offsets are
        // byte offsets for single-byte encodings.
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); [l.index("l"), l.index(/l/), l =~ /l/, l.match?(/l/), l.include?("l")]"#,
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); l.match(/l+/)[0]"#,
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); l.scan(/l/).map { |x| [x.bytes, x.encoding.to_s] }"#,
        // Scan whose match includes the 8-bit byte decodes back.
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); l.scan(/h./).map { |x| [x.bytes, x.encoding.to_s] }"#,
        // String#[] with an 8-bit needle in the same encoding.
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); n = "\xE9l".dup.force_encoding("ISO-8859-1"); r = l[n]; [r.bytes, r.encoding.to_s]"#,
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); r = l[/[el]+o/]; [r.bytes, r.encoding.to_s]"#,
        // split: string separator, regex separator, and limit.
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); l.split("l").map { |x| [x.bytes, x.encoding.to_s] }"#,
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); l.split(/l/).map { |x| [x.bytes, x.encoding.to_s] }"#,
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); l.split("l", 2).map { |x| x.bytes }"#,
        // lines on an 8-bit receiver.
        r#"l = "a\xE9\nb\xC9\n".dup.force_encoding("ISO-8859-1"); l.lines.map { |x| [x.bytes, x.encoding.to_s] }"#,
        r#"l = "a\xE9\nb\xC9\n".dup.force_encoding("ISO-8859-1"); l.lines(chomp: true).map { |x| x.bytes }"#,
    ]);
}

#[test]
fn byte_encoding_case_and_sets() {
    run_tests(&[
        // ISO-8859-1 case mapping covers the Latin-1 letter range.
        r#"l = "h\xE9llo \xC9\xF7\xFF".dup.force_encoding("ISO-8859-1"); [l.upcase.bytes, l.downcase.bytes, l.capitalize.bytes, l.swapcase.bytes]"#,
        // BINARY maps ASCII letters only.
        r#"b = "a\xE9Z".b; [b.upcase.bytes, b.downcase.bytes, b.swapcase.bytes]"#,
        // In-place variant returns nil when unchanged.
        r#"l = "\xE9".dup.force_encoding("ISO-8859-1"); [l.downcase!, l.upcase!, l.bytes]"#,
        // tr / tr_s / delete / squeeze / count with 8-bit sets.
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); e = "\xE9".dup.force_encoding("ISO-8859-1"); r = l.tr(e, "e"); [r.bytes, r.encoding.to_s]"#,
        r#"l = "h\xE9\xE9llo".dup.force_encoding("ISO-8859-1"); e = "\xE9".dup.force_encoding("ISO-8859-1"); r = l.tr_s(e, "e"); [r.bytes, r.encoding.to_s]"#,
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); e = "\xE9".dup.force_encoding("ISO-8859-1"); [l.delete(e).bytes, l.count(e), l.squeeze.bytes]"#,
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); l2 = l.dup; l2.tr!("\xE9".dup.force_encoding("ISO-8859-1"), "e"); l2.bytes"#,
        // strip family on an 8-bit receiver keeps bytes/encoding.
        r#"l = "  h\xE9llo \t".dup.force_encoding("ISO-8859-1"); [l.strip.bytes, l.lstrip.bytes, l.rstrip.bytes, l.strip.encoding.to_s]"#,
        r#"l = "  h\xE9llo ".dup.force_encoding("ISO-8859-1"); l.strip!; l.bytes"#,
    ]);
}

#[test]
fn broken_utf8_strip_errors() {
    run_tests(&[
        // CRuby: lstrip decodes the first non-space codepoint →
        // ArgumentError when it is invalid; rstrip refuses any
        // broken receiver with Encoding::CompatibilityError.
        r#"s = "\xDFabc".dup.force_encoding("UTF-8"); begin; s.lstrip!; :no; rescue ArgumentError => e; e.message; end"#,
        r#"s = "   \xDFabc".dup.force_encoding("UTF-8"); begin; s.lstrip; :no; rescue ArgumentError => e; e.message; end"#,
        r#"s = "abc\xDF".dup.force_encoding("UTF-8"); begin; s.rstrip!; :no; rescue Encoding::CompatibilityError => e; e.message; end"#,
        r#"s = "abc\xDF   ".dup.force_encoding("UTF-8"); begin; s.rstrip; :no; rescue Encoding::CompatibilityError => e; e.message; end"#,
        r#"s = "abc\xDF".dup.force_encoding("UTF-8"); begin; s.strip; :no; rescue Encoding::CompatibilityError => e; e.message; end"#,
        // A valid-first-char broken string lstrips fine.
        r#"s = " abc\xDF".dup.force_encoding("UTF-8"); s.lstrip.bytes"#,
    ]);
}

#[test]
fn byte_encoding_succ_format_misc() {
    run_tests(&[
        // Byte-carry succ for non-alphanumeric byte strings.
        r#"["\xFF".b.succ.bytes, "\xFF\xFF".b.succ.bytes, "\xFE".b.succ.bytes]"#,
        r#"s = "\xFF".b; s.succ!; s.bytes"#,
        // Alnum ripple still wins when present.
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); [l.succ.bytes, l.succ.encoding.to_s]"#,
        // %s formatting keeps 8-bit argument bytes and negotiates
        // the result encoding.
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); r = "%s" % l; [r.bytes, r.encoding.to_s]"#,
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); r = "x %s y" % [l]; [r.bytes, r.encoding.to_s]"#,
        r#"b = "\xff".b; r = "%s" % b; [r.bytes, r.encoding.to_s]"#,
        // 8-bit format string.
        r#"f = "\xE9=%d".dup.force_encoding("ISO-8859-1"); r = f % 3; [r.bytes, r.encoding.to_s]"#,
        // hex / oct parse the ASCII prefix of non-UTF-8 receivers.
        r#"["ff\xE9".b.hex, "17\xE9".b.oct, "0x2a".b.hex]"#,
        // dump keeps the receiver's encoding on ASCII-compatible
        // receivers.
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); [l.dump, l.dump.encoding.to_s]"#,
        r#"b = "\xff".b; [b.dump, b.dump.encoding.to_s]"#,
    ]);
}

#[test]
fn cgi_escape_html_byte_scan() {
    // `CGI.escapeHTML` of CRuby's `cgi/escape.so` (monoruby_capi/ext/cgi)
    // for ASCII-compatible encodings.
    run_tests(&[
        r#"require "cgi"; CGI.escapeHTML(%q{<a href="x">Tom & Jerry's</a>})"#,
        // A copy even when nothing needs escaping: new object, unfrozen,
        // same encoding; a frozen input gives an unfrozen result.
        r#"require "cgi"; s = "abc"; e = CGI.escapeHTML(s); [e, e.equal?(s), e.frozen?, e.encoding.to_s]"#,
        r#"require "cgi"; f = "a<b".freeze; e = CGI.escapeHTML(f); [e, e.frozen?, f]"#,
        r#"require "cgi"; e = CGI.escapeHTML(""); [e, e.frozen?, e.encoding.to_s]"#,
        // Bytes outside the five pass through in every ASCII-compatible
        // encoding: binary, UTF-8 multibyte, invalid UTF-8, Shift_JIS.
        r#"require "cgi"; e = CGI.escapeHTML("<a>\xFF".b); [e.bytes, e.encoding.to_s]"#,
        r#"require "cgi"; e = CGI.escapeHTML("<\u00e9>"); [e, e.encoding.to_s, e.valid_encoding?]"#,
        r#"require "cgi"; e = CGI.escapeHTML("<\xff>".dup.force_encoding("UTF-8")); [e.bytes, e.valid_encoding?]"#,
        r#"require "cgi"; e = CGI.escapeHTML("<\x82\xa0>".dup.force_encoding("Shift_JIS")); [e.bytes, e.encoding.to_s]"#,
        r#"require "cgi"; CGI.escapeHTML("<a>".encode("US-ASCII")).encoding.to_s"#,
        // The aliases and the type check.
        r#"require "cgi"; [CGI.escape_html("<"), CGI.h("&")]"#,
        r#"require "cgi"; [(CGI.escapeHTML(:sym) rescue $!.class), (CGI.escapeHTML(nil) rescue $!.class)]"#,
    ]);
}

#[test]
fn conversions_check_the_receivers_encoding() {
    // `to_c` and `to_f`/`to_i` share CRuby's ASCII-incompatible guard;
    // `to_sym` refuses bytes that are broken in their own encoding.
    run_tests(&[
        r#"("abc".encode("UTF-16LE").to_c rescue [$!.class, $!.message])"#,
        r#"("\xE3\x81".dup.force_encoding("UTF-8").to_sym rescue [$!.class, $!.message])"#,
        r#"("\xE3\x81".b.to_sym.encoding.to_s rescue [$!.class, $!.message])"#,
        r#"["a".to_c.to_s, "1+2i".to_c.to_s, "abc".to_sym]"#,
    ]);
}

#[test]
fn unicode_normalize_rejects_other_encodings() {
    // Only the Unicode encodings (plus US-ASCII) normalize; the result
    // keeps the receiver's encoding.
    run_tests(&[
        r#"("abc".encode("ISO-8859-1").unicode_normalize rescue [$!.class, $!.message])"#,
        r#"("abc".encode("ISO-8859-1").unicode_normalized? rescue [$!.class, $!.message])"#,
        r#"("abc".b.dup.unicode_normalize! rescue [$!.class, $!.message])"#,
        r#"s = "h\u00e9llo"; [s.unicode_normalize(:nfd).bytes, s.unicode_normalize(:nfd).encoding.to_s]"#,
        r#"["abc".encode("US-ASCII").unicode_normalize.encoding.to_s, "abc".unicode_normalized?]"#,
    ]);
}

#[test]
fn undump_keeps_the_receivers_encoding() {
    // Without a `.force_encoding(...)` suffix the dumped text carries no
    // encoding of its own, so `undump` keeps the receiver's.
    run_tests(&[
        r#"l = "h\xE9llo".dup.force_encoding("ISO-8859-1"); u = l.dump.undump; [u.bytes, u.encoding.to_s, u == l]"#,
        r#"b = "\xff".b; u = b.dump.undump; [u.bytes, u.encoding.to_s]"#,
        r#"u = "\u00e9".dump.undump; [u, u.encoding.to_s]"#,
    ]);
}

#[test]
fn slice_bang_walks_bytes_when_the_receiver_is_broken() {
    // A receiver that is invalid for its own encoding has no characters
    // to count, so CRuby falls back to single bytes instead of raising.
    run_tests(&[
        r#"s = "a\xffb".dup.force_encoding("UTF-8"); [s.slice!(1).bytes, s.bytes]"#,
        r#"s = "a\xffb".dup.force_encoding("UTF-8"); [s.slice!(1..2).bytes, s.bytes]"#,
        r#"s = "a\xffb".b; [s.slice!(1).bytes, s.bytes]"#,
    ]);
}

#[test]
fn string_add_hot_backtrace() {
    run_test_once(
        r#"
        def combine(a, b) = a + b
        def loop_cat(a, b)
          i = 0
          while i < 600
            combine(a, i < 599 ? b : "\xff".b)
            i += 1
          end
        rescue Encoding::CompatibilityError => e
          e.backtrace.take(2).map { |line| line.split("in ").last }
        end
        loop_cat("あ", "い")
        "#,
    );
}

#[test]
fn string_add_hot_argument_types() {
    run_test_once(
        r#"
        class Piece < String
          def to_str = raise("unexpected conversion")
          def marker = :piece
        end
        class Convert
          def to_str = "c"
        end
        def combine(a, b) = a + b
        def explicit(a) = a.+("b")
        piece = Piece.new("b")
        pieces = ["b", piece]
        500.times { |i| combine("a", pieces[i & 1]); explicit("a") }
        args = ["b", piece, Convert.new]
        ok = true
        600.times do |i|
          value = combine("a", args[i % 3])
          ok &&= value == (i % 3 == 2 ? "ac" : "ab") && value.class == String
        end
        [ok, piece.marker, explicit("a")]
        "#,
    );
}

#[test]
fn string_add_hot_late_subclass() {
    // The site is compiled having seen String arguments only (a class
    // guard); a subclass then misses that guard, and the recompiled site
    // has to take it and String alike, and still convert what is neither.
    run_test_once(
        r#"
        class Piece < String
          def to_str = raise("unexpected conversion")
        end
        class Convert
          def to_str = "c"
        end
        def combine(a, b) = a + b
        def drive(a, b, n)
          i = 0
          while i < n
            x = combine(a, b)
            i += 1
          end
          x
        end
        res = [drive("a", "b", 600)]
        piece = Piece.new("p")
        res << drive("a", piece, 600) << drive("a", "b", 600)
        res << drive("a", Convert.new, 600) << drive("a", piece, 600)
        res << (drive("a", :sym, 3) rescue $!.class)
        res << res.map(&:class) << piece.class
        "#,
    );
}

#[test]
fn string_add_hot_dispatch() {
    run_test_once(
        r#"
        def combine(a, b) = a + b
        a = String.new("abc")
        500.times { combine(a, "def") }
        class Conversion
          def initialize(s) = @s = s
          def to_str
            @s << "!"
            GC.start
            "xyz"
          end
        end
        converted = combine(a, Conversion.new(a))
        invalid = begin
          combine(a, 1)
        rescue TypeError
          :type_error
        end
        class Child < String; end
        child = combine(Child.new(a), "b")
        class String
          alias old_add +
          def +(other) = :changed
        end
        [converted, invalid, child.class.name, child, combine(a, "b"), a.old_add("b")]
        "#,
    );
}

#[test]
fn string_add_hot_encoding_error() {
    run_test_once(
        r#"
        def combine(a, b) = a + b
        a = "あ".freeze
        500.times { combine(a, "い") }
        bad = begin
          combine(a, "\xff".b)
          :missed
        rescue Encoding::CompatibilityError
          :incompatible
        end
        [bad, combine(a, "う"), a]
        "#,
    );
}

#[test]
fn string_uminus_hot_identity() {
    run_test_once(
        r#"
        def neg(s) = -s
        def intern(s) = s.dedup
        canonical = -String.new("hot-identity")
        plain = String.new(canonical).freeze
        mutable = canonical.dup
        strings = [canonical, plain, mutable, canonical.clone]
        ok = !plain.equal?(canonical)
        sum = 0.0
        600.times do |i|
          s = strings[i % 4]
          ok &&= neg(s).equal?(canonical) && intern(s).equal?(canonical)
          sum += 0.5
        end
        mutable << "!"
        special = String.new(canonical)
        special.instance_variable_set(:@x, 1)
        special.freeze
        [ok, sum, neg(mutable), mutable.frozen?, neg(special).equal?(special)]
        "#,
    );
}

#[test]
fn string_uminus_hot_dispatch() {
    run_test_once(
        r#"
        def neg(x) = -x
        s = -String.new("hot-dispatch")
        xs = [s, 7]
        ok = true
        600.times do |i|
          ok &&= neg(xs[i % 2]).equal?(i.even? ? s : -7)
        end
        class ChildString < String; end
        child = ChildString.new(s)
        copy = neg(child)
        class String
          def -@ = :changed
        end
        [ok, copy.class.name, copy.frozen?, copy.equal?(child), neg(s), s.dedup.equal?(s)]
        "#,
    );
}

#[test]
fn uminus_deduplicates_through_the_fstring_table() {
    // `-str` interns a String by its content alone: the instance
    // variables and the singleton class of an unfrozen receiver are left
    // behind (#3064), and a frozen one that has either answers itself. A
    // subclass instance gets a fresh frozen copy.
    run_tests(&[
        r#"x = -"hello".dup; y = -"hello".dup; [x.frozen?, x.equal?(y), x]"#,
        r#"f = "w".freeze; (-f).equal?(f)"#,
        r#"["hi".dedup.frozen?, "hi".dedup == "hi"]"#,
        r#"iv = "z".dup; iv.instance_variable_set(:@a, 1); c = -iv; [c.frozen?, c.instance_variables, c.equal?(iv), c]"#,
        r#"iv = "z-iv".dup; iv.instance_variable_set(:@a, 1); c = -iv; [c.equal?(-"z-iv".dup), iv.dedup.equal?(c), iv.instance_variables]"#,
        r#"iv = "z-iv".dup; iv.instance_variable_set(:@a, 1); iv.freeze; [(-iv).equal?(iv), (-iv).equal?(-"z-iv".dup)]"#,
        r#"s = "z-sing".dup; def s.q = 1; c = -s; [c.equal?(-"z-sing".dup), c.singleton_methods, (c.singleton_class rescue $!.class.to_s)]"#,
        r#"s = "z-sing".dup; def s.q = 1; s.freeze; [(-s).equal?(s), (-s).q]"#,
        r#"class MyStrW < String; end; s = MyStrW.new("z-sing"); def s.q = 1; c = -s; [c.class.to_s, c.singleton_methods, c.frozen?, c.equal?(-"z-sing".dup)]"#,
        r#"class MyStrU < String; end; m = MyStrU.new("q"); n = -m; [n.class.to_s, n.frozen?, n.equal?(m), n]"#,
        r#"class MyStrV < String; end; m = MyStrV.new("q").freeze; (-m).equal?(m)"#,
        r#"e = -"".dup; [e.frozen?, e.encoding.to_s]"#,
        r#"b = -"\xff".b; [b.frozen?, b.encoding.to_s, b.bytes]"#,
        // A frozen, bare receiver without an fstring becomes it, not a
        // copy (`rb_fstring` registers it), and equal strings then
        // resolve to it. Each run needs a name never interned before.
        r#"k = "pool-self-#{$uminus_seq = ($uminus_seq || 0) + 1}"; a = k.dup.freeze; [(-a).equal?(a), (-a.dup).equal?(a), (-k.dup).equal?(a)]"#,
        r#"k = "mut-#{$uminus_seq = ($uminus_seq || 0) + 1}"; f = k.dup; g = -f; f << "!"; [g == k, f == k + "!", g.frozen?, f.frozen?, (-k.dup).equal?(g)]"#,
        r#"k = "enc-#{$uminus_seq = ($uminus_seq || 0) + 1}"; x = k.dup.force_encoding("ASCII-8BIT").freeze; y = k.dup.freeze; [(-x).equal?(x), (-y).equal?(y), (-x).equal?(-y)]"#,
    ]);
}

#[test]
fn string_index_converts_scalar_arguments_in_the_methods_order() {
    // The order of the two C arguments in CRuby's [] and []= depends on
    // its compiler. Pin the GCC behavior without consulting a host oracle.
    run_test_no_result_check(
        r#"
        calls = []
        start = Object.new
        length = Object.new
        start.define_singleton_method(:to_int) { calls << :start; 0 }
        length.define_singleton_method(:to_int) { calls << :length; 1 }
        [:[], :slice, :[]=, :slice!, :byteslice].each do |name|
          args = [start, length]
          args << "x" if name == :[]=
          calls.clear
          "abc".dup.send(name, *args)
          first = [:slice!, :byteslice].include?(name)
          raise unless calls == (first ? [:start, :length] : [:length, :start])
          calls.clear
          args[1] = nil
          begin
            "abc".dup.send(name, *args)
            raise "expected TypeError"
          rescue TypeError
            raise unless calls == (first ? [:start] : [])
          end
        end
        "#,
    );
}

#[test]
fn string_index_selects_the_argument_form_before_conversion() {
    run_test_once(
        r#"
        class SpanIndex
          def begin = 1
          def end = -1
          def exclude_end? = true
          def to_int = 0
        end
        class StringIndex < String
          def to_int = 2
        end
        span = SpanIndex.new
        key = StringIndex.new("é")
        s = +"aébc"
        r = [s[span], s.slice(span), s[span, 1], s[key], s[key, 1]]
        s[key, 1] = "X"
        r + [s.dup, s.slice!(key, 1), s]
        "#,
    );
}

#[test]
fn string_index_checks_the_capture_only_after_a_match() {
    run_test_once(
        r#"
        def attempt
          yield
        rescue => e
          [e.class, e.message]
        end
        s = +"abc"
        [:unknown, "x\0", nil, 2**40, -(2**40), -2, -1, :b].map do |key|
          [/x/, /(?<b>b)/].map do |pat|
            [
              attempt { s[pat, key] },
              attempt { s.dup.slice!(pat, key) },
              attempt { s.dup.send(:[]=, pat, key, "X") },
              $&
            ]
          end
        end
        "#,
    );
}

#[test]
fn string_index_captures_survive_conversion_callbacks() {
    run_test_once(
        r#"
        class CaptureIndex
          def initialize(s) = @s = s
          def to_int
            @s.replace("XYZ")
            GC.start
            1
          end
        end
        [:[], :slice!, :[]=].map do |method|
          s = +"abc"
          key = CaptureIndex.new(s)
          args = method == :[]= ? ["!"] : []
          miss = (s.send(method, /(x)/, key, *args) rescue $!.class)
          before = s.dup
          found = s.send(method, /(b)/, key, *args)
          [miss, before, found, s, $&]
        end
        "#,
    );
}

#[test]
fn string_index_resolves_the_selection_before_replacement_encoding() {
    run_test_once(
        r#"
        def attempt
          yield
        rescue => e
          e.class
        end
        s = +"éa"
        bad = "\xff".b
        replacement = Object.new
        replacement.define_singleton_method(:to_str) { s.replace("abc"); "X" }
        [
          attempt { s[/x/] = bad },
          attempt { s["x"] = bad },
          attempt { s[0, -1] = bad },
          attempt { s[0] = bad },
          s.send(:[]=, "a", replacement).equal?(replacement),
          s
        ]
        "#,
    );
}

#[test]
fn string_range_protocol_precedes_integer_conversion() {
    run_test_once(
        r#"
        class Span
          def initialize(first) = @first = first
          def begin = @first
          def end = -1
          def exclude_end? = true
          def to_int = 0
          def inspect = "span"
        end
        span = Span.new(1)
        bad = Span.new(5)
        s = +"aébz"
        s[span] = "X"
        text = +"aébz"
        bytes = "a\xffbz".b
        err = ((s[bad] = "Y") rescue [$!.class, $!.message])
        [s, err, text.slice!(span), text.slice!(bad), text, bytes.slice!(span).bytes, bytes.bytes]
        "#,
    );
}

#[test]
fn index_assign_resolves_range_before_replacement() {
    run_test_once(
        r#"
        def attempt = (yield rescue [$!.class, $!.message])
        s = +"abc"
        replacement = Object.new
        replacement.define_singleton_method(:to_str) { s.replace("abcdef"); "X" }
        extra = attempt { s[0..1, 1] = "X" }
        bad = attempt { s[4.5...8.5] = replacement }
        before = s.dup
        s[-2..] = replacement
        [extra, bad, before, s]
        "#,
    );
}

#[test]
fn slice_bang_range_folds_negative_bounds_first() {
    // `rb_range_beg_len` order: a negative bound folds against the
    // length before `exclude_end` trims one off. Doing it the other
    // way made `s.slice!(0...0)` wrap its end to the last character.
    run_tests(&[
        r#"a = "hello".dup; r = []; r << a.slice!(1..3) << a << a.slice!(0..0) << a << a.slice!(0...0) << a"#,
        r#"["hello".dup.slice!(-3..-9), "hello".dup.slice!(2...0), "hello".dup.slice!(5..5)]"#,
        r#"["hello".dup.slice!(6..6), "hello".dup.slice!(-9..-8)]"#,
        r#"[("hello".dup.slice!(1..)), ("hello".dup.slice!(..2)), ("hello".dup.slice!(..-2))]"#,
        r#"s = "a\xffb".dup.force_encoding("UTF-8"); [s.slice!(0...0).bytes, s.bytes]"#,
        r#"s = "a\xffb".dup.force_encoding("UTF-8"); [s.slice!(-3..-9).bytes, s.bytes]"#,
    ]);
}

#[test]
fn ord_validates_only_the_first_character() {
    // `rb_enc_codepoint_len` decodes the first character alone: a
    // later broken byte is somebody else's problem, and bytes that
    // are fine as UTF-8 are still broken when tagged US-ASCII.
    run_tests(&[
        r#"("\u00a9".dup.force_encoding("US-ASCII").ord rescue [$!.class, $!.message])"#,
        r#""a\xff".dup.force_encoding("UTF-8").ord"#,
        r#"("\xff a".dup.force_encoding("UTF-8").ord rescue [$!.class, $!.message])"#,
        r#"("\xE3\x81".dup.force_encoding("UTF-8").ord rescue [$!.class, $!.message])"#,
        r#"["\u3042".ord, "a".ord, "\xff".b.ord, "A".encode("US-ASCII").ord]"#,
        r#"("".ord rescue [$!.class, $!.message])"#,
        r#"["\n".encode("UTF-16LE").ord, "\n".encode("UTF-32BE").ord]"#,
    ]);
}

#[test]
fn unpack_cstring_star_consumes_its_terminator() {
    // 'Z*' stops at the first NUL and eats it, so the next 'Z*'
    // resumes after the terminator instead of at the buffer end.
    run_tests(&[
        r#""a\x00\x00 b \x00c".unpack('Z*Z*Z*Z*')"#,
        r#""a\x00 \x00b c".unpack('Z*Z*')"#,
        r#"["abc".unpack('Z*'), "abc\x00".unpack('Z*Z*'), "abc".unpack('Z')]"#,
        r#"["hello\x00world".unpack('Z*a*'), "a\x00 \x00b c".unpack('Z2Z2')]"#,
    ]);
}

#[test]
fn unpack_pointer_directives_resolve_associated_strings() {
    // `pack('p'/'P')` writes the address of the packed String's own
    // bytes and records the String on the result; `unpack` resolves
    // the address against that record instead of dereferencing it —
    // so a string that was never packed (or one whose pointer bytes
    // were tampered with) raises, where reading the address would
    // have handed back arbitrary memory or crashed.
    run_test(
        r##"
            s = "hello"
            packed = [s].pack("P")
            r = []
            r << packed.unpack("P5")
            r << packed.unpack("P5")[0].equal?(s)
            r << packed.dup.unpack("P5")
            r << packed.unpack("P1")
            r << packed.unpack("P1")[0].encoding.to_s
            r << packed.unpack("P10")[0].equal?(s)
            r << packed.unpack("P0")
            # The record lives in an internal slot, so it stays hidden.
            r << packed.instance_variables
            q = [s].pack("p")
            r << q.unpack("p")[0].equal?(s)
            r << [nil].pack("p").unpack("p")
            r << [nil].pack("P").unpack("P5")
            r << [s, "x"].pack("pp").unpack("p2")
            # `to_sym.to_s` drops the record; `dup` keeps it.
            r << (begin; packed.to_sym.to_s.unpack("P5"); rescue => e; [e.class, e.message]; end)
            r << (begin; "aaaaaaaa".unpack("P3"); rescue => e; [e.class, e.message]; end)
            m = packed.dup
            m.setbyte(0, m.getbyte(0) ^ 0xff)
            r << (begin; m.unpack("P5"); rescue => e; [e.class, e.message]; end)
            buf = +""
            [s].pack("P", buffer: buf)
            r << buf.unpack("P5")
            r
            "##,
    );
}

#[test]
fn tr_set_rejects_a_broken_argument() {
    // CRuby's `tr_trans` walks the set with the encoding's decoder
    // and reports a broken set as an ArgumentError, where a bare
    // `to_str` would raise the generic "invalid byte sequence: ...".
    run_tests(&[
        r#"r = "\x00 - \xff".dup.force_encoding("UTF-8"); ("hello".delete(r) rescue [$!.class, $!.message])"#,
        r#"r = "\x00 - \xff".dup.force_encoding("UTF-8"); ("hello".tr(r, "x") rescue [$!.class, $!.message])"#,
        r#"r = "\x00 - \xff".dup.force_encoding("UTF-8"); ("hello".count(r) rescue [$!.class, $!.message])"#,
        r#"r = "\x00 - \xff".dup.force_encoding("UTF-8"); ("hello".squeeze(r) rescue [$!.class, $!.message])"#,
        // A BINARY set is never broken, and the ordinary sets still work.
        r#"["hello".delete("\xff".b), "hello".delete("l"), "hello".tr("el", "ip"), "hello".count("lo")]"#,
    ]);
}

/// `sub!` runs `str_mod_check` after the yield and raises on any
/// change to the receiver (ruby/ruby#20626); `sub` works from a copy
/// taken before it and never raises. Expectations from CRuby 4.0.9
/// with that change applied.
#[test]
fn sub_with_a_block_that_mutates_the_receiver() {
    run_test_following_20626(
        r##"
[
(s = "hello".dup; (s.sub!(/l/) { s << "x"; "y" } rescue [$!.class, $!.message])),
(s = "hello".dup; [s.sub(/l/) { s << "x"; "y" }, s]),
(s = "hello".dup; [s.sub(//) { s[0] = "x"; "" }, s]),
(s = "hello".dup; [(s.sub!(//) { s[0] = "x"; "" } rescue [$!.class, $!.message]), s]),
(s = "hello".dup; (s.gsub(/l/) { s << "x"; "y" } rescue [$!.class, $!.message])),
(["hello".sub(/l/) { |m| m.upcase }, "hello".dup.sub!(/l+/) { "_" }, "hello".sub(/z/) { "!" }])
]
            "##,
        r#"[[RuntimeError, "string modified"], ["heylo", "hellox"], ["hello", "xello"], [[RuntimeError, "string modified"], "xello"], [RuntimeError, "string modified"], ["heLlo", "he_o", "hello"]]"#,
    );
}

#[test]
fn byteslice_and_bytesplice_share_range_resolution() {
    run_test_once(
        r#"
        class ByteRange
          def begin = 1
          def end = nil
          def exclude_end? = true
          def to_int = 0
        end
        r = ByteRange.new
        s = +"abc"
        [
          s.byteslice(r), s.byteslice(r, 1), s.byteslice(3), s.byteslice(3..),
          s.dup.bytesplice(1.., "XYZ", ..1),
          s.dup.bytesplice(..1, "XYZ", 1..),
          s.dup.bytesplice(r, "XYZ", r),
          s.bytesplice(0..1, s, 1..)
        ]
        "#,
    );
}

#[test]
fn bytesplice_coerces_both_spans_before_checking_offsets() {
    run_test_once(
        r#"
        log = []
        number = ->(n) {
          obj = Object.new
          obj.define_singleton_method(:to_int) { log << n; GC.start; n }
          obj
        }
        str = Object.new
        str.define_singleton_method(:to_str) { log << :str; "xyz".dup }
        s = +"abc"
        a = (s.bytesplice(7, number.call(-1), str, number.call(2), number.call(0)) rescue $!.message)
        b = s.bytesplice(1, 1, str, number.call(1), number.call(2))
        c = ("é".dup.bytesplice(1, 0, str, 0, -1) rescue $!.message)
        [a, b, c, log]
        "#,
    );
}

#[test]
fn bytesplice_rereads_mutated_strings_and_uses_the_full_source_encoding() {
    run_test_once(
        r#"
        target = +"abc"
        source = +"xyz"
        str = Object.new
        str.define_singleton_method(:to_str) { target.clear; source }
        offset = Object.new
        offset.define_singleton_method(:to_int) { source.replace("new"); GC.start; 1 }
        [
          (target.bytesplice(2, 1, str) rescue $!.message),
          target.bytesplice(0, 0, source, offset, 2),
          "a".b.bytesplice(0, 0, "éx", 2, 0).encoding.name,
          ("é".dup.bytesplice(0, 0, "éx".b, 2, 1) rescue $!.class)
        ]
        "#,
    );
}

#[test]
fn bytesplice_checks_the_sources_boundaries_even_when_empty() {
    // An empty source span still has a position, and CRuby checks
    // *that* against the source's character boundaries.
    run_tests(&[
        r#"("\u3053\u3093\u306B".dup.bytesplice(3, 3, "\u3053\u3093\u306B", 1, 0) rescue [$!.class, $!.message])"#,
        r#"("\u3053\u3093\u306B".dup.bytesplice(3, 3, "\u3053\u3093\u306B", 0, 1) rescue [$!.class, $!.message])"#,
        r#"("\u3053\u3093\u306B".dup.bytesplice(3, 3, "\u3053\u3093\u306B", 0, 2) rescue [$!.class, $!.message])"#,
        r#"("\u3053\u3093\u306B".dup.bytesplice(3..5, "\u3053\u3093\u306B", 1...1) rescue [$!.class, $!.message])"#,
        r#"("\u3053\u3093\u306B".dup.bytesplice(3, 3, "\u3053\u3093\u306B", -16, 0) rescue [$!.class, $!.message])"#,
        // A boundary-aligned empty span, and the ASCII forms, still splice.
        r#"["\u3053\u3093\u306B".dup.bytesplice(3, 3, "\u3053\u3093\u306B", 0, 0).bytes, "abcde".dup.bytesplice(1, 2, "xyz", 1, 0)]"#,
        r#"["abcde".dup.bytesplice(1, 2, "xyz", 1, 2), "abcde".dup.bytesplice(1..2, "xyz", 1..1)]"#,
    ]);
}

#[test]
fn gsub_restores_its_own_backref_after_the_block() {
    // `str_gsub` sets `$~` to *its* last match once the walk is
    // over, so a block that matched something of its own does not
    // leave that behind as the caller's backref. `sub` does not do
    // this — CRuby leaves the block's match in place there.
    run_tests(&[
        r#"old = nil; "hello".gsub(/l/) { old = $~; "ok".match(/./); "x" }; [$~[0], $~.string, old[0]]"#,
        r#""hello".sub(/e/) { "ok".match(/./); "x" }; [$~[0], $~.string]"#,
        r#""hello".gsub(/z/) { "x" }; $~"#,
        r#""hello".gsub(/l/) { "x" }; [$~[0], $~.begin(0)]"#,
        r#""hello".gsub(/(l)(o)/) { "x" }; [$~[0], $~[1], $~[2]]"#,
    ]);
}

#[test]
fn utf16_and_utf32_validity_follows_the_surrogate_rules() {
    // A lone surrogate half is broken in UTF-16, and a UTF-32 unit
    // must be a scalar value; `scrub` replaces each ill-formed
    // coding unit.
    run_tests(&[
        r#"u = ("abc".encode("UTF-16LE").bytes + [0x00, 0xD8]).pack("c*").dup.force_encoding("UTF-16LE"); [u.valid_encoding?, u.scrub("*".encode("UTF-16LE")).bytes]"#,
        r#"l = [0x00, 0xDC].pack("c*").dup.force_encoding("UTF-16LE"); [l.valid_encoding?, l.scrub("*".encode("UTF-16LE")).bytes]"#,
        r#"["ab".encode("UTF-16LE").valid_encoding?, "\u{1F600}".encode("UTF-16LE").valid_encoding?, "\u{1F600}".encode("UTF-16BE").valid_encoding?]"#,
        r#"b = [0x00, 0x00, 0x11, 0x00].pack("c*").dup.force_encoding("UTF-32LE"); [b.valid_encoding?, b.scrub("*".encode("UTF-32LE")).bytes]"#,
        r#"["\u{1F600}".encode("UTF-32LE").valid_encoding?, "\u{1F600}".encode("UTF-32BE").valid_encoding?]"#,
        // An odd tail is still broken, and scrubbing it costs one
        // replacement.
        r#"o = [0x61, 0x00, 0x62].pack("c*").dup.force_encoding("UTF-16LE"); [o.valid_encoding?, o.scrub("*".encode("UTF-16LE")).bytes]"#,
        // The round trips still work.
        r#"["\u{1F600}".encode("UTF-16LE").encode("UTF-8"), "abc".encode("UTF-16LE").length]"#,
    ]);
}

#[test]
fn partition_with_a_regexp_sets_the_callers_backref() {
    // `rb_str_partition` is C, so the `$~` its search sets lands on
    // the caller's frame; the Regexp arm is native for that reason.
    // The String arm touches no backref, in CRuby or here.
    run_tests(&[
        r#"a = "hello!".partition(/l./); [a, $~[0], $~.string]"#,
        r#"b = "hello!".rpartition(/l./); [b, $~[0], $~.begin(0)]"#,
        r#""hello".partition(/(l)(l)/); [$~[0], $~[1], $~[2]]"#,
        r#"["hello".partition(/z/), "hello".rpartition(/z/), ("hello".partition(/z/); $~)]"#,
        r#"["hello!".partition("l"), "hello!".rpartition("l"), "hello".partition(//), "hello".rpartition(//)]"#,
        r#"["aaa".rpartition(/a*/), "".partition(/x/), "hello".rpartition(/l/)]"#,
        // `to_str` is honoured; anything else is CRuby's
        // `get_pat_quoted` TypeError, naming the Regexp it wanted.
        r#"class SepP; def to_str; "l"; end; end; ["hello".partition(SepP.new), "hello".rpartition(SepP.new)]"#,
        r#"[("hello".partition(1) rescue [$!.class, $!.message]), ("hello".rpartition(:s) rescue [$!.class, $!.message]), ("hello".partition(nil) rescue [$!.class, $!.message])]"#,
        // Encodings survive both arms.
        r#""abc".partition(/b/).map { |s| s.encoding.to_s }"#,
        r#""a\u3042b\u3044cb".encode("EUC-JP").rpartition("b").map { |x| x.encode("UTF-8") }"#,
        r#""\u3042\u3044\u3046".partition(/\u3044/)"#,
        r#""hello".partition(/l/).map { |s| s.class.to_s }"#,
    ]);
}

#[test]
fn a_shift_jis_trail_byte_is_not_the_letter_it_looks_like() {
    // `"\x81A"` is one valid Shift_JIS character whose second byte
    // *is* the ASCII `A`, and `"\x82`"` one whose second byte is a
    // backquote. Every literal search has to step past them (#1458).
    run_test_once(
        r##"
            s = [0x81, 0x41, 0x82, 0x60].pack("C*").force_encoding("Shift_JIS")
            n = "A".dup.force_encoding("Shift_JIS")
            [s.valid_encoding?, s.length,
             s.include?(n), s.index(n), s.rindex(n),
             s.byteindex(n), s.byterindex(n),
             s.start_with?(n), s.end_with?("`".dup.force_encoding("Shift_JIS")),
             s.sub(n, "z").bytes, s.gsub(n, "z").bytes,
             s.scan(n), s.split(n).map(&:bytes),
             s.partition(n).map(&:bytes), s.rpartition(n).map(&:bytes),
             s[n], s.count(n), s.delete(n).bytes, s.tr(n, "z").bytes,
             s.chomp(n).bytes, s.delete_prefix(n).bytes, s.delete_suffix(n).bytes]
            "##,
    );
}

#[test]
fn a_literal_search_resumes_at_the_next_shift_jis_character() {
    // A trail byte that looks like the needle must not stop the
    // walk: the same needle a character later is still found.
    run_test_once(
        r##"
            s = [0x81, 0x41, 0x41, 0x81, 0x41].pack("C*").force_encoding("Shift_JIS")
            n = "A".dup.force_encoding("Shift_JIS")
            [s.index(n), s.rindex(n), s.byteindex(n), s.byterindex(n),
             s.include?(n), s.gsub(n, "z").bytes, s.sub(n, "z").bytes,
             s.scan(n).size, s.split(n).map(&:bytes),
             s.partition(n).map(&:bytes), s.rpartition(n).map(&:bytes)]
            "##,
    );
}

#[test]
fn byterindex_takes_its_clamped_start_unaligned() {
    // `rb_str_byterindex` clamps the start to `bytesize - needle
    // .bytesize` after the caller's offset has been checked, so
    // that start may sit inside a character and a match there is
    // taken as it stands — while every other candidate must start
    // on a character head.
    run_test_once(
        r##"
            def b(a) = a.pack("C*").dup.force_encoding("Shift_JIS")
            n = b([0x41])
            [b([0x81, 0x41]), b([0x41, 0x81, 0x41]), b([0x81, 0x41, 0x81, 0x41]),
             b([0x81, 0x41, 0x42, 0x81, 0x41]), b([0x81, 0x41, 0x41]),
             b([0x41, 0x81, 0x41, 0x42])].map do |s|
              [s.byterindex(n), (0..s.bytesize).map { |i| (s.byterindex(n, i) rescue :err) }]
            end
            "##,
    );
}

#[test]
fn a_broken_needle_never_matches() {
    // CRuby's `is_broken_string(sub)` check: the search gives up
    // before it starts, however well the bytes line up. The
    // prefix/suffix predicates deliberately do not share it.
    run_test_once(
        r##"
            def b(a, e) = a.pack("C*").dup.force_encoding(e)
            [[[0x81, 0x41], "Shift_JIS", [0x81], "Shift_JIS"],
             [[0xA1, 0xA1, 0x41], "EUC-JP", [0xA1], "EUC-JP"],
             [[0xE3, 0x81, 0x82], "UTF-8", [0x81, 0x82], "UTF-8"],
             [[0x41, 0xA1], "US-ASCII", [0xA1], "US-ASCII"],
             [[0x80, 0x41], "UTF-8", [0x80], "UTF-8"]].map do |sb, se, nb, ne|
              s = b(sb, se); n = b(nb, ne)
              [n.valid_encoding?, s.index(n), s.rindex(n), s.byteindex(n),
               s.byterindex(n), s.include?(n), s[n],
               s.start_with?(n), s.end_with?(n),
               s.partition(n).map(&:bytes), s.rpartition(n).map(&:bytes),
               s.chomp(n).bytes, s.delete_prefix(n).bytes, s.delete_suffix(n).bytes,
               (s.delete_suffix!(n) ? :changed : nil)]
            end
            "##,
    );
}

#[test]
fn a_broken_string_pattern_is_refused_as_a_regexp() {
    // `sub` / `gsub` / `scan` quote the pattern into a Regexp, so a
    // pattern broken in its own encoding raises there — and the
    // source is rendered as a Regexp source, not by `#inspect`.
    run_test_once(
        r##"
            def b(a, e) = a.pack("C*").dup.force_encoding(e)
            [[[0xE3, 0x81, 0x8C, 0xEA], "UTF-8"],
             [[0x7F, 0xE3], "UTF-8"],
             [[0x41, 0x81], "Shift_JIS"],
             [[0x82, 0xA0, 0x81], "Shift_JIS"],
             [[0xA1, 0xA1, 0xA1], "EUC-JP"],
             [[0xF0, 0x9F, 0x98, 0x80, 0xEA], "UTF-8"],
             [[0x00, 0x01, 0x81], "Shift_JIS"],
             [[0x2F, 0x81], "Shift_JIS"],
             [[0x0E, 0x1F, 0x81], "Shift_JIS"],
             [[0xE3, 0x81, 0x9E], "US-ASCII"]].map do |a, e|
              pat = b(a, e)
              [(("x".sub(pat, "z") rescue [$!.class.to_s, $!.message])),
               (("x".scan(pat) rescue [$!.class.to_s, $!.message]))]
            end
            "##,
    );
}

#[test]
fn a_broken_separator_stops_split_before_it_walks() {
    run_test_once(
        r##"
            def b(a, e) = a.pack("C*").dup.force_encoding(e)
            [[[0x81, 0x41], "Shift_JIS", [0x81], "Shift_JIS"],
             [[0x41, 0xA1], "US-ASCII", [0xA1], "US-ASCII"],
             [[0xE3, 0x81, 0x82], "UTF-8", [0x81], "UTF-8"]].map do |sb, se, nb, ne|
              (b(sb, se).split(b(nb, ne)) rescue [$!.class.to_s, $!.message])
            end
            "##,
    );
}

#[test]
fn split_drops_what_a_misaligned_separator_walked_past() {
    // CRuby's `rb_str_split_m` steps to the character head after a
    // hit that landed inside a character and carries on from there
    // without emitting a field; the trailing field starts at that
    // cursor, so the text before it survives only when a later
    // separator cuts it out. Recorded here because it is
    // surprising, not because it is nice (#1458).
    run_test_once(
        r##"
            def b(a) = a.pack("C*").dup.force_encoding("Shift_JIS")
            n = b([0x41])
            [b([0x81, 0x41]), b([0x41, 0x81, 0x41]), b([0x81, 0x41, 0x81, 0x42]),
             b([0x58, 0x81, 0x41, 0x59]), b([0x58, 0x81, 0x41, 0x59, 0x41, 0x5A]),
             b([0x41, 0x58, 0x81, 0x41]), b([0x81, 0x41, 0x42])].map do |s|
              [s.split(n).map(&:bytes), s.split(n, -1).map(&:bytes)]
            end
            "##,
    );
}

#[test]
fn an_empty_pattern_steps_a_character_at_a_time() {
    // `gsub("")` / `scan("")` place a match at every character head
    // and once at the end — a walked encoding has two of them in
    // `"\x81A"`, not three.
    run_test_once(
        r##"
            s = [0x81, 0x41, 0x82, 0x60].pack("C*").force_encoding("Shift_JIS")
            e = "".dup.force_encoding("Shift_JIS")
            [s.gsub(e, "z").bytes, s.sub(e, "z").bytes, s.scan(e).size,
             s.split(e).map(&:bytes)]
            "##,
    );
}

#[test]
fn chomp_and_delete_suffix_want_a_whole_character() {
    run_test_once(
        r##"
            def b(a, e) = a.pack("C*").dup.force_encoding(e)
            s = b([0x81, 0x41], "Shift_JIS")
            n = b([0x41], "Shift_JIS")
            t = b([0x81, 0x41, 0x42], "Shift_JIS")
            [s.chomp(n).bytes, s.delete_suffix(n).bytes, s.end_with?(n),
             t.chomp(b([0x42], "Shift_JIS")).bytes,
             t.delete_suffix(b([0x42], "Shift_JIS")).bytes,
             (s.chomp("あ".encode("EUC-JP")) rescue [$!.class.to_s, $!.message]),
             (s.dup.chomp!(n) ? :changed : nil)]
            "##,
    );
}

#[test]
fn a_literal_search_reads_a_broken_receiver_rather_than_refusing_it() {
    // `sub` / `gsub` with a String pattern search literally
    // (`get_pat_quoted` keeps the pattern a String), so a receiver
    // the regex engine would refuse is searched all the same.
    run_test_once(
        r##"
            s = [0x80, 0x41].pack("C*").force_encoding("UTF-8")
            n = "A".dup.force_encoding("UTF-8")
            [s.valid_encoding?, s.include?(n), s.index(n), s.byteindex(n),
             s.sub(n, "z").bytes, s.gsub(n, "z").bytes,
             s.partition(n).map(&:bytes), s.chomp(n).bytes,
             s.delete_suffix(n).bytes]
            "##,
    );
}

#[test]
fn a_tr_style_set_matches_whole_characters() {
    // The selector family used to meet the receiver in the
    // surrogate view, where an EUC-JP or Shift_JIS character is as
    // many members as it has bytes: `"あいう".count("あ")` was 5,
    // one for each byte of `あいう` that also occurs in `あ` — and
    // `delete` cut the characters in half (#1475).
    run_test_once(
        r##"
            %w[EUC-JP Shift_JIS].map do |enc|
              s = "あいうabcう".encode(enc)
              a = "あ".encode(enc)
              [s.count(a), s.count("あい".encode(enc)), s.count(a, "い".encode(enc)),
               s.delete(a).bytes, s.squeeze(a).bytes,
               s.tr(a, "ん".encode(enc)).bytes, s.tr_s(a, "ん".encode(enc)).bytes,
               s.strip(a).bytes, s.lstrip(a).bytes, s.rstrip(a).bytes,
               "ああいい".encode(enc).squeeze.bytes]
            end
            "##,
    );
}

#[test]
fn a_tr_range_compares_the_bytes_not_the_scalars() {
    // A character's number is its own bytes packed, which is what
    // CRuby compares a range on. In Shift_JIS that ordering is
    // nothing like Unicode's: `"\x81\x50-\x81\x60"` holds `\x81\x5C`
    // (U+2014) and not `\x81\x43` (U+FF0C), though the scalars say
    // the opposite.
    run_test_once(
        r##"
            def b(a, e) = a.pack("C*").dup.force_encoding(e)
            sel = b([0x81, 0x50, 0x2D, 0x81, 0x60], "Shift_JIS")
            recv = b([0x81, 0x5C, 0x81, 0x43, 0x81, 0x56, 0x41], "Shift_JIS")
            e = "あいうabcう".encode("EUC-JP")
            [recv.count(sel), recv.delete(sel).bytes,
             e.count("ぁ-ん".encode("EUC-JP")), e.delete("ぁ-ん".encode("EUC-JP")).bytes,
             e.tr("ぁ-ん".encode("EUC-JP"), "ん".encode("EUC-JP")).bytes,
             "あいう".encode("Shift_JIS").count("ぁ-ん".encode("Shift_JIS"))]
            "##,
    );
}

#[test]
fn a_tr_style_set_reads_its_caret_escape_and_dash_per_character() {
    run_test_once(
        r##"
            %w[EUC-JP Shift_JIS].map do |enc|
              s = "あいうabcう".encode(enc)
              n = "ん".encode(enc)
              [s.count("^あ".encode(enc)), s.delete("^あ".encode(enc)).bytes,
               s.tr("^あ".encode(enc), n).bytes, s.tr_s("^あ".encode(enc), n).bytes,
               s.count("\\あ".encode(enc)), s.count("あ-".encode(enc)),
               s.count("".dup.force_encoding(enc)), s.count("^".dup.force_encoding(enc)),
               s.tr("^abc".encode(enc), n).bytes, s.tr_s("^abc".encode(enc), n).bytes]
            end
            "##,
    );
}

#[test]
fn only_a_source_set_reads_its_leading_caret_as_a_negation() {
    // `"x".tr("x", "^y")` replaces `x` with `^`: `tr_trans` tests
    // the caret of `src` alone and walks `repl` straight through.
    run_test_once(
        r##"
            def b(a, e) = a.pack("C*").dup.force_encoding(e)
            ["EUC-JP", "Shift_JIS", "UTF-8", "ASCII-8BIT"].map do |enc|
              s = b([0x32, 0x5C, 0x2D], enc)
              [s.tr(b([0x32], enc), b([0x5E, 0x32], enc)).bytes,
               s.tr_s(b([0x32], enc), b([0x5E, 0x32], enc)).bytes,
               "abc".dup.force_encoding(enc).tr("a-c".dup.force_encoding(enc),
                                                "^z".dup.force_encoding(enc)).bytes]
            end
            "##,
    );
}

#[test]
fn tr_s_leaves_a_wide_character_alone_for_an_ascii_negated_set() {
    // CRuby's squeeze path keeps a 256-entry table and consults a
    // hash of the wider characters only when the set put something
    // in it; a negated ASCII-only set leaves that hash absent, so
    // `#tr` replaces a wide character and `#tr_s` does not.
    run_test_once(
        r##"
            enc = "EUC-JP"
            [["あいうabcう", "^abc", "ん"], ["あいうabcう", "^a", "ん"],
             ["abcdef", "^ac", "z"], ["あいう", "^あ", "ん"],
             ["aあbあc", "^ab", "ん"], ["あいうabcう", "^あ", "z"],
             ["aabbcc", "^b", "z"]].map do |str, from, to|
              s = str.encode(enc); f = from.encode(enc); t = to.encode(enc)
              [s.tr(f, t).bytes, s.tr_s(f, t).bytes,
               str.tr(from, to).bytes, str.tr_s(from, to).bytes]
            end
            "##,
    );
}

#[test]
fn tr_takes_its_result_encoding_from_the_replacement_set() {
    // `tr_trans` negotiates the two with `rb_enc_check` and writes
    // the replacement in *that* encoding, so an ASCII receiver
    // comes back tagged with the set's (#1477).
    run_test_once(
        r##"
            %w[EUC-JP Shift_JIS].map do |enc|
              a = "あ".encode(enc)
              [["abc".tr("a", a).bytes, "abc".tr("a", a).encoding.name],
               ["abc".tr_s("a", a).bytes, "abc".tr_s("a", a).encoding.name],
               ["abc".tr("ab", "あい".encode(enc)).bytes,
                "abc".tr("ab", "あい".encode(enc)).encoding.name],
               ["あいう".encode(enc).tr(a, "z").bytes,
                "あいう".encode(enc).tr(a, "z").encoding.name]]
            end
            "##,
    );
}

#[test]
fn a_tr_style_set_is_refused_when_it_is_not_characters() {
    // A set broken in its own encoding never matches — and `"\xA4"`
    // is broken in EUC-JP but a halfwidth katakana of its own in
    // Shift_JIS, so the two answer differently. A descending range
    // quotes its endpoints only when both are ASCII.
    run_test_once(
        r##"
            def b(a, e) = a.pack("C*").dup.force_encoding(e)
            def att = (yield rescue [$!.class.to_s, $!.message])
            %w[EUC-JP Shift_JIS].map do |enc|
              s = "あいう".encode(enc)
              [att { s.count(b([0xA4], enc)) },
               att { s.delete(b([0xA4], enc)) }.then { |x| x.is_a?(String) ? x.bytes : x },
               att { s.count("ん-ぁ".encode(enc)) },
               att { s.count("z-a".dup.force_encoding(enc)) },
               att { s.count("あ-a".encode(enc)) },
               att { s.tr("ん-ぁ".encode(enc), "z".dup.force_encoding(enc)) }]
            end + [att { "あ".count("い-あ") }, att { "abc".tr("z-a", "x") }]
            "##,
    );
}

#[test]
fn escape_html_rejects_a_non_ascii_compatible_encoding() {
    // `erb/escape.rb` hands UTF-16/32 to `CGI.escapeHTML`; the byte scan
    // itself refuses them, since its five bytes would land inside
    // code units there.
    run_test_error(r#""a<b".encode("UTF-16LE").__erb_escape_html"#);
}

#[test]
fn sub_and_gsub_refuse_a_replacement_from_the_other_utf8_variant() {
    // The splice negotiates the result encoding piece by piece, but
    // it was handed UTF-8 as the receiver's encoding for any text
    // subject — so a `UTF8-MAC` receiver looked like a UTF-8 one
    // and a UTF-8 replacement merged into it, which CRuby refuses.
    // Every other method in the family already agreed (#1572).
    //
    // The two name the pair in opposite orders: `sub` checks the
    // receiver against the one replacement, `gsub` the encoding its
    // result has reached against the piece that would not fit.
    run_test_once(
        r##"
            u = "é"
            m = -> { "abcé".dup.force_encoding("UTF8-MAC") }
            n = -> { "abc".dup.force_encoding("UTF8-MAC") }
            t = ->(&b) { begin; s = b.call; [s.bytes, s.encoding.to_s]
                         rescue => e; [e.class.to_s, e.message]; end }
            [t.() { m.().sub("a", u) },      t.() { m.().gsub("a", u) },
             t.() { m.().sub("a") { u } },   t.() { m.().gsub("a") { u } },
             t.() { m.().sub("a", "a" => u) }, t.() { m.().gsub("a", "a" => u) },
             t.() { m.().sub(/a/, u) },      t.() { m.().gsub(/a/, u) },
             # ...while the cases that must keep working do.
             t.() { n.().sub("a", u) },      t.() { n.().gsub("a", u) },
             t.() { m.().sub("z", u) },      t.() { m.().gsub("z", u) },
             t.() { m.().sub("a", "z") },    t.() { m.().sub(u, "z") }]
            "##,
    );
}

#[test]
fn a_replacement_still_decides_the_result_encoding_where_it_can() {
    // The negotiation is per piece, not a check against the
    // receiver: a replacement whose encoding the *remaining*
    // receiver text has no quarrel with settles the result, and
    // hoisting the check up front broke exactly these (#1572).
    run_test_once(
        r##"
            u = "é"; bin = "\xff".b
            t = ->(&b) { begin; s = b.call; [s.bytes, s.encoding.to_s]
                         rescue => e; [e.class.to_s, e.message]; end }
            [# the receiver's only non-ASCII run is the one replaced
             t.() { ("a" + u + "b").dup.sub(u, bin) },
             t.() { "a\xffb".b.gsub(/\xff/n, u) },
             # ...and where it is not, the pair is named receiver-first
             # for `sub` and result-first for `gsub`
             t.() { ("a" + u + "b").dup.sub("a", bin) },
             t.() { ("a" + u + "b").dup.gsub("a", bin) },
             t.() { (u + "ab").dup.sub("a", bin) },
             t.() { ("ab" + u).dup.sub("a", bin) },
             t.() { ("ab" + u).dup.gsub("a", bin) },
             # a 7-bit receiver takes the replacement's encoding
             t.() { "abc".dup.sub("a", bin) },
             t.() { "abc".dup.sub("a", "あ".encode("EUC-JP")) }]
            "##,
    );
}

#[test]
fn a_strings_encoding_is_part_of_its_identity_as_a_key() {
    // `#eql?` and `#==` already told these apart; nothing keyed on
    // them did, because the container compares and hashes the
    // bytes through `RStringInner` and that read bytes alone. So
    // `h.size` came back 1 for two keys Ruby calls different, and
    // every container built on the same pair agreed with it
    // (#1569).
    run_test_once(
        r##"
            require "set"
            a = "あ"
            b = a.dup.force_encoding("ASCII-8BIT")
            c = a.encode("EUC-JP")
            d = c.dup.force_encoding("Shift_JIS")
            h = {}; h[a] = 1; h[b] = 2
            [[a.hash == b.hash, a.eql?(b), a == b],
             [h.size, h[a], h[b]],
             [a, b].uniq.size, Set[a, b].size,
             [a, b].group_by { |x| x }.size, [a, b].tally.size,
             { a => 1 }.key?(b), [a, b].to_h { |x| [x, 1] }.size,
             [c.hash == d.hash, { c => 1 }.key?(d), [c, d].uniq.size],
             # 7-bit content stays one key whatever encoding carries it,
             # and so does the empty string.
             ["abc".hash == "abc".b.hash,
              "abc".hash == "abc".dup.force_encoding("EUC-JP").hash,
              { "abc" => 1 }["abc".b],
              ["abc", "abc".b, "abc".dup.force_encoding("EUC-JP")].uniq.size,
              ["".dup, "".b, "".encode("UTF-16BE")].uniq.size],
             # ...and a `UTF8-MAC` string is its own key, as #1568 made
             # it its own encoding.
             [a.hash == a.dup.force_encoding("UTF8-MAC").hash,
              [a, a.dup.force_encoding("UTF8-MAC")].uniq.size]]
            "##,
    );
}

/// `String#%` keeps an operand's `to_ary` answer rooted while the
/// formatter runs the arguments' `to_s`: its elements were held only
/// in a Rust Vec, and a collection in an earlier `to_s` freed the
/// later ones.
#[test]
fn format_operator_survives_gc_in_to_s() {
    run_test_once(
        r##"
            class T
              def to_s = (GC.start; "t" * 5)
            end
            class O
              def to_ary = ["a#{1}" * 10, T.new, "c#{3}" * 10, T.new, "e#{5}" * 10]
            end
            r = nil
            5.times { r = "%s|%s|%s|%s|%s" % O.new }
            r
            "##,
    );
}

/// `String#%` keeps the arguments it copied out of an Array operand
/// (or a `to_ary` answer) on the temp stack: an argument's `to_s` that
/// empties the Array left the later ones referenced only from a Rust
/// Vec, and a collection there freed them. CRuby crashes on this code
/// (`rb_str_format_m` reads the arguments from the Array's own
/// buffer), so it checks the result itself.
#[test]
fn format_operator_survives_gc_when_to_s_empties_operand() {
    run_test_no_result_check(
        r##"
            class T
              def initialize(a) = @a = a
              def to_s = (@a.clear; GC.start; $junk = Array.new(200) { [_1] }; "t")
            end
            class O
              def initialize(a) = @a = a
              def to_ary = @a
            end
            want = "t #{"x" * 20} #{"y" * 20}"
            5.times do
              a = []
              a << T.new(a) << "x" * 20 << "y" * 20
              got = "%s %s %s" % a
              raise "got #{got.inspect}, want #{want.inspect}" unless got == want
              a = []
              a << T.new(a) << "x" * 20 << "y" * 20
              got = "%s %s %s" % O.new(a)
              raise "got #{got.inspect}, want #{want.inspect}" unless got == want
            end
            "##,
    );
}

/// `String#scan` with a String pattern over a receiver walked by
/// character (Shift_JIS, EUC-JP) makes each match right before its
/// yield. All of them were made up front and held in a Rust Vec, and a
/// collection in the block freed the ones not yielded yet.
#[test]
fn scan_char_aligned_survives_gc_in_block() {
    run_test_once(
        r##"
            r = []
            [("ab" * 30).encode("Shift_JIS"), ("ab" * 30).encode("EUC-JP")].each do |s|
              5.times do
                m = []
                s.scan("b") { |x| GC.start; m << x.bytes }
                r << [m.size, m.uniq]
              end
              r << [s.scan("b").size, s.scan("b").map { _1.encoding.name }.uniq, $~[0]]
            end
            r.uniq
            "##,
    );
}

/// `String#scan` converts a pattern that answers `to_str` before it
/// takes the receiver's snapshot. The snapshot of a short receiver is
/// a fresh copy rooted only by the haystack slot, so a `to_str` that
/// matched something (taking the slot over) and collected freed it,
/// and the scan then read the freed String.
#[test]
fn scan_survives_gc_in_pattern_to_str() {
    run_test_once(
        r##"
            class P
              def to_str = ("x" =~ /x/; GC.start; "b")
            end
            class Q
              def to_str = ("qqqqqqqq".scan(/q/); GC.start; $junk = Array.new(3000) { |i| "junk#{i}" }; "b")
            end
            r = []
            [P, Q].each do |c|
              5.times { r << (+"abab").scan(c.new) }
              5.times { a = []; (+"abab").scan(c.new) { a << _1 }; r << a }
            end
            r.uniq
            "##,
    );
}

/// `String#scan` turns a pattern that answers `to_str` into a String
/// pattern first, as `get_pat_quoted` does: the receiver is read as
/// that `to_str` left it and snapshotted after it (ruby/ruby#20626),
/// so only a block's change is "string modified", and the answer is
/// searched as a String pattern is (aligned to the receiver's
/// characters, a broken one refused, encodings checked).
/// Expectations from CRuby 4.0.9 with ruby/ruby#20626 applied.
#[test]
fn scan_converts_the_pattern_first() {
    run_test_following_20626(
        r##"
            def t; [:ok, yield]; rescue Exception => e; [e.class, e.message]; end
            class TS
              def initialize(s, &b) = (@s = s; @b = b)
              def to_str = (@b&.call; @s)
            end
            sj = "\x81Aa\x81A".dup.force_encoding("Shift_JIS")
            r = []
            s = +"abab"
            r << t { [s.scan(TS.new("b") { s << "bbb" }), s] }
            s = +"abab"
            r << t { a = []; s.scan(TS.new("b") { s << "bbb" }) { a << _1 }; [a, s] }
            s = +"abab"
            r << t { a = []; s.scan(TS.new("b") { s.replace("bbbb") }) { a << _1 }; [a, s] }
            s = +"abab"
            r << t { [s.scan(TS.new("b") { s.clear }), s] }
            r << t { x = sj.scan(TS.new("A")); [x, $~] }
            r << t { sj.scan(TS.new("\xff".b)) }
            r << t { "abc".scan(TS.new("\xff".dup.force_encoding("UTF-8"))) }
            r << t { "a\xffb\xffa".b.scan(TS.new("\xff".b)) }
            r << t { "abc".scan(TS.new("a".encode("UTF-16LE"))) }
            r << t { "a\xffb".dup.force_encoding("UTF-8").scan(1) }
            r
            
            "##,
        r#"[[:ok, [["b", "b", "b", "b", "b"], "ababbbb"]], [:ok, [["b", "b", "b", "b", "b"], "ababbbb"]], [:ok, [["b", "b", "b", "b"], "bbbb"]], [:ok, [[], ""]], [:ok, [[], nil]], [Encoding::CompatibilityError, "incompatible character encodings: Shift_JIS and BINARY (ASCII-8BIT)"], [RegexpError, "invalid multibyte character: /\\xFF/"], [:ok, ["\xFF", "\xFF"]], [Encoding::CompatibilityError, "incompatible character encodings: UTF-8 and UTF-16LE"], [TypeError, "wrong argument type Integer (expected Regexp)"]]"#,
    );
}

/// `String#scan` converts a `&obj` block before it takes the
/// receiver's snapshot, and keeps the Proc that `to_proc` answers on
/// the temp stack. `to_proc` used to run after the snapshot was taken:
/// one that matched something (taking the haystack slot, the only root
/// of a short receiver's snapshot) and collected freed the snapshot.
/// Converted first, the Proc is referenced from nowhere else while the
/// pattern's `to_str` runs, and a collection there would free it.
#[test]
fn scan_survives_gc_in_block_to_proc() {
    run_test_once(
        r##"
            class TP
              def to_proc = ("x" =~ /x/; GC.start; proc { |m| $r << m })
            end
            class TQ
              def initialize(t) = @t = t
              def to_proc
                tag = @t * 3
                proc { |m| $r << [m, tag] }
              end
            end
            class P
              def to_str = ("x" =~ /x/; GC.start; $junk = Array.new(3000) { |i| "junk#{i}" }; "b")
            end
            $r = []
            5.times { (+"abab").scan(/b/, &TP.new) }
            5.times { (+"abab").scan("b", &TP.new) }
            5.times { ("ab" * 2).encode("Shift_JIS").scan("b", &TP.new) }
            5.times { |i| (+"abab").scan(P.new, &TQ.new("q#{i}")) }
            5.times { |i| ("ab" * 2).encode("EUC-JP").scan(P.new, &TQ.new("e#{i}")) }
            [$r.size, $r.map { |m| m.is_a?(Array) ? [m[0].bytes, m[1]] : m.bytes }.uniq]
            "##,
    );
}

/// `String#scan` converts a `&obj` block first, as CRuby converts it at
/// the call site: before the receiver's length is taken (a `to_proc`
/// that changes the receiver is no "string modified"), before the
/// pattern's `to_str`, and before the receiver is checked.
#[test]
fn scan_converts_the_block_first() {
    run_test_once(
        r##"
            def t; $log = []; [yield, $log]; rescue Exception => e; [e.class, $log]; end
            s = +"abab"
            grow = Object.new
            grow.define_singleton_method(:to_proc) { $log << :to_proc; s << "XX"; proc { |m| $log << m } }
            pat = Object.new
            pat.define_singleton_method(:to_str) { $log << :to_str; "b" }
            bad = Object.new
            bad.define_singleton_method(:to_proc) { $log << :to_proc; raise "no proc" }
            r = []
            r << t { s.scan(/b/, &grow).equal?(s) }
            s = +"abab"
            r << t { s.scan("b", &grow).equal?(s) }
            s = (+"abab").encode("EUC-JP")
            r << t { s.scan("b", &grow).equal?(s) }
            s = +"abab"
            r << t { s.scan(pat, &grow).equal?(s) }
            r << t { "abab".scan(pat, &bad) }
            r << t { "abab".scan(pat, &Object.new) }
            r << t { "a\xffb".dup.force_encoding("UTF-8").scan(/b/, &bad) }
            r
            "##,
    );
}

/// `String#scan`'s walk by character (a String pattern over Shift_JIS,
/// EUC-JP, UTF-16 or UTF-32) raises "string modified" once a block has
/// changed the receiver, as the regex walk does — a same-length edit
/// included (ruby/ruby#20626). Expectations from CRuby 4.0.9 with
/// that change applied.
#[test]
fn scan_char_aligned_raises_string_modified() {
    run_test_following_20626(
        r##"
            def t; [:ok, yield]; rescue Exception => e; [e.class, e.message]; end
            class TS
              def initialize(s, &b) = (@s = s; @b = b)
              def to_str = (@b&.call; @s)
            end
            r = []
            ["Shift_JIS", "EUC-JP", "UTF-16LE", "UTF-32BE"].each do |enc|
              b = "b".encode(enc)
              s = ("ab" * 3).encode(enc); a = []
              r << t { s.scan(b) { a << _1; s << "x".encode(enc) }; s.size } + [a.size]
              s = ("ab" * 3).encode(enc); a = []
              r << t { s.scan(b) { a << _1; s.chop! }; s.size } + [a.size]
              s = ("ab" * 3).encode(enc); a = []
              r << t { s.scan(TS.new(b) { s << "bb".encode(enc) }) { a << _1 }; s.size } + [a.size]
              s = ("ab" * 3).encode(enc); a = []
              r << t { s.scan(b) { a << _1; s[0] = "c".encode(enc) }; s.size } + [a.size]
            end
            r
            
            "##,
        r#"[[RuntimeError, "string modified", 1], [RuntimeError, "string modified", 1], [:ok, 8, 5], [RuntimeError, "string modified", 1], [RuntimeError, "string modified", 1], [RuntimeError, "string modified", 1], [:ok, 8, 5], [RuntimeError, "string modified", 1], [RuntimeError, "string modified", 1], [RuntimeError, "string modified", 1], [:ok, 8, 5], [RuntimeError, "string modified", 1], [RuntimeError, "string modified", 1], [RuntimeError, "string modified", 1], [:ok, 8, 5], [RuntimeError, "string modified", 1]]"#,
    );
}

/// `String#scrub` with a block walked the receiver's own buffer across
/// the yields, so a block that replaced the receiver left the walk
/// reading freed memory (#2439). It walks a copy now, and checks the
/// receiver after each yield as `enc_str_scrub` does with the
/// snapshot of ruby/ruby#20626: any change — a new length, a
/// same-length edit, a new encoding — is "string modified".
/// Expectations from CRuby 4.0.9 with that change applied.
#[test]
fn scrub_block_survives_a_changed_receiver() {
    run_test_following_20626(
        r##"
            def t; [:ok, yield]; rescue Exception => e; [e.class, e.message]; end
            junk = -> { 30.times { "Z" * 300 } }
            r = []
            ["UTF-8", "US-ASCII", "EUC-JP", "Shift_JIS"].each do |enc|
              bad = "a\xFFb".b.force_encoding(enc)
              s = bad * 100
              r << t { s.scrub { s.replace("x"); junk.(); "?" } }
              s = bad * 2
              r << t { s.scrub { s << "x"; "?" } }
              s = bad * 100
              r << t { x = s.scrub { s[0] = "z"; "?" }; [x.size, x[0, 3], s[0, 2].b] }
              s = bad * 2
              r << t { x = s.scrub! { s.replace("x"); junk.(); "?" }; [x, s] }
              s = bad * 2
              r << t { x = s.scrub! { s[0] = "z"; "?" }; [x, s] }
              s = bad * 2
              r << t { s.scrub { s.replace("y"); 1 } }
            end
            s = ("a\x00\x00\xD8b\x00".b.force_encoding("UTF-16LE")) * 50
            r << t { s.scrub { s << "x".encode("UTF-16LE"); "?".encode("UTF-16LE") } }
            s = ("a\x00\x00\xD8b\x00".b.force_encoding("UTF-16LE")) * 50
            r << t { s.scrub { s.replace("y".encode("UTF-16LE")); "?".encode("UTF-16LE") } }
            s = ("a\x00\x00\xD8b\x00".b.force_encoding("UTF-16LE")) * 50
            r << t { s.scrub { "?".encode("UTF-16LE") }.encode("UTF-8")[0, 6] }
            s = ("a\xFFb" * 2).force_encoding("UTF-8")
            r << t { x = s.scrub { s.force_encoding("BINARY"); "?" }; [x, s.encoding.name] }
            r
            
            "##,
        r#"[[RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [:ok, "a?ba?b"], [RuntimeError, "string modified"]]"#,
    );
}

/// `String#chars` / `#each_char` with a block cut each character
/// from the receiver lazily, and `#bytes` read it through an
/// iterator, so a block that replaced the receiver read freed memory
/// (#2439). `chars` / `each_char` walk a frozen snapshot, as CRuby's
/// `rb_str_enumerate_chars` walks `rb_str_new_frozen(str)`; `bytes`
/// reads the receiver as it is now, by index, as CRuby does.
#[test]
fn char_and_byte_walks_survive_a_changed_receiver() {
    run_test_once(
        r##"
            junk = -> { 30.times { "Z" * 300 } }
            r = []
            s = "abc" * 100; a = []
            s.each_char { a << _1; s.replace("x"); junk.() }
            r << [a.size, a.uniq]
            s = +"abc"; a = []
            s.each_char { a << _1; s.replace("xyz" * 100) }
            r << a
            s = "aあb" * 100; a = []
            r << s.chars { a << _1; s.replace("x"); junk.() }.size
            r << [a.size, a.uniq]
            s = "abc" * 100; a = []
            s.bytes { a << _1; s.replace("x"); junk.() }
            r << a
            s = +"abc"; a = []
            s.bytes { a << _1; s.replace("xyz" * 3) }
            r << a
            s = +"abc"; a = []
            s.bytes { a << _1; s.clear }
            r << a
            r
            "##,
    );
}

/// A `to_str` / `to_int` that changes the receiver runs before the
/// receiver is read (#2439): `include?` took a view of the receiver
/// first and searched it after the conversion had freed it;
/// `getbyte` / `byteslice` / `setbyte` cut at a length read before
/// the conversion and panicked past the new end; the selectors of
/// `strip` and its family were converted while slices of the
/// receiver were held; and a `sub` / `gsub` pattern was converted
/// after the receiver had been borrowed for the match. `sub` works
/// on a copy made first, as CRuby's `rb_str_sub` does.
#[test]
fn conversions_run_before_the_receiver_is_read() {
    run_test_once(
        r##"
            def t; [:ok, yield]; rescue Exception => e; [e.class, e.message]; end
            def conv(m, v, &b) = Object.new.tap { |o| o.define_singleton_method(m) { b.(); v } }
            junk = -> { 30.times { "Z" * 300 } }
            r = []
            s = "a" * 100
            r << t { s.include?(conv(:to_str, "b") { s.replace("ab" * 200); junk.() }) }
            s = "a" * 100
            r << t { s.include?(conv(:to_str, "a") { s.replace("q"); junk.() }) }
            s = "a" * 100
            r << t { s.getbyte(conv(:to_int, 50) { s.replace("q") }) }
            s = "a" * 100
            r << t { s.getbyte(conv(:to_int, 150) { s.replace("ab" * 200) }) }
            s = "a" * 100
            r << t { s.byteslice(conv(:to_int, 50) { s.replace("q") }) }
            s = "a" * 100
            r << t { s.byteslice(conv(:to_int, 50) { s.replace("q") }, 3) }
            s = "a" * 100
            r << t { s.byteslice(2, conv(:to_int, 50) { s.replace("qqq") }) }
            s = "a" * 100
            r << t { s.byteslice(1..conv(:to_int, 50) { s.replace("qqq") }) }
            s = "a" * 100
            r << t { s.setbyte(conv(:to_int, 50) { s.replace("q") }, 65) }
            s = "a" * 100
            r << t { s.setbyte(0, conv(:to_int, 66) { s.replace("q") }); s }
            s = "a" * 100
            r << t { s.sub(conv(:to_str, "a") { s.replace("q" * 200); junk.() }) { "x" }.size }
            s = "a" * 100
            r << t { s.sub(conv(:to_str, "a") { s.replace("q" * 200) }, "x").size }
            s = "a" * 100
            r << t { s.sub("a", conv(:to_str, "x") { s.replace("q" * 200) }).size }
            s = "a" * 100
            r << t { s.sub(conv(:to_str, "a") { s.replace("q" * 200) }, "a" => "x").size }
            s = "a" * 100
            r << t { s.sub!(conv(:to_str, "a") { s.replace("ab" * 200); junk.() }) { "x" }; s.size }
            s = "a" * 100
            r << t { s.gsub(conv(:to_str, "a") { s.replace("ab" * 200); junk.() }) { "x" }.size }
            s = "a" * 100
            r << t { s.gsub(conv(:to_str, "a") { s.replace("ab" * 200); junk.() }, "x").size }
            s = "a" * 100
            r << t { s.gsub!(conv(:to_str, "a") { s.replace("ab" * 200) }, "x"); s.size }
            r
            "##,
    );
}

/// The selectors of `strip` and its family are converted before the
/// receiver is sliced: a `to_str` that replaced the receiver left
/// the walk holding slices of the freed buffer (#2439). Not compared
/// with CRuby, whose 4.0.9 reads the freed buffer here too (the
/// answer carries a NUL and the old bytes); the selector is applied
/// to the receiver as its `to_str` left it.
#[test]
fn strip_selectors_are_converted_first() {
    let v = run_test_no_result_check(
        r##"
            def conv(m, v, &b) = Object.new.tap { |o| o.define_singleton_method(m) { b.(); v } }
            r = []
            %i[strip lstrip rstrip strip! lstrip! rstrip!].each do |m|
              s = "xx" + "a" * 100 + "xx"
              r << [s.public_send(m, conv(:to_str, "x") { s.replace("xqx"); 30.times { "Z" * 300 } }), s]
            end
            r.inspect
            "##,
    );
    assert_eq!(
        r#"[["q", "xqx"], ["qx", "xqx"], ["xq", "xqx"], ["q", "q"], ["qx", "qx"], ["xq", "xq"]]"#,
        v.as_str()
    );
}

/// `sub` / `sub!` with a Hash spliced into a view of the receiver
/// taken before the lookup, which can run Ruby (a default proc, the
/// value's `to_s`) that frees it (#2439). `sub!` also checks the
/// receiver once the answer has been turned into a String, as
/// `rb_str_sub_bang` does (`rb_obj_as_string`, then `str_mod_check`),
/// against the snapshot of ruby/ruby#20626. Expectations from CRuby
/// 4.0.9 with that change applied.
#[test]
fn sub_checks_the_receiver_after_ruby_ran() {
    run_test_following_20626(
        r##"
            def t; [:ok, yield]; rescue Exception => e; [e.class, e.message]; end
            def to_s_that(&b) = Object.new.tap { |o| o.define_singleton_method(:to_s) { b.(); "o" } }
            junk = -> { 30.times { "Z" * 300 } }
            r = []
            s = "a" * 100
            r << t { s.sub(/a/, Hash.new { s.replace("q"); junk.(); "x" }).size }
            s = "a" * 100
            r << t { s.sub!(/a/, Hash.new { s.replace("q"); junk.(); "x" }); s.size }
            s = "a" * 100
            r << t { s.sub!(/a/, Hash.new { s[1] = "b"; "x" }); s[0, 4] }
            s = +"aaaa"
            r << t { s.sub!(/a/, Hash.new { s[1] = "b"; "x" }); s }
            s = "a" * 100
            r << t { s.sub!(/a/, "a" => to_s_that { s.replace("q") }); s.size }
            s = "a" * 100
            r << t { s.sub!(/a/) { to_s_that { s.replace("q") } }; s.size }
            s = "a" * 100
            r << t { s.sub(/a/) { to_s_that { s.replace("q") } }.size }
            s = "a" * 100
            r << t { s.gsub!(/a/) { to_s_that { s.replace("q") } }; s.size }
            r
            
            "##,
        r#"[[:ok, 100], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [:ok, 100], [RuntimeError, "string modified"]]"#,
    );
}

/// `split` with a block raises "string modified" once the block has
/// changed the receiver's length, or a String separator's, as
/// CRuby's `SPLIT_STR` checks after each yield (#2439).
#[test]
fn split_block_raises_string_modified() {
    run_test_once(
        r##"
            def t; [:ok, yield]; rescue Exception => e; [e.class, e.message]; end
            r = []
            [[",", "a,b,c"], [/,/, "a,b,c"], [" ", "a b c"], [nil, "a b c"], ["", "abc"], [",", "a,b,c", -1], [",", "a,b,c", 2], [",", "a,b,c", 1]].each do |sep, str, *lim|
              s = str.dup; a = []
              r << t { s.split(sep, *lim) { a << _1; s << "x" }; a }
              s = str.dup; a = []
              r << t { s.split(sep, *lim) { a << _1; s.chop! }; a }
            end
            s = "aあb".encode("EUC-JP"); a = []
            r << t { s.split("") { a << _1; s << "x" }; a.size }
            s = "a b c".encode("UTF-16LE"); a = []
            r << t { s.split { a << _1; s << "x".encode("UTF-16LE") }; a.size }
            sep = +","; a = []
            r << t { ("a,b,c" * 30).split(sep) { a << _1; sep << "x" }; a.size }
            sep = +","; a = []
            r << t { ("a,b,c" * 30).split(/,/) { a << _1; sep << "x" }; a.size }
            $; = +","; a = []
            r << t { (+"a,b").split { a << _1; $;.replace(";;") }; a }
            $; = nil
            s = "a," * 500; a = []
            r << t { s.split(",") { a << _1; s.replace("x,y") }; a.size }
            r
            "##,
    );
}

/// `String#encode`'s `fallback:` raises "string modified" once it
/// has changed the receiver's length, as CRuby's `transcode_loop`
/// checks it (#2439).
#[test]
fn encode_fallback_raises_string_modified() {
    run_test_once(
        r##"
            def t; [:ok, yield]; rescue Exception => e; [e.class, e.message]; end
            r = []
            s = "aあb" * 50
            r << t { s.encode("US-ASCII", fallback: proc { s.replace("q"); "?" }) }
            s = "aあb" * 50
            r << t { s.encode("US-ASCII", fallback: Hash.new { s << "q"; "?" }) }
            s = "aあb" * 50
            r << t { s.encode("US-ASCII", fallback: proc { s << "z"; nil }) }
            s = "aあb" * 50
            r << t { s.encode!("US-ASCII", fallback: proc { s << "z"; "?" }) }
            s = "aあb" * 50
            r << t { x = s.encode("US-ASCII", fallback: proc { s[0] = "z"; "?" }); [x.size, s[0]] }
            r
            "##,
    );
}

/// `String#[]=` converts the index and the length before the
/// replacement, as CRuby does. A String that the replacement's
/// `to_str` answered was held only in a Rust local while the index's
/// `to_int` ran, and a collection there spliced freed bytes into the
/// receiver.
#[test]
fn index_assign_survives_gc_in_to_int() {
    run_test_once(
        r##"
            class V
              def to_str = "replacement-#{1}" * 4
            end
            class I
              def to_int = (GC.start; 1)
            end
            r = []
            5.times do
              s = +"hello world"
              s[I.new] = V.new
              r << s
              s = +"hello world"
              s[1, I.new] = V.new
              r << s
              s = "hello world".encode("EUC-JP")
              s[I.new] = V.new
              r << s
              s = "hello world".encode("EUC-JP")
              s[I.new, I.new] = V.new
              r << s
            end
            r.map { |s| [s, s.encoding.name] }.uniq
            "##,
    );
}

/// `String#[]=` converts in CRuby's order: the index and the length
/// (`to_int`, a negative length raising at once), then the replacement
/// (`to_str`). So a `to_int` that changes the replacement or the
/// receiver is seen (the replacement's bytes used to be read through
/// a borrow taken before it, and were garbage once it had grown), and
/// a bad index raises before a bad replacement. No case logs both an
/// index and a length `to_int`: CRuby converts the two as arguments of
/// one C call (`rb_str_aset_m`), so their order is the C compiler's.
#[test]
fn index_assign_converts_the_position_first() {
    run_test_once(
        r##"
            $log = []
            class LI
              include Comparable
              attr_reader :i
              def initialize(i) = @i = i
              def to_int = ($log << [:to_int, @i]; @i)
              def <=>(o) = @i <=> o.i
            end
            class LV
              def initialize(s) = @s = s
              def to_str = ($log << [:to_str, @s]; @s)
            end
            t = ->(&b) do
              $log = []
              [(b.call rescue [$!.class, $!.message]), $log]
            end
            [
              t.() { s = +"hello"; s[LI.new(1)] = LV.new("X"); s },
              t.() { s = +"hello"; s[1, LI.new(2)] = LV.new("X"); s },
              t.() { s = +"hello"; s[LI.new(1)..LI.new(2)] = LV.new("X"); s },
              t.() { s = "abcd".encode("EUC-JP"); s[LI.new(1), 2] = LV.new("X"); s },
              t.() { s = +"hello"; s[1, LI.new(-1)] = LV.new("X"); s },
              t.() { s = +"hello"; s[10, -1] = "X"; s },
              t.() { s = +"hello"; s[Object.new] = 42; s },
              t.() { s = "\xff\xfe".b; s[Object.new] = "x"; s },
              t.() { r = +"abc"; i = Object.new; i.define_singleton_method(:to_int) { r << "x" * 100; 1 }; s = +"hello"; s[i] = r; s },
              t.() { s = +"hello"; i = Object.new; i.define_singleton_method(:to_int) { s << "!!"; 1 }; s[i] = "X"; s },
            ]
            "##,
    );
}

/// The String elements of an all-literal Array are what the literal
/// standing alone is: chilled without a pragma (`+s` copies, a
/// mutation warns), the one fstring under `frozen_string_literal:
/// true` (#2440).
#[test]
fn array_literal_strings_are_chilled() {
    run_test_once(
        r##"
            msgs = []
            Warning.singleton_class.alias_method(:__orig_warn, :warn)
            Warning.define_singleton_method(:warn) { |m, category: nil| msgs << [m.sub(/\A.*?:(\d+):/, '\1:'), category] }
            Warning[:deprecated] = true
            r = []
            a = ["abc", "def", 1, :x]
            r << a[0, 2].map { |s| (+s).equal?(s) }
            b = %w[w1 w2]
            r << (+b[0]).equal?(b[0])
            r << a.map(&:frozen?)
            r << 2.times.map { ["lit"][0] }.then { |x, y| x.equal?(y) }
            a[0] << "x"
            a[0] << "y"
            r << a[0]
            r << ["abc", "def"][0]
            r << msgs
            Warning.singleton_class.alias_method(:warn, :__orig_warn)
            Warning[:deprecated] = false
            r
            "##,
    );
    run_test_once(
        r##"
            eval(<<~RUBY)
              # frozen_string_literal: true
              a = ["abc", "def", 1]
              [a.map(&:frozen?), ["abc"][0].equal?("abc"), 2.times.map { ["q"][0] }.uniq.size, (+a[0]).equal?(a[0])]
            RUBY
            "##,
    );
}

/// Any change a block makes to the receiver (or to a String
/// separator) of `gsub`, `sub!`, `scan`, `split`, `each_line` and
/// `scrub` is `RuntimeError: string modified` — a same-length edit and
/// a new encoding included — as with the snapshot of ruby/ruby#20626
/// (Ruby Bug #22740, #2443).
#[test]
fn a_block_that_changes_the_receiver_is_detected() {
    run_test_following_20626(
        r##"
            def t; [:ok, yield]; rescue Exception => e; [e.class, e.message]; end
            r = []
            # The reproduction of #2443.
            r << t { s = +"aaaa"; s.gsub(/a/) { s[1] = "b"; "x" } }
            r << t { s = "a" * 1000; s.gsub(/a/) { s[1] = "b"; "x" }.size }
            r << t { s = "a" * 1000; s.sub!(/a/) { s[1] = "b"; "x" }; s[0, 4] }
            r << t { s = +"aaaa"; a = []; s.scan(/a/) { a << _1; s[1] = "b" }; a }
            r << t { s = "a" * 1000; a = []; s.scan(/a/) { a << _1; s[1] = "b" }; a.size }
            r << t { s = +"a,b,c"; a = []; s.split(",") { a << _1; s.replace("x,y,z") }; a }
            r << t { sep = +",,"; a = []; "a,,b,,c".split(sep) { a << _1; sep.replace(";;") }; a }
            # Same bytes written back: a short receiver compares equal, a long one
            # has moved to a buffer of its own (CRuby: the pointer moved).
            [4, 1000].each do |n|
              r << t { s = "a" * n; s.gsub(/a/) { s[-1] = "a"; "x" }.size }
              r << t { s = "a" * n; s.scan(/a/) { s[-1] = "a" }.size }
              r << t { s = "a" * n; s.gsub!(/a/) { s[-1] = "b"; "x" } }
              r << t { s = "a" * n; s.gsub("a") { s[-1] = "b"; "x" } }
              r << t { s = "a" * n; s.gsub(/a/, Hash.new { s[-1] = "b"; "x" }) }
              r << t { s = "a" * n; s.gsub("a", Hash.new { s[-1] = "b"; "x" }) }
              r << t { s = "a" * n; s.gsub(/a/) { s.force_encoding(Encoding::BINARY); "x" } }
              r << t { s = "a" * n; s.scan(/a/) { s.force_encoding(Encoding::BINARY) } }
              [["a ", nil], ["a,", ","], ["a,", /,/], ["a", ""]].each do |unit, sep|
                r << t { s = unit * n; s.split(sep) { s[-1] = "b" } }
                r << t { s = unit * n; s.split(sep) { s.force_encoding(Encoding::BINARY) } }
              end
            end
            # `sub` works on a copy; `sub!` checks, with a block, a Hash, a String pattern.
            r << t { s = +"aaaa"; [s.sub(/a/) { s[1] = "b"; "x" }, s] }
            r << t { s = +"aaaa"; s.sub!(/a/) { s[1] = "a"; "x" }; s }
            r << t { s = +"aaaa"; s.sub!("a") { s[1] = "b"; "x" }; s }
            r << t { s = +"aaaa"; s.sub!(/a/, Hash.new { s[1] = "b"; "x" }); s }
            # A chilled literal is snapshotted, a frozen String needs none.
            r << t { s = "abc"; s.gsub(/b/) { s[0] = "q"; "B" } }
            r << t { s = "x".freeze; s.gsub(/x/) { "y" } }
            r << t { s = +"abc"; s.gsub(/b/) { s.replace("qbc"); "B" } }
            # The split separator: checked after each field its search found, not
            # after the trailing one; the receiver after every field.
            r << t { sep = +","; a = []; "a,b,c".split(sep) { a << _1; sep[0] = ";" if _1 == "c" }; a }
            r << t { sep = +","; a = []; "a,b,c".split(sep) { a << _1; sep[0] = ";" if _1 == "b" }; a }
            r << t { sep = +","; a = []; "a,b,c,,".split(sep, -1) { a << _1; sep[0] = ";" if _1 == "" }; a }
            r << t { sep = +","; a = []; "a,b,c".split(sep, 2) { a << _1; sep[0] = ";" }; a }
            r << t { sep = +","; "a,b,c".split(sep) { sep.force_encoding(Encoding::BINARY) } }
            r << t { s = +"abc"; a = []; s.split(/b/) { a << _1; s[0] = "q" if _1 == "c" }; a }
            r << t { s = +"a,b,c"; o = Object.new; o.define_singleton_method(:to_str) { s[0] = "z"; "," }; a = []; s.split(o) { a << _1 }; [a, s] }
            # `each_line`'s separator, likewise; the receiver is never checked.
            r << t { sep = +","; a = []; "a,b,c".each_line(sep) { a << _1; sep[0] = ";" }; a }
            r << t { sep = +","; a = []; "a,b,c".each_line(sep) { a << _1; sep[0] = ";" if _1 == "c" }; a }
            r << t { sep = +","; a = []; "a,b,c,".each_line(sep, chomp: true) { a << _1; sep[0] = ";" if _1 == "c" }; a }
            r << t { sep = +","; a = []; "a,b,c".each_line(sep) { a << _1; sep.force_encoding(Encoding::BINARY) }; a }
            r << t { sep = +"\n"; a = []; "a\nb\r\n".each_line(sep, chomp: true) { a << _1; sep[0] = ";" if _1 == "b" }; a }
            r << t { sep = +""; a = []; "a\n\nb\n\nc".each_line(sep) { a << _1; sep << ";" }; a }
            r << t { o = Object.new; sep = +","; o.define_singleton_method(:to_str) { sep }; a = []; "a,b,c".each_line(o) { a << _1; sep[0] = ";" }; a }
            r << t { s = +"a\nb\nc"; a = []; s.each_line { a << _1; s[0] = "z" }; [a, s] }
            # `scrub`.
            r << t { s = "\xFFabc\xE3\x80".dup.force_encoding("UTF-8"); s.scrub { s.setbyte(1, 0x78); "?" } }
            r << t { s = "\xFFabc\xE3\x80".dup.force_encoding("UTF-8"); s.scrub { s.setbyte(1, 0x61); "?" } }
            r << t { s = "\xFFabc\xE3\x80".dup.force_encoding("UTF-8"); s.scrub { s.force_encoding("BINARY"); "?" } }
            r << t { s = "\x00\xD8\x42\x30".dup.force_encoding(Encoding::UTF_16LE); s.scrub { s.setbyte(2, 0x43); "?\x00".dup.force_encoding("UTF-16LE") } }
            r << t { s = "\xFF" + "a" * 100 + "\xFF"; s.scrub! { s.setbyte(1, 0x62); "?" }; s.size }
            r
            "##,
        r#"[[RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [:ok, 4], [:ok, 4], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [:ok, ["xaaa", "abaa"]], [:ok, "xaaa"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [:ok, "y"], [RuntimeError, "string modified"], [:ok, ["a", "b", "c"]], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [:ok, [["z", "b", "c"], "z,b,c"]], [RuntimeError, "string modified"], [:ok, ["a,", "b,", "c"]], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [:ok, ["a\n\n", "b\n\n", "c"]], [RuntimeError, "string modified"], [:ok, [["a\n", "b\n", "c"], "z\nb\nc"]], [RuntimeError, "string modified"], [:ok, "?abc?"], [RuntimeError, "string modified"], [RuntimeError, "string modified"], [RuntimeError, "string modified"]]"#,
    );
}

/// `each_codepoint` walks a receiver that is its bytes (7-bit, or in a
/// single-byte encoding) as `each_byte` does, reading what the block
/// left (`rb_str_enumerate_bytes`); any other over its codepoints on
/// entry (#2443).
#[test]
fn each_codepoint_of_single_byte_receivers_reads_them_live() {
    run_test_once(
        r##"
            r = []
            s = +"abc"; a = []; s.each_codepoint { a << _1; s.replace("xyz" * 2) }; r << a
            s = +"abc"; a = []; s.each_codepoint { a << _1; s.replace("xy") }; r << a
            s = +"aéc"; a = []; s.each_codepoint { a << _1; s.replace("xyz" * 2) }; r << a
            s = "abc".b; a = []; s.each_codepoint { a << _1; s.replace("\xff\xfe".b) }; r << a
            s = "ab\xff".dup.force_encoding("ISO-8859-1"); a = []; s.each_codepoint { a << _1; s << "!" if a.size < 4 }; r << a
            r
            "##,
    );
}

/// `@ivar =` on a chilled String warns as `instance_variable_set` does
/// (`rb_ivar_set` runs the chilled check), from the interpreter, from
/// JIT-compiled code (the frozen guard deoptimizes on a chilled
/// receiver too) and through `attr_writer` (#2445).
#[test]
fn ivar_assignment_on_a_chilled_string_warns() {
    run_test_once(
        r##"
            msgs = []
            Warning.singleton_class.alias_method(:__orig_warn, :warn)
            Warning.define_singleton_method(:warn) { |m, category: nil| msgs << [m.sub(/\A.*?:(\d+):/, '\1:'), category] }
            Warning[:deprecated] = true
            z = "x"
            z.instance_eval { @a = 1 }
            y = :sym.to_s
            y.instance_eval { @b = 2 }
            class String
              def __set_c(v) = @c = v
              attr_writer :__d
            end
            ivars = []
            30.times do |i|
              s = "lit"
              s.__set_c(i)
              s.__d = i
              s.__set_c(i)
              ivars << s.instance_variables
            end
            f = "frozen".freeze
            e = (f.instance_eval { @a = 1 } rescue $!.class)
            Warning.singleton_class.alias_method(:warn, :__orig_warn)
            Warning[:deprecated] = false
            [msgs.tally, z.instance_variables, y.instance_variables, ivars.uniq, e]
            "##,
    );
}

/// The chilled-mutation warnings name where the mutation happened and
/// go through `Warning.warn` with the `:deprecated` category (#2441).
#[test]
fn chilled_warnings_carry_the_location() {
    run_test_once(
        r##"
            msgs = []
            Warning.singleton_class.alias_method(:__orig_warn, :warn)
            Warning.define_singleton_method(:warn) { |m, category: nil| msgs << [m.sub(/\A.*?:(\d+):/, '\1:'), category] }
            Warning[:deprecated] = true
            x = "lit"
            x << "y"
            y = :sym.to_s
            y << "z"
            def m(s) = s.concat("q")
            m("abc")
            z = "w"
            def z.foo; end
            w = "v"
            w.singleton_class
            Warning.singleton_class.alias_method(:warn, :__orig_warn)
            Warning[:deprecated] = false
            msgs
            "##,
    );
}

/// Methods that CRuby runs on a copy of the receiver taken before
/// the arguments' `to_str` / `to_int` (`tr`, `tr_s`, `delete`,
/// `squeeze`, `lines`, `each_line`), and those that convert first and
/// then read the receiver as it is (`[]`, `slice!`, `byteindex`,
/// `byterindex`, `start_with?`, `end_with?`, `crypt`, `scrub` with a
/// `to_str` replacement), when the conversion changes the receiver
/// (#2442).
#[test]
fn conversion_before_or_after_reading_the_receiver() {
    run_test_once(
        r##"
            def t; [:ok, yield]; rescue Exception => e; [e.class, e.message]; end
            def conv(m, v, &b) = Object.new.tap { |o| o.define_singleton_method(m) { b.(); v } }
            r = []
            s = "abc" * 100; r << t { s.tr(conv(:to_str, "a") { s.replace("q") }, "x").size }
            s = "abc" * 100; r << t { s.tr("a", conv(:to_str, "x") { s.replace("q") }).size }
            s = "abc" * 100; r << t { s.tr_s(conv(:to_str, "a") { s.replace("q") }, "x").size }
            s = "abc" * 100; r << t { s.delete(conv(:to_str, "b") { s.replace("q") }).size }
            s = "abc" * 100; r << t { s.squeeze(conv(:to_str, "b") { s.replace("q") }).size }
            s = "abc" * 100; r << t { s.lines(conv(:to_str, "b") { s.replace("q") }).size }
            s = "abc" * 100; r << t { s.each_line(conv(:to_str, "b") { s.replace("q") }).to_a.size }
            s = "abc" * 100; r << t { a = []; s.each_line(conv(:to_str, "b") { s.replace("q") }) { a << _1 }; a.size }
            s = "abc" * 100; r << t { [s.slice!(2, conv(:to_int, 5) { s.replace("q") }), s.size] }
            s = "abc" * 100; r << t { [s.slice!(conv(:to_int, 5) { s.replace("qwertyu") }), s] }
            s = "abc" * 100; r << t { [s.slice!(conv(:to_int, 1) { s.replace("qwertyu") }, 2), s] }
            s = "abcé" * 100; r << t { [s.slice!(conv(:to_int, 1) { s.replace("qwértyu") }, 2), s] }
            s = "abc" * 100; r << t { s.slice!(0..1, 1) }
            s = "abc" * 100; r << t { s[2, conv(:to_int, 5) { s.replace("q") }] }
            s = "abc" * 100; r << t { s[conv(:to_int, 1) { s.replace("qwertyu") }, 2] }
            s = "abc" * 100; r << t { s[conv(:to_int, 5) { s.replace("q") }] = "z"; s }
            s = +"q"; r << t { s[-5] = "z" }
            s = +"ab"; r << t { s[/a/, 3] = "z" }
            s = +"ab"; r << t { s[/a(b)/, -3] = "z" }
            [-2, 0, 1, 5, 299, -299].each do |off|
              s = "abc" * 100; r << t { s.byteindex("b", conv(:to_int, off) { s.replace("qb") }) }
              s = "abc" * 100; r << t { s.byteindex(/b/, conv(:to_int, off) { s.replace("qb") }) }
              s = "abc" * 100; r << t { s.byterindex("b", conv(:to_int, off) { s.replace("qb") }) }
              s = "abc" * 100; r << t { s.byterindex(/b/, conv(:to_int, off) { s.replace("qb") }) }
              s = +"qb"; r << t { s.byterindex("b", conv(:to_int, off) { s.replace("abc" * 100) }) }
              s = +"qb"; r << t { s.byteindex("b", conv(:to_int, off) { s.replace("abc" * 100) }) }
            end
            s = "abc" * 100; r << t { s.start_with?(conv(:to_str, "q") { s.replace("qwe") }) }
            s = "abc" * 100; r << t { s.end_with?(conv(:to_str, "e") { s.replace("qwe") }) }
            s = "abc" * 100; r << t { s.crypt(conv(:to_str, "ab") { s.replace("qwe") }) }
            s = ("a\xFFb" * 2).force_encoding("UTF-8"); r << t { s.scrub(conv(:to_str, "?") { }) }
            s = ("a\xFFb" * 2).force_encoding("UTF-8"); r << t { s.scrub(conv(:to_str, "?") { s.replace("zz") }) }
            s = ("a\xFFb" * 2).force_encoding("UTF-8"); r << t { s.scrub!(conv(:to_str, "?") { }); s }
            s = ("a\xFFb" * 2).force_encoding("UTF-8"); r << t { s.scrub(Object.new) }
            r
            "##,
    );
}

/// The copy `tr` / `delete` / `lines` walk is made before the
/// arguments' `to_str` runs, and is held only by the builtin: a
/// collection in the conversion must not free it.
#[test]
fn receiver_copy_survives_gc_in_to_str() {
    run_test_once(
        r##"
            def conv(v) = Object.new.tap { |o| o.define_singleton_method(:to_str) { GC.start; v } }
            r = []
            3.times do
              s = "abc" * 50
              r << s.tr(conv("a"), conv("x")).size
              r << s.tr_s(conv("a"), "x").size
              r << s.delete(conv("b")).size
              r << s.squeeze(conv("c")).size
              r << s.lines(conv("b")).size
              r << s.each_line(conv("b")).to_a.last
            end
            r
            "##,
    );
}

/// `String#[]=`, `setbyte` and `bytesplice` refuse a frozen receiver where
/// CRuby's do (`str_modify_keep_cr`, their last step before the store):
/// after the index, the replacement and their encodings are accepted. A
/// frozen receiver with a bad index or replacement gets that error, not
/// FrozenError.
#[test]
fn frozen_receiver_is_refused_after_the_arguments() {
    run_test(
        r##"
        class FrozenAsetConv; def to_str = "x"; end
        class FrozenAsetBadConv; def to_str = 1; end
        bin = "\xff".b
        attempts = [
          ->(s) { s[0] = "x" }, ->(s) { s[-3] = "x" }, ->(s) { s[3] = "x" },
          ->(s) { s[4] = "x" }, ->(s) { s[-4] = "x" }, ->(s) { s[2**62] = "x" },
          ->(s) { s[2**70] = "x" }, ->(s) { s[9.5] = "x" }, ->(s) { s[nil] = "x" },
          ->(s) { s[:a] = "x" }, ->(s) { s[0] = 1 }, ->(s) { s[0] = nil },
          ->(s) { s[0] = FrozenAsetConv.new }, ->(s) { s[0] = FrozenAsetBadConv.new },
          ->(s) { s[9] = 1 }, ->(s) { s[0] = bin }, ->(s) { s[9] = bin },
          ->(s) { s[0, 1] = "x" }, ->(s) { s[9, 1] = "x" }, ->(s) { s[-9, 1] = "x" },
          ->(s) { s[0, -1] = "x" }, ->(s) { s[0, 1] = 1 }, ->(s) { s[nil, 1] = "x" },
          ->(s) { s[0..1] = "x" }, ->(s) { s[9..10] = "x" }, ->(s) { s[-9..1] = "x" },
          ->(s) { s[0..1] = 1 },
          ->(s) { s["い"] = "x" }, ->(s) { s["z"] = "x" }, ->(s) { s["い"] = 1 },
          ->(s) { s[/い/] = "x" }, ->(s) { s[/z/] = "x" }, ->(s) { s[/(い)/, 1] = "x" },
          ->(s) { s[/(い)/, 5] = "x" }, ->(s) { s[/(z)/, 1] = "x" }, ->(s) { s[/い/] = 1 },
          ->(s) { s.send(:[]=, 9, "x") }, ->(s) { s.[]=(9, "x") },
          ->(s) { s.setbyte(0, 1) }, ->(s) { s.setbyte(99, 1) }, ->(s) { s.setbyte(0, nil) },
          ->(s) { s.bytesplice(0, 3, "x") }, ->(s) { s.bytesplice(99, 1, "x") },
          ->(s) { s.bytesplice(1, 1, "x") }, ->(s) { s.bytesplice(0, 3, 1) },
          ->(s) { s.insert(9, "x") }, ->(s) { s.slice!(9) },
        ]
        out = []
        attempts.each do |f|
          [-> { "あいう".freeze }, -> { +"あいう" }].each do |make|
            s = make.call
            out << begin
              f.(s)
              s
            rescue Exception => e
              [e.class, e.message]
            end
          end
        end
        out
        "##,
    );
}

/// `s[regexp, name] = val` takes the capture by name, a String or a
/// Symbol, and a group that took no part in the match is reported with
/// its number.
#[test]
fn index_assign_by_regexp_and_group_name() {
    run_test(
        r##"
        attempts = [
          ->(s) { s[/(?<n>b)/, "n"] = "X" }, ->(s) { s[/(?<n>b)/, :n] = "X" },
          ->(s) { s[/(?<n>b)/, "q"] = "X" }, ->(s) { s[/(?<n>z)/, "q"] = "X" },
          ->(s) { s[/(?<n>z)/, "n"] = "X" }, ->(s) { s[/(?<n>z)|(?<n>c)/, "n"] = "X" },
          ->(s) { s[/a(?<n>z)?/, "n"] = "X" }, ->(s) { s[/a(?<n>z)?(?<n>y)?/, "n"] = "X" },
          ->(s) { s[/a(?<m>z)?(?<n>y)?/, :n] = "X" }, ->(s) { s[/(?<n>b)(?<m>c)/, :m] = "X" },
          ->(s) { s[/a(z)?/, 1] = "X" }, ->(s) { s[/a(z)?(y)?/, -1] = "X" },
          ->(s) { s[/(b)/, "1"] = "X" },
        ]
        attempts.map do |f|
          s = +"abcabc"
          begin
            f.(s)
            [s, $~ && $~[0]]
          rescue IndexError, TypeError => e
            [e.class, e.message]
          end
        end
        "##,
    );
}

#[test]
fn numbers_in_a_string_are_preceded_by_c_spaces_only() {
    // #2787: `ISSPACE` (space, `\t` … `\r`) and not Unicode's
    // `White_Space`; nothing but a digit or a base prefix after the
    // sign.
    run_test_once(
        r##"
        ws = ["\u00A0", "\u3000", "\u0085", "\u2028", " ", "\t", "\n", "\v", "\f", "\r", "\x1c"]
        res = ws.map do |w|
          [(w + "12").to_i, (w + "12").to_i(0), (w + "-1f").to_i(16), (w + "ff").hex, (w + "0x1f").hex,
           (w + "17").oct, (w + "0b11").oct, (w + "3/4").to_r, (w + "-12").to_r, (w + "1.5").to_f,
           (w + "123456789012345678901234567890").to_i]
        end
        signs = ["- 12", "+ 12", "-\t12", "- -12", "--12", "-+12", "0x 1f", "0x-1f", "- 0x1f", "0 12", "0b 1", "-_12", "1__2"]
        res << signs.map { |s| [s.to_i, s.to_i(0), s.to_i(16), s.hex, s.oct, s.to_r] }
        res << ["- 123456789012345678901234567890".to_i, "-123456789012345678901234567890".to_i,
                "- ffffffffffffffffffffffff".hex, "- 7777777777777777777777777777".oct]
        res
        "##,
    );
}

#[test]
fn kernel_number_conversions_trim_c_spaces_only() {
    // #2787 for `Integer()` / `Float()` / `Rational()` / `Complex()`:
    // a Unicode space around the number is refused, and the message
    // quotes the string as `#inspect` writes it.
    run_test_once(
        r##"
        f = ->(&b) { begin; b.call; rescue ArgumentError, ZeroDivisionError => e; e.class; end }
        ws = ["\u00A0", "\u3000", "\u0085", " ", "\t", "\n", "\v", "\f", "\r"]
        res = ws.map do |w|
          [f.() { Integer(w + "12") }, f.() { Integer("12" + w) }, f.() { Integer(w + "1f", 16) },
           f.() { Float(w + "1.5") }, f.() { Float("1.5" + w) },
           f.() { Rational(w + "1/3") }, f.() { Rational("1/3" + w) },
           f.() { Complex(w + "1+2i") }, f.() { Complex("1+2i" + w) },
           Integer(w + "12", exception: false), Float("1.5" + w, exception: false)]
        end
        m = ->(&b) { begin; b.call; rescue ArgumentError => e; e.message; end }
        res << [m.() { Integer("a\"b") }, m.() { Integer("1\t2") }, m.() { Float("x\ny") }, m.() { Float("1\0") },
                m.() { Float("--12") }, m.() { Float("-+12") }, m.() { Rational("1 /2") }, m.() { Complex("a\e") },
                m.() { Complex("1/-3") }, m.() { Complex("1 +2i") }, m.() { Integer("0x1f", 10) }, m.() { Integer("0b", 2) }]
        # A prefix of another base is digits of the given one.
        res << [Integer("0b11", 16), Integer("0b", 16), Integer("0d7", 16), Integer("0o7", 36), Integer(" 0B11 ", 16),
                Integer("0x1f", 16), Integer("0b11", 2), Integer("0o17", 8), Integer("0d19", 10)]
        res << [format("%d", " 12 "), (format("%d", "\u00A012") rescue :err), (format("%f", "\u30001.5") rescue :err)]
        res
        "##,
    );
}

#[test]
fn casecmp_p_folds_each_side_in_its_own_encoding() {
    // #2788: `str_casecmp_p` is `downcase(:fold)` of each side, then
    // `eql?` — so an ASCII-only side of another encoding meets a
    // folded one, and a single-byte encoding folds through its own
    // case map.
    run_test_once(
        r##"
        e = ->(s, enc) { s.b.force_encoding(enc) }
        res = []
        res << ["ß".casecmp?("ss".b), "ss".b.casecmp?("ß"), "k".b.casecmp?("\u212A"), "\u212A".casecmp?("K".b),
                "ß".casecmp?("SS".encode("US-ASCII")), "SS".encode("US-ASCII").casecmp?("ß"), "ß".casecmp?("sz".b),
                "ﬁ".casecmp?("FI".b), "ß".b.casecmp?("ss"), "é".casecmp?("É".b), "é".b.casecmp?("É".b)]
        %w[ISO-8859-1 ISO-8859-2 ISO-8859-15 Windows-1252 Windows-1253 ISO-8859-7 BINARY US-ASCII].each do |enc|
          a = e.("ab\xE9", enc); b = e.("AB\xC9", enc)
          res << [a.casecmp?(b), b.casecmp?(a), e.("\xDF", enc).casecmp?(e.("ss", enc)), e.("ss", enc).casecmp?(e.("\xDF", enc)),
                  e.("\xDF", enc).casecmp?("SS"), e.("\xF2", enc).casecmp?(e.("\xF3", enc)), a.casecmp?("ab"), a.casecmp?("ABé")]
        end
        # EUC-JP / Shift_JIS / UTF-16 pairs, and pairs with no common encoding.
        res << [e.("\xA3\xC1", "EUC-JP").casecmp?(e.("\xA3\xE1", "EUC-JP")), e.("\x82\x60", "Shift_JIS").casecmp?(e.("\x82\x81", "Shift_JIS")),
                "Ab".encode("UTF-16LE").casecmp?("aB".encode("UTF-16LE")), "ß".encode("UTF-16LE").casecmp?("SS".encode("UTF-16LE")),
                "a".encode("UTF-16LE").casecmp?("A"), "é".casecmp?(e.("\xE9", "ISO-8859-1")), "".casecmp?("".encode("UTF-16LE"))]
        # A broken side is refused with the case-mapping wording, the receiver first.
        m = ->(&b) { begin; b.call; rescue ArgumentError => x; x.message; end }
        res << [m.() { "ab".casecmp?("ab\xFFc") }, m.() { "ab\xFF".casecmp?("ab") }, m.() { "".casecmp?("\xFF") },
                m.() { "a".casecmp?(e.("\x81", "Shift_JIS")) }, m.() { "\xFF".b.casecmp?("\xFF".b) },
                m.() { e.("a\xFF", "US-ASCII").casecmp?("A\xFF".b) }, m.() { "a".casecmp?(e.("A\xFF", "US-ASCII")) }]
        res << [:ß.casecmp?(:SS), :é.casecmp?(:É), :a.casecmp?("a")]
        res
        "##,
    );
}

#[test]
fn chomp_answers_a_string_and_takes_a_wide_newline_separator() {
    // #2789: `chomp(nil)` (and a chomp that removes nothing) answers a
    // String for an instance of a subclass; a separator that is the one
    // character "\n" in its own encoding is the default chomp, not
    // checked against the receiver's encoding.
    run_test_once(
        r##"
        d = ->(s) { [s.class, s.encoding.name, s.unpack1("H*")] }
        MyChompS = Class.new(String) { attr_accessor :x }
        m = MyChompS.new("abc\n"); m.x = 1
        res = []
        res << [d.(m.chomp(nil)), m.chomp(nil).instance_variables, m.chomp(nil).equal?(m), d.(m.chomp), d.(m.chomp("x")),
                m.chomp("x").equal?(m), d.(m.chomp("\xFF")), d.(MyChompS.new("").chomp(nil)), d.(MyChompS.new("").chomp("")),
                "abc\n".freeze.chomp(nil).frozen?, "abc".freeze.chomp("x").frozen?]
        wide = %w[UTF-16LE UTF-16BE UTF-32LE UTF-32BE]
        recvs = ["abc\n", "abc\r\n", "abc\r", "abc", "abc\n\n", "\n", "a"]
        wide.each do |w|
          nl = "\n".encode(w)
          res << recvs.map { |r| d.(r.chomp(nl)) }
          res << recvs.map { |r| x = r.dup; [x.chomp!(nl)&.unpack1("H*"), x.unpack1("H*")] }
          res << recvs.map { |r| d.(r.encode("EUC-JP").chomp(nl)) }
          res << recvs.map { |r| d.(r.encode(w).chomp("\n")) } << recvs.map { |r| d.(r.encode(w).chomp) }
          res << wide.map { |w2| d.("abc\r\n".encode(w2).chomp(nl)) }
          # Any other separator still has to meet the receiver.
          res << ["c\n", "\r", "\r\n", "\n\n"].map { |sp| ("abc\n".chomp(sp.encode(w)) rescue $!.class) }
          res << d.("abc".chomp("".encode(w)))
        end
        # A terminator of a UTF-16 receiver sits on a code unit.
        res << d.("abc\n\x00".b.force_encoding("UTF-16LE").chomp) << d.("a\x00\n\x00\x00".b.force_encoding("UTF-16LE").chomp("\n"))
        res
        "##,
    );
}

#[test]
fn chomp_under_a_nil_or_wide_record_separator() {
    run_test_once(
        r##"
        $VERBOSE = nil
        d = ->(s) { [s.class, s.encoding.name, s.unpack1("H*")] }
        m = Class.new(String).new("abc\n")
        res = []
        begin
          $/ = nil
          res << [d.(m.chomp), "abc\n".chomp, "abc\n".dup.chomp!]
          $/ = "\n".encode("UTF-16LE")
          res << [d.(m.chomp), "abc\r\n".chomp, "abc\n".dup.chomp!]
        ensure
          $/ = "\n"
        end
        res
        "##,
    );
}

#[test]
fn tr_that_translates_nothing_keeps_the_receivers_encoding() {
    // #2790: `tr_trans` gives its copy of the receiver the negotiated
    // encoding only when it translated a character.
    run_test_once(
        r##"
        d = ->(s) { [s.class, s.encoding.name, s.unpack1("H*"), s.ascii_only?] }
        e = ->(s, enc) { s.b.force_encoding(enc) }
        euc = "あ".encode("EUC-JP"); sjis = "あ".encode("Shift_JIS"); l1 = e.("\xE9", "ISO-8859-1")
        res = []
        recvs = ["abc".b, "abc".encode("US-ASCII"), "abc".encode("ISO-8859-1"), "abc", "abc".encode("EUC-JP"), "aabbcc".b]
        recvs.each do |r|
          res << [d.(r.tr("あ", "a")), d.(r.tr("x", "é")), d.(r.tr("x-z", "あ-う")), d.(r.tr(euc, "a")), d.(r.tr("x", euc)),
                  d.(r.tr(sjis, sjis)), d.(r.tr("x", l1)), d.(r.tr("\xE9".b, "x")), d.(r.tr("^あ", "x")),
                  d.(r.tr_s("あ", "a")), d.(r.tr_s(euc, "a")), d.(r.tr_s(sjis, sjis)), d.(r.tr_s("\xE9".b, "x")),
                  # A translated character moves the encoding, also one translated to itself.
                  d.(r.tr("a", "é")), d.(r.tr("aあ", "a")), d.(r.tr("a", euc)), d.(r.tr("a-c", "あ")), d.(r.tr_s("a", "é")),
                  d.(r.tr_s("aあ", "a")), d.(r.tr_s("b", euc)),
                  # `#tr_s` whose replacement alone moved the encoding.
                  d.(r.tr_s("x", "é")), d.(r.tr_s("x", euc))]
          res << [r.dup.tr!("あ", "a"), r.dup.tr!("x", "é"), r.dup.tr!(euc, "a"), r.dup.tr_s!("あ", "a"),
                  d.(r.dup.tr!("a", "é")), d.(r.dup.tr_s!("a", "é")), d.(r.dup.tr!("a", euc))]
        end
        my = Class.new(String)
        res << d.(my.new("abc").tr("あ", "a")) << d.(my.new("abc").force_encoding("BINARY").tr("あ", "a")) << d.(my.new("abc").tr("a", "あ"))
        res << d.("".b.tr("あ", "a")) << d.("abc".freeze.tr("あ", "a")) << "abc".freeze.tr("あ", "a").frozen?
        res
        "##,
    );
}

#[test]
fn scan_empty_string_pattern_steps_by_character() {
    // #2791: an empty String pattern of any encoding matches in front
    // of every character and at the end, also in UTF-16 / UTF-32.
    run_test_once(
        r##"
        res = []
        recvs = ["abc", "aあb", "\u{1F600}x", ""]
        pats = ["", "".b, "".encode("US-ASCII"), "".encode("EUC-JP"), "".encode("UTF-16LE"), "".encode("UTF-16BE"), "".encode("UTF-32LE")]
        %w[UTF-16LE UTF-16BE UTF-32LE UTF-32BE UTF-8 EUC-JP Shift_JIS BINARY].each do |enc|
          recvs.each do |r|
            s = (r.encode(enc) rescue next)
            pats.each do |pt|
              acc = []
              s.scan(pt) { |m| acc << [m.encoding.name, m.bytesize, $~.begin(0), $~.end(0), $~.byteoffset(0), $~.pre_match.bytesize] }
              res << [s.scan(pt).size, s.scan(pt).map { |x| x.encoding.name }.uniq, acc]
            end
          end
        end
        # Any other pattern still has to meet the receiver.
        res << ("abc".encode("UTF-16LE").scan("b") rescue $!.class) << "abc".encode("UTF-16LE").scan("b".encode("UTF-16LE")).size
        res
        "##,
    );
}

#[test]
fn tr_with_an_empty_replacement_refuses_a_broken_receiver() {
    // #2805: `tr(set, "")` is `delete(set)`, whose walk decodes every
    // character outside ASCII.
    run_test_once(
        r##"
        res = []
        a = "a\xE9".dup.force_encoding("US-ASCII")
        [["b", ""], ["^b", ""], ["b", "c"], ["a", ""]].each do |from, to|
          %i[tr tr_s tr! tr_s!].each do |m|
            r = begin
              x = a.dup.send(m, from, to)
              x && x.unpack1("H*")
            rescue ArgumentError => e
              e.message
            end
            res << [m, from, to, r]
          end
        end
        # a bad set is reported first, then a frozen receiver
        res << (a.tr("z-a", "") rescue $!.message)
        res << (a.dup.freeze.tr!("b", "") rescue $!.class.name)
        # not broken in these
        res << a.b.tr("b", "").unpack1("H*")
        res << a.dup.force_encoding("ISO-8859-1").tr("a", "").unpack1("H*")
        res
        "##,
    );
}

#[test]
fn empty_receiver_reads_each_set_in_its_own_encoding() {
    // #2803: against an empty receiver no set is incompatible; each is
    // still parsed, in its own encoding.
    run_test_once(
        r##"
        res = []
        sets = ["aあ", "あ", "^あ", "あ-ん", "あ".encode("EUC-JP"), "\xE9".b,
                "a".encode("UTF-16LE"), "あ".encode("UTF-16LE"), "", "a"]
        %w[UTF-8 US-ASCII ASCII-8BIT EUC-JP Shift_JIS ISO-8859-1 UTF-16LE UTF-32BE].each do |e|
          recv = "".dup.force_encoding(e)
          sets.each do |set|
            r = %i[squeeze squeeze! count strip lstrip rstrip strip!].map do |m|
              x = recv.dup.send(m, set)
              x.is_a?(String) ? [x.encoding.name, x.bytesize, x.class.name] : x
            end
            res << r
          end
          res << recv.count("あ", "あ".encode("EUC-JP")) << recv.squeeze("a", "あ").encoding.name
        end
        # a bad set is still an error, read as its own encoding has it
        bad = ["z-a", "z-a".encode("UTF-16LE"), "\xA4".dup.force_encoding("EUC-JP"), "\xFF"]
        ["", "".b, "".encode("EUC-JP"), "".encode("UTF-16LE")].each do |recv|
          bad.each do |set|
            %i[squeeze squeeze! count strip].each do |m|
              res << (recv.dup.send(m, set) rescue [$!.class.name, $!.message])
            end
            res << (recv.count("あ".encode("EUC-JP"), set) rescue [$!.class.name, $!.message])
          end
        end
        # the sets are converted and read before a frozen receiver is refused
        res << ("".freeze.squeeze!("あ".encode("EUC-JP")) rescue $!.class.name)
        res << ("".freeze.squeeze!("z-a") rescue $!.class.name)
        res << ("".squeeze(1) rescue $!.class.name) << ("".count(nil) rescue $!.class.name)
        o = Object.new
        def o.to_str = "あ".encode("EUC-JP")
        res << "".count(o) << "".squeeze(o) << "".strip(o)
        # a receiver that holds a character of its own still refuses
        res << ("あ".encode("EUC-JP").count("あ") rescue $!.class.name)
        res << ("あ".encode("EUC-JP").squeeze("あ") rescue $!.class.name)
        res << ("あ".encode("EUC-JP").strip("あ") rescue $!.class.name)
        res
        "##,
    );
}

#[test]
fn lines_of_an_empty_receiver_do_not_look_at_the_separator() {
    // #2814: `rb_str_enumerate_lines` leaves an empty receiver before
    // the separator is converted, checked or transcoded.
    run_test_once(
        r##"
        res = []
        seps = [1, :a, true, "", "\n", "a", "あ", "a".encode("UTF-16LE"), "\xE9".b, Object.new]
        %w[UTF-8 US-ASCII ASCII-8BIT EUC-JP UTF-16LE UTF-32BE UTF-16 UTF-32 UTF-7 ISO-2022-JP CP50221].each do |e|
          s = "".dup.force_encoding(e)
          a = []
          res << s.lines << s.lines(chomp: true) << s.each_line.to_a << s.each_line { |l| a << l }.equal?(s) << a
          seps.each do |sep|
            res << s.lines(sep) << s.lines(sep, chomp: true) << s.each_line(sep).to_a
          end
          # nil makes the receiver one line, empty or not
          res << s.lines(nil).map { |l| [l.encoding.name, l.bytesize] }
          res << s.each_line(nil).to_a.size
        end
        begin
          old = $/
          $/ = nil
          res << "".lines << "".dup.force_encoding("UTF-7").lines.size
        ensure
          $/ = old
        end
        # a receiver that holds something still converts its separator
        res << ("a".lines(1) rescue $!.class.name) << ("a".lines(:a) rescue $!.class.name)
        res << "a".dup.force_encoding("UTF-7").lines(nil).map { |l| [l.encoding.name, l.unpack1("H*")] }
        res << "a".encode("UTF-16").lines(nil).map { |l| [l.encoding.name, l.unpack1("H*")] }
        res
        "##,
    );
}

#[test]
fn encode_an_empty_string_of_a_bom_encoding_and_ascii_into_one() {
    // #2814: no bytes, no BOM to miss. #2827: 7-bit text of US-ASCII or
    // BINARY goes into the BOM-writing UTF-16 / UTF-32.
    run_test_once(
        r##"
        res = []
        d = ->(s) { [s.encoding.name, s.unpack1("H*"), s.class.name] }
        %w[UTF-16 UTF-32].each do |e|
          s = "".dup.force_encoding(e)
          %w[UTF-8 UTF-16LE UTF-32BE UTF-16 UTF-32 EUC-JP ASCII-8BIT US-ASCII Shift_JIS ISO-2022-JP].each do |to|
            res << d[s.encode(to)] << d[s.dup.encode!(to)]
            res << d[s.encode(to, invalid: :replace)] << d[s.encode(to, crlf_newline: true)]
            res << d[s.b.encode(to, e)]
          end
          res << (s.encode("UTF-7") rescue $!.class.name)
          # one that holds something still needs its BOM
          res << ("a".b.force_encoding(e).encode("UTF-8") rescue $!.class.name)
          res << d["a".encode(e).encode("UTF-8")]
          [Encoding::US_ASCII, Encoding::BINARY, Encoding::ISO_8859_1, Encoding::EUC_JP, Encoding::UTF_8].each do |from|
            ["", "a", "a\nb", "ab" * 20].each do |t|
              src = t.dup.force_encoding(from)
              res << d[src.encode(e)] << d[src.dup.encode!(e)]
              res << d[src.encode(e, crlf_newline: true)] << d[src.b.encode(e, from)]
              res << d[src.encode(e, universal_newline: true)]
            end
          end
          res << ("\xE9".b.encode(e) rescue $!.class.name)
          res << ("a\xE9".dup.force_encoding("US-ASCII").encode(e) rescue $!.class.name)
          res << d[Class.new(String).new("a").force_encoding("US-ASCII").encode(e)][0, 2]
        end
        res
        "##,
    );
}

#[test]
fn inspect_prints_the_characters_of_the_print_class() {
    // #2804: `rb_enc_isprint` is the encoding's `Print` class: the space
    // separators, the format characters and the private use area print;
    // controls, line / paragraph separators and unassigned ones do not.
    // #2833: a Symbol holding one that does not print is quoted, as a
    // Hash label and in a Symbol proc too (U+0085 apart, which only
    // `String#inspect` escapes).
    run_test_once(
        r##"
        res = []
        cps = [0x7F, 0x80, 0x85, 0x9F, 0xA0, 0xAD, 0x0378, 0x0600, 0x0605, 0x061C, 0x06DD, 0x070F,
               0x1680, 0x180E, 0x2000, 0x200A, 0x200B, 0x200F, 0x2028, 0x2029, 0x202A, 0x202F,
               0x205F, 0x2060, 0x2064, 0x2065, 0x2066, 0x206F, 0x2FFC, 0x3000, 0x3042, 0xE000,
               0xF8FF, 0xFDD0, 0xFEFF, 0xFFF9, 0xFFFB, 0xFFFC, 0xFFFE, 0xFFFF, 0x1C89, 0x10D40,
               0x110BD, 0x1D173, 0x1F600, 0x1FFFE, 0x2FFFF, 0xE0001, 0xE0020, 0xE01EF, 0xF0000,
               0xFFFFD, 0x10FFFD, 0x10FFFF]
        cps.each do |cp|
          s = [cp].pack("U")
          res << [cp, s.inspect.unpack1("H*"), s.to_sym.inspect.unpack1("H*"), [s].inspect.unpack1("H*")]
          res << "a#{s}b".inspect.unpack1("H*")
          res << { s.to_sym => 1, "a#{s}": 2 }.inspect.unpack1("H*")
          res << "@#{s}".to_sym.inspect.unpack1("H*") << "#{s}?".to_sym.inspect.unpack1("H*")
          res << s.to_sym.to_proc.inspect.sub(/0x\h+/, "").unpack1("H*")
        end
        res << :"a b".to_proc.inspect.sub(/0x\h+/, "") << :+.to_proc.inspect.sub(/0x\h+/, "")
        # the other Unicode encodings ask the same table
        [0x3000, 0x200B, 0xE000, 0x2028, 0x0378].each do |cp|
          s = [cp].pack("U")
          res << s.encode("UTF-16LE").inspect << s.encode("UTF-32BE").inspect
        end
        res << (Integer("\u3000") rescue $!.message.unpack1("H*"))
        res
        "##,
    );
}

#[test]
fn sub_gsub_replacement_whose_to_s_answers_no_string() {
    // #2730: `rb_obj_as_string` renders the object itself, not what its
    // `to_s` answered.
    run_test(
        r##"
        o = Object.new
        def o.to_s = 1
        res = [
          "a-b".gsub("-") { o }, "a-b".sub("-") { o }, "a-b".gsub("-", "-" => o),
          "a-b".gsub(/-/) { o }, "a-b".sub(/-/, "-" => o),
        ].map { |s| s.sub(/0x\h+/, "XX") }
        res << "a-b".gsub("-") { nil } << "a-b".gsub("-", "-" => nil)
        res << "a-b".gsub("-") { :sym } << "a-b".gsub("-", "-" => 12)
        res
        "##,
    );
}

#[test]
fn rindex_with_a_pattern_of_another_encoding() {
    // #2830: an ASCII-only or empty receiver is compatible with any
    // ASCII-compatible pattern, which is then simply not found.
    run_test_once(
        r##"
        euc = "あ".encode("EUC-JP")
        res = [
          "abc".rindex(euc), "".rindex(euc), "abc".rindex("\xE9".b), "".rindex(euc, 0),
          "abc".rindex(euc, 1), "abc".index(euc), "abc".rindex("a".encode("EUC-JP")),
          "abc".rindex("\xE9"), "".rindex("".encode("EUC-JP")), "abc".b.rindex("あ"),
        ]
        res << ("あ".rindex(euc) rescue $!.class)
        res
        "##,
    );
}

#[test]
fn split_of_an_empty_receiver_by_a_wide_separator() {
    // #2831: nothing to split, whatever the separator's encoding.
    run_test_once(
        r##"
        res = []
        %w[UTF-16LE UTF-16BE UTF-32LE UTF-32BE].each do |enc|
          sep = "a".encode(enc)
          res << "".split(sep) << "".split(sep, 2) << "".split(sep, -1) << "".b.split(sep)
          acc = []
          res << "".split(sep) { |x| acc << x } << acc
          res << ("abc".split(sep) rescue $!.class)
        end
        # A separator broken in its own encoding is still refused.
        res << ("".split("\xff".dup.force_encoding("UTF-16LE")) rescue $!.message)
        res << "".split("あ".encode("EUC-JP"))
        res
        "##,
    );
}

#[test]
fn sets_of_another_encoding_on_a_seven_bit_receiver() {
    // #2834: `rb_enc_check` of a 7-bit receiver and a set answers the
    // set's encoding, and the set is read in it: its ASCII members, a
    // range that runs up from one and a `^` still say what matches,
    // and the second byte of a Shift_JIS character is no `a`.
    run_test_once(
        r##"
        res = []
        d = ->(v) { v.is_a?(String) ? [v.encoding.name, v.unpack1("H*")] : v }
        t = ->(&b) { begin; d[b.call]; rescue => e; [e.class.name, e.message.b.unpack1("H*")]; end }
        recvs = %w[EUC-JP ASCII-8BIT UTF-8 US-ASCII].flat_map do |e|
          ["aab", "  a-b  "].map { |s| s.dup.force_encoding(e) }
        end
        sets = ["あ", "^あ", "a-あ", "ん-あ", "あa", "é"].flat_map do |s|
          [s, s.encode("EUC-JP"), s.dup.force_encoding("Shift_JIS"), s.b]
        end
        recvs.each do |r|
          sets.each do |set|
            res << t.() { r.count(set) } << t.() { r.squeeze(set) } << t.() { r.delete(set) }
            res << t.() { r.strip(set) } << t.() { r.count("a-z", set) }
          end
          res << t.() { r.dup.squeeze!("あ") } << t.() { r.dup.delete!("^あ") } << t.() { r.lstrip("^あ") }
        end
        # a receiver with a character of its own is still not compatible
        res << t.() { "あ".encode("EUC-JP").count("あ") } << t.() { "\xE9".b.delete("é") }
        # and a set in an encoding that is not ASCII-compatible never is
        res << t.() { "aab".encode("EUC-JP").count("あ".encode("UTF-16LE")) }
        res
        "##,
    );
}

#[test]
fn lines_of_a_receiver_that_is_not_ascii_compatible() {
    // #2828: the separator is checked against the receiver first; the
    // default one is transcoded into the receiver's encoding; UTF-16 and
    // UTF-32 are split on code units, never inside one; the dummy
    // encodings are bytes.
    run_test_once(
        r##"
        res = []
        encs = true
        h = ->(s, a) { encs &&= a.all? { |l| l.encoding == s.encoding }; a.map { |l| l.unpack1("H*") }.join(",") }
        t = ->(s, &b) { begin; h[s, b.call]; rescue => e; [e.class.name, e.message]; end }
        texts = ["a\nb\n", "a\r\nb\r\n", "a\n\n\nb\n\nc", "\n\na\n", "a\rb\r", "あ\nい", "\r\n\r\n\nx\n\r\n"]
        seps = ["\n", "X", "\r\n", "\n\n"]
        %w[UTF-16LE UTF-32BE].each do |e|
          texts.each do |tx|
            s = tx.encode(e)
            [false, true].each do |ch|
              res << t.(s) { s.lines(chomp: ch) } << t.(s) { s.lines("", chomp: ch) }
              seps.each do |sep|
                res << t.(s) { s.lines(sep.encode(e), chomp: ch) }
                res << t.(s) { l = []; s.each_line(sep.encode(e), chomp: ch) { |x| l << x }; l }
              end
            end
            res << t.(s) { s.lines(nil) } << t.(s) { s.lines("\n") } << t.(s) { s.lines("") }
            res << t.(s) { s.lines(1) } << t.(s) { s.lines(:a) } << t.(s) { s.lines("a".b) }
          end
          # an odd byte at the end is no character, and stays with the last line
          s = ("a\nb\n".encode(e).b + "\n").force_encoding(e)
          res << t.(s) { s.lines } << t.(s) { s.lines("", chomp: true) }
        end
        # the dummy encodings: bytes, with the default separator transcoded into them
        %w[UTF-16 UTF-7 ISO-2022-JP IBM037].each do |e|
          ["a\nb\n", "a\r\nb\r\n", "a\n\n\nb", "aXb%b"].each do |tx|
            [tx.dup.force_encoding(e), (tx.encode(e) rescue nil)].compact.uniq.each do |s|
              [false, true].each do |ch|
                res << t.(s) { s.lines(chomp: ch) } << t.(s) { s.lines("", chomp: ch) }
                ["\n", "X"].each do |sep|
                  res << t.(s) { s.lines(sep.dup.force_encoding(e), chomp: ch) }
                  res << t.(s) { s.lines(sep, chomp: ch) }
                end
              end
              res << t.(s) { s.lines(1) } << t.(s) { s.lines(nil) }
            end
          end
          s = "".dup.force_encoding(e)
          res << t.(s) { s.lines } << t.(s) { s.lines(1) }
        end
        # a separator the receiver is not compatible with, whatever the two hold
        ["a\nb", "あ\nb"].each do |tx|
          %w[UTF-8 EUC-JP US-ASCII ASCII-8BIT].each do |e|
            s = (tx.encode(e) rescue tx.dup.force_encoding(e))
            ["a", "\n", "あ"].each do |sep|
              res << t.(s) { s.lines(sep.encode("UTF-16LE")) } << t.(s) { s.lines(sep.dup.force_encoding("UTF-7")) }
              res << t.(s) { s.lines(sep.dup.force_encoding("ISO-2022-JP")) }
              res << t.(s) { s.lines(sep.dup.force_encoding("EUC-JP")) } << t.(s) { s.lines(sep.b) }
            end
            res << t.(s) { s.lines("".encode("UTF-16LE")) } << t.(s) { s.lines("".dup.force_encoding("UTF-7")) }
          end
        end
        res << encs
        "##,
    );
}

#[test]
fn encode_with_a_decorator_between_encodings_that_are_not_ascii_compatible() {
    // #2829: CRuby takes the receiver to UTF-8 first, so that is the
    // source a missing converter is reported for, and a dummy encoding
    // to itself with a newline decorator is a conversion.
    run_test_once(
        r##"
        res = []
        d = ->(v) { [v.encoding.name, v.unpack1("H*")] }
        t = ->(&b) { begin; d[b.call]; rescue => e; [e.class.name, e.message.b.unpack1("H*")]; end }
        encs = %w[UTF-16LE UTF-32BE UTF-16 UTF-7 ISO-2022-JP IBM037 UTF-8]
        opts = [{ crlf_newline: true }, { universal_newline: true }, { xml: :text }, { xml: :attr },
                { crlf_newline: true, xml: :text }, {}]
        ["a\r\nb<&>\"\n", "あ\n"].each do |tx|
          encs.each do |se|
            src = (tx.encode(se) rescue tx.dup.force_encoding(se))
            encs.each do |de|
              opts.each do |o|
                # CRuby misplaces the opening quote when the text starts with
                # a character the destination has to spell as a reference
                next if o[:xml] == :attr && !tx.ascii_only?
                res << t.() { src.encode(de, **o) }
              end
              res << t.() { src.dup.encode!(de, cr_newline: true) }
              res << t.() { src.b.encode(de, se, lf_newline: true) }
            end
            opts.each { |o| res << t.() { src.encode(**o) } }
          end
        end
        # next to `xml:`, a newline decorator runs too
        ["UTF-8", "US-ASCII", "Shift_JIS", "UTF-16LE"].each do |de|
          res << t.() { "a\n<".encode(de, xml: :text, crlf_newline: true) }
          res << t.() { "a\r\n\"".encode(de, xml: :attr, universal_newline: true) }
          res << t.() { "a\n<".encode("UTF-16BE").encode(de, xml: :attr, cr_newline: true) }
        end
        res
        "##,
    );
}

/// `to_i` with no radix parses a short decimal number straight from the
/// bytes; everything that is not one (an underscore, a `0d` prefix, more
/// than 18 digits, a byte that is not ASCII) is the general parser's.
#[test]
fn to_i_decimal_prefix() {
    run_test(
        r##"
        ["", "0", "12", " 12", "\t\n\v\f\r 12", "-12", "+12", "--12", "+-12", "- 12", "-", "+",
         "12abc", "abc", "0x1A", "0b11", "0o17", "0d19", "0D19", "0d", "00d1", "012", "1_000",
         "1__0", "_1", "1_", "-0", "12.5", "1e5", "999999999999999999", "-999999999999999999",
         "1000000000000000000", "9223372036854775807", "9223372036854775808",
         "-9223372036854775808", "123456789012345678901234567890", "000000000000000000000012",
         "12\xFF3", "\xFF12", "１２", "12\u00a0", "12\0003", "\00012", "1 2", "1-2", "0_8",
         "0 d1", " +0d12", "0d_1", "-0d5", "00", "1d2"].map do |s|
          [s.to_i, s.b.to_i]
        end
        "##,
    );
    run_test(
        r##"["12".encode("Shift_JIS").to_i, "12\xE9".dup.force_encoding("ISO-8859-1").to_i]"##,
    );
    run_test_error(r##""12".encode("UTF-16LE").to_i"##);
}

/// `casecmp?` on two ASCII-only sides in UTF-8, US-ASCII or BINARY is a
/// byte comparison; every other pair folds (or is nil) as before.
#[test]
fn casecmp_p_ascii_only_sides() {
    run_test(
        r##"
        pairs = [["abc", "ABC"], ["abc", "abd"], ["abc", "ab"], ["", ""], ["a", ""],
                 ["aBc", "AbC"], ["[", "{"], ["@", "`"], ["a\0b", "A\0B"], ["ß", "ss"],
                 ["é", "É"], ["abc", "ÀBC"], ["ǆ", "Ǆ"]]
        us = ->(s) { s.ascii_only? ? s.encode("US-ASCII") : s }
        pairs.map do |a, b|
          [a.casecmp?(b), b.casecmp?(a), a.b.casecmp?(b.b), us.(a).casecmp?(b),
           a.casecmp?(us.(b)), us.(a).casecmp?(us.(b)),
           (a + b).ascii_only? ? us.(a).casecmp?(b.b) : nil]
        end
        "##,
    );
    run_test(
        r##"
        class CaseCmpStr < String; end
        o = Object.new
        def o.to_str = "ABC"
        u16 = "abc".encode("UTF-16LE")
        sj = "abc".encode("Shift_JIS")
        [
          "abc".casecmp?(nil), "abc".casecmp?(1), "abc".casecmp?(:ABC), "abc".casecmp?(o),
          CaseCmpStr.new("abc").casecmp?(CaseCmpStr.new("ABC")),
          u16.casecmp?("ABC"), "abc".casecmp?(u16), u16.casecmp?("ABC".encode("UTF-16LE")),
          sj.casecmp?("ABC"), "abc".casecmp?(sj.upcase),
          "abc".dup.force_encoding("UTF8-MAC").casecmp?("ABC"),
          "abc".dup.force_encoding("CESU-8").casecmp?("ABC"),
          "ab\xFF".dup.force_encoding("US-ASCII").casecmp?("AB\xFF".dup.force_encoding("US-ASCII")),
          "ab\xFFc".b.casecmp?("AB\xFFC".b),
        ]
        "##,
    );
    run_test_error(r##""ab\xFFc".casecmp?("ab")"##);
}

/// `center` / `ljust` / `rjust` with a one-byte ASCII pad on an
/// ASCII-only receiver fill and copy; the other shapes walk characters.
#[test]
fn justify_ascii_receiver_and_pad_byte() {
    run_test(
        r##"
        class JustStr < String; end
        recvs = ["abc", "", "あい", "abc".b, "abc".encode("US-ASCII"), "abc".encode("ISO-8859-1"),
                 "ab\xE9".dup.force_encoding("ISO-8859-1"), "あいう".encode("Shift_JIS"),
                 "ab\xFFc", JustStr.new("abc"), "abc".freeze]
        pads = [nil, " ", "0", "ab", "あ", "x".b, "x".encode("US-ASCII"), "\0", "\xFF".b]
        out = []
        recvs.each do |r|
          [-1, 0, 2, 3, 4, 7, 8, 40].each do |w|
            pads.each do |pad|
              %i[center ljust rjust].each do |m|
                v = begin
                  s = pad ? r.send(m, w, pad) : r.send(m, w)
                  [s.b, s.encoding.to_s, s.ascii_only?, s.valid_encoding?, s.frozen?, s.class, s.equal?(r)]
                rescue => e
                  [e.class, e.message]
                end
                out << v
              end
            end
          end
        end
        out
        "##,
    );
    run_test_error(r##""abc".ljust(1 << 62)"##);
    run_test_error(r##""abc".center(7, "")"##);
}

/// `chomp` with the default separator, over receivers of every width.
#[test]
fn chomp_default_separator() {
    run_test(
        r##"
        recvs = ["abc", "abc\n", "abc\r\n", "abc\r", "abc\n\r", "abc\n\n", "\n", "", "\r\n",
                 "abc\r\n\r\n", "あ\n", "ab\xFFc\n", "abc\n".b, "abc".encode("UTF-16LE"),
                 "abc\n".encode("UTF-16LE"), "abc\r\n".encode("UTF-16BE"),
                 "abc\n".encode("UTF-32BE"), "abc\r".encode("UTF-32LE"),
                 "あいう\n".encode("Shift_JIS"), "a\x00\n".encode("UTF-16LE").b]
        recvs.map do |r|
          [r.chomp.b, r.chomp("\n").b, r.chomp("").b, r.dup.chomp!&.b, r.chomp.encoding.to_s]
        end
        "##,
    );
}

/// `tr` / `tr_s` and their bang forms with ASCII-only Strings as sets on
/// an ASCII-only receiver read the sets where they are.
#[test]
fn tr_ascii_sets_on_ascii_receiver() {
    run_test(
        r##"
        class TrStr < String; end
        recvs = ["abc", "hello world", "", "aabbcc", "a-b^c\\d", "あいabc", "abc".b,
                 "abc".encode("US-ASCII"), "abc".encode("ISO-8859-1"),
                 "ab\xE9".dup.force_encoding("ISO-8859-1"), TrStr.new("hello"), "ab\xFFc".b]
        sets = [["b", "z"], ["lo", "xy"], ["a-c", "A-C"], ["a-y", "b-z"], ["el", "ip"],
                ["^a", "*"], ["^a-c", "*"], ["a", "^"], ["^", "x"], ["a^", "xy"], ["abc", ""],
                ["", "x"], ["", ""], ["a\\-c", "xyz"], ["a-", "xy"], ["-a", "xy"], ["\\", "/"],
                ["a\\", "xy"], ["\\a", "x"], ["aa", "xy"], ["abc", "x"], ["a", "xyz"],
                ["a-cx", "A-C"], ["---", "x"], ["a-c-e", "XYZWV"], ["b".b, "z".b],
                ["b".encode("US-ASCII"), "z"], ["a-zA-Z", "A-Za-z"], ["a-za-za-za-z", "A-Z"],
                ["^b", "x".b], ["\0", "x"], ["a-c", "\0"], ["^", "^"], ["^^", "x"],
                ["^\\^", "x"], ["b", "é"], ["あ", "a"]]
        out = []
        recvs.each do |r|
          sets.each do |f, t|
            %i[tr tr_s].each do |m|
              begin
                s = r.send(m, f, t)
                out << [s.unpack1("H*"), s.encoding.to_s, s.class, s.equal?(r)] unless f == "あ"
                x = r.dup
                out << [x.send(:"#{m}!", f, t)&.equal?(x), x.unpack1("H*"), x.encoding.to_s]
              rescue Encoding::CompatibilityError, ArgumentError => e
                out << [e.class, e.message]
              end
            end
          end
        end
        out
        "##,
    );
    run_test(
        r##"
        [["c-a", "x"], ["a-c", "z-x"], ["a", "z-x"]].map do |f, t|
          %i[tr tr_s tr! tr_s!].map do |m|
            begin
              "abc".dup.send(m, f, t)
            rescue ArgumentError => e
              e.message
            end
          end
        end
        "##,
    );
    run_test_error(r##""abc".freeze.tr!("a", "b")"##);
    run_test_error(r##""abc".freeze.tr!("x", "b")"##);
}

/// `scan` with a String pattern on a UTF-8, US-ASCII or BINARY receiver
/// is a literal search: the matches, `$~` and the block's view of it.
#[test]
fn scan_string_pattern_literal_search() {
    run_test(
        r##"
        class ScanStr < String; end
        recvs = ["abc", "hello world", "", "aaa", "ababab", "あいあい", "aあaあ", "abc".b,
                 "abc".encode("US-ASCII"), ScanStr.new("hello"), "hello".freeze, "a.b.c",
                 "a\nb", "ab\xFFab".b, "é".b, "éé"]
        pats = ["b", "lo", "", "a", "aa", "ab", "あ", "い", ".", "\n", "l", "x", "abcdef",
                "b".b, "b".encode("US-ASCII"), "\xFF".b, "\xA9".b, "\xC3".b, "é", "[", "a|b",
                "\\"]
        out = []
        recvs.each do |r|
          pats.each do |pat|
            v = begin
              found = r.scan(pat)
              md = $~ && [$~[0], $~.begin(0), $~.end(0), $~.pre_match, $~.post_match, $~.size]
              seen = []
              same = r.scan(pat) { |m| seen << [m, $~[0], $~.begin(0)] }.equal?(r)
              [found, found.map { |x| [x.encoding.to_s, x.class, x.frozen?] }, md, $`, $',
               seen, same, $~ && [$~[0], $~.begin(0)]]
            rescue => e
              [e.class, e.message]
            end
            out << v
          end
        end
        out
        "##,
    );
    run_test(
        r##"
        o = Object.new
        def o.to_str = "BC"
        "hello".scan("l")
        md = $~
        "abc" =~ /b/
        "abc".scan("x")
        none = $~
        ["aBCaBC".scan(o), md.regexp == /l/, md.names, md.captures, md.to_a, md.offset(0), none]
        "##,
    );
    run_test_error(
        r##"
        s = +"aaaa"
        s.scan("a") { s << "a" }
        "##,
    );
}

#[test]
fn encode_reads_only_symbol_keys_and_checks_the_replacement() {
    // #2669: an option is named by a Symbol; `replace:` goes through
    // `to_str` and has to be well-formed, whether or not it is used.
    run_test_once(
        r##"
        res = []
        d = ->(v) { [v.encoding.name, v.unpack1("H*")] }
        t = ->(&b) { begin; d[b.call]; rescue => e; [e.class.name, e.message.b.unpack1("H*")]; end }
        # only a Symbol names an option
        res << t.() { "\xFF\n".encode("UTF-16LE", "invalid" => :replace) }
        res << t.() { "\u00e9".encode("US-ASCII", "undef" => :replace, "replace" => "!") }
        res << t.() { "a\n".encode("UTF-16LE", "crlf_newline" => true) }
        res << t.() { "a<".encode("UTF-16LE", "xml" => :text) }
        res << t.() { "a\n".encode("UTF-16LE", "universal_newline" => true, crlf_newline: true) }
        res << t.() { "\xFF".encode("UTF-16LE", "invalid" => :replace, invalid: :replace) }
        res << t.() { "\xFF".dup.encode!("UTF-16LE", "invalid" => :replace) }
        res << t.() { "a\xFF".encode("EUC-JP", "UTF-8", "invalid" => :replace) }
        # `replace:` is a String, or converts to one
        o = Object.new
        def o.to_str = "!"
        [nil, false, true, 1, :sym, [], o, "", "!", "\u3042"].each do |r|
          res << t.() { "a\u00e9\xFF".encode("US-ASCII", invalid: :replace, undef: :replace, replace: r) }
          res << t.() { "a\u00e9".encode("US-ASCII", replace: r) }
          res << t.() { "a".encode("US-ASCII", replace: r) }
          res << t.() { "a".encode(replace: r) }
          res << t.() { "a".dup.encode!("UTF-16LE", replace: r) }
        end
        # …and one that is not broken
        ["\xFF", "\xE3\x81".dup.force_encoding("EUC-JP"), "\x80".dup.force_encoding("US-ASCII"),
         "\xA4\xA2".dup.force_encoding("EUC-JP"), "\x82\xA0".dup.force_encoding("Shift_JIS")].each do |r|
          res << t.() { "a".encode("UTF-16LE", replace: r) }
          res << t.() { "a\xFF".encode("EUC-JP", invalid: :replace, replace: r) }
          res << t.() { Encoding::Converter.new("UTF-8", "EUC-JP", replace: r).convert("a") }
        end
        res << t.() { "a".encode("no-such-encoding", replace: 1) }
        res << t.() { "a".encode("UTF-16LE", replace: 1, invalid: :bogus) }
        res
        "##,
    );
}

#[test]
fn encode_from_utf16_and_utf32_without_a_bom() {
    // #2858, #2669: with `invalid: :replace` the units in front of a
    // BOM (and a cut one at the end) are malformed sequences, one
    // replacement each; a BOM at a unit boundary gives the byte order.
    run_test_once(
        r##"
        res = []
        d = ->(v) { [v.encoding.name, v.unpack1("H*")] }
        t = ->(&b) { begin; d[b.call]; rescue => e; [e.class.name, e.message.b.unpack1("H*")]; end }
        f = ->(e) { [e.source_encoding_name, e.destination_encoding_name, e.error_bytes.unpack1("H*"),
                     e.readagain_bytes&.unpack1("H*"), e.incomplete_input?] }
        srcs = ["a\n", "a", "abc", "\xFE\xFFa\n", "\x00a\xFF\xFE\x00a", "a\x00\xFF\xFEa\x00b",
                "\x00\x00\x00a\x00\x00\xFE\xFF\x00\x00\x00a", "abcd\xFF\xFE\x00\x00a\x00\x00\x00b",
                "\xFF\xFEa\x00\x00\xD8", "\x00\x00\xFE\xFF\x00\x00\x00a\x00", "\xFE\xFF\xD8\x00\x00a", ""]
        dsts = %w[UTF-8 UTF-16LE UTF-32BE UTF-16 EUC-JP ISO-2022-JP]
        opts = [{ invalid: :replace }, { invalid: :replace, replace: "\u3042" }, { invalid: :replace, crlf_newline: true }, {}]
        %w[UTF-16 UTF-32].each do |se|
          srcs.each do |b|
            src = b.dup.force_encoding(se)
            dsts.each do |de|
              opts.each { |o| res << t.() { src.encode(de, **o) } }
            end
            begin
              src.encode("UTF-8")
            rescue Encoding::InvalidByteSequenceError => e
              res << f[e]
            end
          end
        end
        res
        "##,
    );
}

#[test]
fn encode_writes_the_replacement_as_the_destination_spells_it() {
    // #2858, #2872: a replacement between converted runs is in the
    // destination's encoding (or the one its encoder reads), not
    // UTF-8 bytes; into the stateless forms it used to be scrubbed
    // over and over without end.
    run_test_once(
        r##"
        res = []
        d = ->(v) { [v.encoding.name, v.unpack1("H*")] }
        t = ->(&b) { begin; d[b.call]; rescue => e; [e.class.name, e.message.b.unpack1("H*")]; end }
        dsts = %w[UTF-8 UTF-16LE UTF-16 UTF-32 EUC-JP Shift_JIS CP51932 ISO-2022-JP stateless-ISO-2022-JP CP50221
                  ISO-2022-JP-KDDI US-ASCII]
        opts = [{ invalid: :replace }, { invalid: :replace, replace: "\u3042" },
                { invalid: :replace, undef: :replace, replace: "\u3042\u3044" }]
        esc = "\x1B$B$\"\xFF$\"\x1B(B\n"
        ["\xE3\x81\x82\n", "a\xFFb", esc, "\xA4\xA2\xFF\xA4\xA2", "\x92\xA4\xA2\xFF\x92\xA4\xA2"].each do |b|
          %w[ISO-2022-JP stateless-ISO-2022-JP CP50221 ISO-2022-JP-KDDI EUC-JP Shift_JIS UTF-8].each do |se|
            src = b.dup.force_encoding(se)
            # an escape sequence is text of the stateful encodings only
            next if src.valid_encoding? || (b.equal?(esc) && !se.match?(/\A(ISO-2022|CP5022)/))
            dsts.each do |de|
              opts.each { |o| res << t.() { src.encode(de, **o) } }
            end
          end
        end
        # #2872: these did not return
        res << t.() { "\xFF".dup.force_encoding("EUC-JP").encode("stateless-ISO-2022-JP", invalid: :replace, replace: "\u3042") }
        res << t.() { "\xFF\n".dup.force_encoding("EUC-JP").encode("ISO-2022-JP", invalid: :replace, undef: :replace, replace: "\u3042") }
        res
        "##,
    );
}

#[test]
fn encode_newline_decorators_on_the_jis_lines() {
    // #2858: `invalid: :replace` next to a newline decorator into
    // UTF8-MAC / ISO-2022-JP-KDDI; #2859: the decorators among
    // ISO-2022-JP, its stateless form, EUC-JP and the CP5022x family.
    run_test_once(
        r##"
        res = []
        d = ->(v) { [v.encoding.name, v.unpack1("H*")] }
        t = ->(&b) { begin; d[b.call]; rescue => e; [e.class.name, e.message.b.unpack1("H*")]; end }
        nl = [{ crlf_newline: true }, { cr_newline: true }, { lf_newline: true }, { universal_newline: true }]
        # with `invalid: :replace` next to it, into the encodings UTF-8 is the last step to
        ["\xFF\n", "a\r\n\xFF\rb\n", "\u3042\n\xFF"].each do |b|
          %w[UTF8-MAC ISO-2022-JP-KDDI UTF8-KDDI SJIS-KDDI stateless-ISO-2022-JP-KDDI].each do |de|
            nl.each do |o|
              res << t.() { b.encode(de, invalid: :replace, **o) }
              res << t.() { b.encode(de, invalid: :replace, replace: "!", **o) }
            end
            res << t.() { b.encode(de, invalid: :replace) }
          end
          %w[UTF-16LE UTF-32BE ISO-2022-JP CP50221].each do |se|
            nl.each { |o| res << t.() { b.dup.force_encoding(se).encode("ISO-2022-JP-KDDI", invalid: :replace, **o) } }
          end
        end
        # #2859: among the encodings on the JIS lines
        line = %w[ISO-2022-JP stateless-ISO-2022-JP EUC-JP CP50221 CP50220 CP51932 ISO-2022-JP-KDDI Shift_JIS]
        ["a\r\nb\rc\n", "\u3042\n\u3044\r\n"].each do |tx|
          line.each do |se|
            src = tx.encode(se)
            line.each do |de|
              nl.each { |o| res << t.() { src.encode(de, **o) } }
              res << t.() { src.encode(de, undef: :replace, crlf_newline: true) }
              res << t.() { src.dup.encode!(de, invalid: :replace, cr_newline: true) }
            end
          end
        end
        # half-width katakana and JIS X 0212 have no place in stateless-ISO-2022-JP
        ["\u00e9\n\uff76\n", "\uff76\r\n"].each do |tx|
          %w[UTF-8 EUC-JP].each do |se|
            %w[stateless-ISO-2022-JP ISO-2022-JP].each do |de|
              nl.each { |o| res << t.() { tx.encode(se).encode(de, undef: :replace, **o) } }
            end
          end
        end
        res
        "##,
    );
}

#[test]
fn encode_reports_what_is_wrong_first() {
    // #2860: a byte with no character names the hop into UTF-8 and the
    // whole chain, `xml:` or not; a character the destination has no
    // place for, in front of malformed bytes, is reported first.
    run_test_once(
        r##"
        res = []
        d = ->(v) { [v.encoding.name, v.unpack1("H*")] }
        t = ->(&b) do
          begin
            d[b.call]
          rescue Encoding::UndefinedConversionError, Encoding::InvalidByteSequenceError => e
            [e.class.name, e.message.b.unpack1("H*"), e.source_encoding_name, e.destination_encoding_name]
          rescue => e
            [e.class.name, e.message.b.unpack1("H*")]
          end
        end
        dsts = %w[UTF-8 UTF-16 UTF-32BE US-ASCII EUC-JP ISO-2022-JP CP50221 ISO-2022-JP-KDDI stateless-ISO-2022-JP]
        # a byte that stands for no character, with and without `xml:`
        ["\xE3", "<\xFF>"].each do |b|
          dsts.each do |de|
            [{}, { xml: :text }, { xml: :attr }, { crlf_newline: true }].each do |o|
              res << t.() { b.b.encode(de, **o) }
            end
          end
        end
        res << t.() { "\xA1\xDB".dup.force_encoding("ISO-8859-11").encode("ISO-2022-JP") }
        res << t.() { "\xA1\xDB".dup.force_encoding("ISO-8859-11").encode("UTF-16", xml: :text) }
        # what is wrong first is reported first
        srcs = [["\u00e9\xFF\u3042", "UTF-8"], ["\xE3\x81\x82\n", "Shift_JIS"], ["\xA4\xA2\xFF", "EUC-JP"],
                ["\u3042\xFF", "UTF-8"], ["a\xFF\u00e9", "UTF-8"], ["\u00e9\xE3", "UTF-8"],
                ["a\x00\xE9\x00\xFF", "UTF-16LE"], ["\x00\x00\x30\x42\x00\x00\xD8\x00", "UTF-32BE"],
                ["\xFE\xFF\x30\x42\xD8\x00", "UTF-16"], ["\x1B$B$\"\x1B(B\xFF", "ISO-2022-JP"],
                ["\x92\xA4\xA2\xFF", "stateless-ISO-2022-JP"], ["\xA4\xA2\x80", "CP51932"],
                ["\u00e9\xFF", "UTF8-MAC"], ["\u00e9a\xFF", "UTF8-MAC"], ["a\u00e9\u3042\xFF", "UTF8-MAC"],
                ["\xEF\xBD\xB6\xFF", "CESU-8"]]
        srcs.each do |b, se|
          src = b.dup.force_encoding(se)
          %w[US-ASCII ISO-8859-1 Shift_JIS EUC-JP UTF-16LE UTF-8].each do |de|
            [{}, { undef: :replace }, { xml: :text }].each do |o|
              res << t.() { src.encode(de, **o) }
            end
          end
        end
        # with `undef: :replace` only the malformed bytes are left to report
        res << t.() { "\u00e9\xFFa".encode("ISO-2022-JP", undef: :replace) }
        res << t.() { "\u00e9\xFFa".encode("CP50221", undef: :replace, crlf_newline: true) }
        res
        "##,
    );
}

#[test]
fn encode_without_an_encoding_replaces() {
    // #2885: with no encoding named, the conversion (to
    // `default_internal`, or the one a decorator makes necessary)
    // replaces what it cannot convert.
    run_test_once(
        r##"
        res = []
        d = ->(v) { [v.encoding.name, v.unpack1("H*")] }
        t = ->(&b) { begin; d[b.call]; rescue => e; [e.class.name, e.message.b.unpack1("H*")]; end }
        srcs = ["a\r\n\xFF\rb\n", "\u00e9\u3042\u{1F600}\n"]
        encs = %w[UTF-8 UTF-16LE UTF-16 EUC-JP ISO-2022-JP US-ASCII ASCII-8BIT]
        opts = [{}, { xml: :text }, { crlf_newline: true }, { invalid: :replace }, { undef: :replace }, { replace: "!" },
                { invalid: :replace, replace: "\u3042", cr_newline: true }, { fallback: ->(c) { "!" } }]
        before = Encoding.default_internal
        begin
          [nil, "UTF-8", "EUC-JP", "UTF-16LE"].each do |di|
            $VERBOSE, v = nil, $VERBOSE
            Encoding.default_internal = di
            $VERBOSE = v
            srcs.each do |tx|
              encs.each do |e|
                [(tx.encode(e) rescue nil), tx.dup.force_encoding(e)].compact.uniq(&:b).each do |s|
                  opts.each do |o|
                    res << t.() { s.encode(**o) }
                    res << t.() { s.dup.encode!(**o) } if o.size != 1
                  end
                end
              end
            end
          end
        ensure
          $VERBOSE, v = nil, $VERBOSE
          Encoding.default_internal = before
          $VERBOSE = v
        end
        res
        "##,
    );
}

#[test]
fn conversion_options_are_checked_wherever_they_are_read() {
    // #2682: the options Hash's default value answers for an option
    // that is not there; `IO.popen` reads `invalid:` / `undef:` /
    // `replace:` as every other stream does; `xml:` and `newline:`
    // are checked by the streams too.
    run_test_once(
        r##"
        res = []
        t = ->(&b) { begin; r = b.call; r.is_a?(String) ? [r.encoding.name, r.unpack1("H*")] : r.inspect; rescue => e; [e.class.name, e.message]; end }
        [:replace, :text, :attr, true, 1, "x"].each do |dv|
          o = { foo: 1 }
          o.default = dv
          res << t.() { "a\xff<\n".encode("UTF-16LE", **o) }
          res << t.() { "a<\n".encode("UTF-8", **o) }
          res << t.() { "a<\n".encode(**o) }
          res << t.() { Encoding::Converter.new("UTF-8", "EUC-JP", **o).convpath }
          res << t.() { Encoding::Converter.search_convpath("UTF-8", "EUC-JP", **o) }
          h = Hash.new(dv)
          h[:invalid] = :replace
          res << t.() { "a\xff".encode("UTF-16LE", **h) }
        end
        h = Hash.new { |_, k| k == :invalid ? :replace : nil }
        res << t.() { "a\xff".encode("UTF-16LE", **h) }
        [{ invalid: :foo }, { undef: 1 }, { replace: 1 }, { xml: :foo }, { xml: 1 }, { xml: :text }, { xml: :attr },
         { xml: nil }, { newline: :foo }, { invalid: :replace, replace: "?" }].each do |o|
          res << t.() { IO.popen("true", "r", **o) { |io| io.read } }
          res << t.() { IO.popen(["echo", "a"], **o) { |io| io.read } }
          res << t.() { File.open(IO::NULL, "r", **o) { |f| f.read } }
          res << t.() { File.new(IO::NULL, **o).close }
          res << t.() { IO.read(IO::NULL, **o) }
          res << t.() { r, w = IO.pipe(**o); r.close; w.close }
          res << t.() { File.open(IO::NULL) { |f| f.set_encoding("UTF-8", **o) }.class }
        end
        res << t.() { IO.popen("printf 'a\\377b'", external_encoding: "UTF-8", internal_encoding: "UTF-16LE", invalid: :replace) { |io| io.read } }
        res << t.() { IO.popen("printf 'a\\377b'", "r:UTF-8:EUC-JP", invalid: :replace, replace: "!") { |io| io.read } }
        res
        "##,
    );
}

// #2729: `sub` / `gsub` with a String pattern and a block or a Hash
// search for the String (`rb_str_index`), as the String-replacement
// form does: no match inside a Shift_JIS character, a broken receiver
// is searched rather than refused, and the result's encoding settles
// from the pieces.
#[test]
fn sub_gsub_string_pattern_block_and_hash_search_literally() {
    run_test(
        r##"
        def t; v = yield; v.is_a?(String) ? [v.b, v.encoding.to_s] : v; rescue => e; [e.class, e.message]; end
        sj = "\x83A\x83A A-".dup.force_encoding("Shift_JIS")
        res = []
        [sj, "a\xffb-c-A", "a\xffb\xffc-A".b, "a\xe9b-A".dup.force_encoding("ISO-8859-1"), "a-b-A"].each do |s|
          ["A", "-", "\xff".b, "b"].each do |pat|
            [".", "\u30FC", nil, 42].each do |rep|
              res << t { s.gsub(pat) { rep } } << t { s.sub(pat) { rep } }
              res << t { s.gsub(pat, pat => rep) } << t { s.sub(pat, pat => rep) }
              res << t { s.gsub(pat, Hash.new { rep }) } << t { s.sub(pat, Hash.new { rep }) }
              res << t { x = s.dup; [x.gsub!(pat) { rep }&.b, x.b] } << t { x = s.dup; [x.sub!(pat, pat => rep)&.b, x.b] }
            end
          end
        end
        res.uniq
        "##,
    );
    // `$~` while the walk runs and after it, and the key a Hash is
    // asked for: cut from the receiver, in the receiver's encoding.
    run_test(
        r##"
        sj = "\x83A\x83A A-A".dup.force_encoding("Shift_JIS")
        res = []
        sj.gsub("A") { res << [$~[0].b, $~.begin(0), $~.pre_match.b, $~.post_match.b, $~[0].encoding.to_s]; "" }
        res << [$~[0], $~.begin(0), $~.string.b, $~.string.frozen?]
        sj.sub("A") { res << [$~.begin(0), $`.b]; "" }
        res << $~.begin(0)
        "a\xffb-c-".gsub("-", Hash.new { |_, k| res << [k, k.encoding.to_s, $~.begin(0)]; "" })
        res << $~.begin(0)
        "a\xffb-c-".sub("-", Hash.new { |_, k| res << [k, k.encoding.to_s, $~.begin(0)]; "" })
        "abc".b.gsub("b", Hash.new { |_, k| res << k.encoding.to_s; "" })
        "a-b".gsub("x") { "" }; res << $~
        "a-b".sub("x", {}); res << $~
        c = Class.new(Hash) { def [](k) = "never"; def default(k = nil) = "D#{k}" }
        res << "a-b".gsub("-", c.new) << "a-b".sub("-", c.new) << "a-b".gsub("-", Hash.new("d")) << "a-b".sub("-", {})
        res << "a-b-c".gsub("-", "-" => "\\0\\\\") << "a-b-c".sub("-", "-" => "\\0")
        h = {}.compare_by_identity; h["-"] = "x"
        res << "a-b".gsub("-", h) << "a-b".b.gsub("-", "-" => "x").encoding.to_s
        res
        "##,
    );
}

// #2731: the block is handed the pattern object itself (`match0 = pat`
// in `str_gsub`), and every search looks for the pattern as it is then.
#[test]
fn sub_gsub_yield_the_string_pattern_itself() {
    run_test(
        r##"
        def t; yield; rescue => e; [e.class, e.message]; end
        res = []
        pat = +"-"
        res << "a-b".gsub(pat) { |m| m.equal?(pat) } << "a-b".sub(pat) { |m| m.equal?(pat) }
        res << "a-b".b.gsub("-") { |m| m.encoding.to_s } << "a-b".sub("-".b) { |m| m.encoding.to_s }
        frozen = "-".freeze
        res << "a-b".gsub(frozen) { |m| [m.equal?(frozen), m.frozen?].to_s }
        res << t { "a-b".gsub(frozen) { |m| m << "x" } }
        o = Object.new; conv = +"-"; o.define_singleton_method(:to_str) { conv }
        res << "a-b-c".gsub(o) { |m| m.equal?(conv) } << "a-b-c".sub(o) { |m| m.equal?(conv) }
        res << "a-b-c".gsub(o, "-" => "+") << "a-b-c".sub(o, "-" => "+")
        # The block changes the pattern.
        res << "a-b-c".gsub(+"-") { |m| m << "x"; m * 2 }
        pat = +"o"; res << "foo boo".gsub(pat) { pat << "o" if pat.size < 2; "0" }
        pat = +"oo"; res << "foo boo o".gsub(pat) { pat.replace("o"); "0" }
        pat = +"o"; res << "foo bo".gsub(pat) { pat.clear; "0" }
        pat = +""; res << "foo boo".gsub(pat) { pat << "o"; "0" }
        pat = +"o"; res << "foo boo".gsub(pat) { pat << "\xff"; "0" }
        pat = +"-"; res << t { "\u3042-\u3044-".gsub(pat) { pat.replace("\x83A".dup.force_encoding("Shift_JIS")); "0" } }
        pat = +"-"; res << "a-b-c".gsub(pat) { pat.replace("\x83A".dup.force_encoding("Shift_JIS")); "0" }
        pat = +"-"; res << "\u3042-\u3044-".gsub(pat) { pat.force_encoding("BINARY"); "0" }
        pat = +"-"; res << ["a-b-c".sub(pat) { |m| m << "bc"; "0" }, pat]
        pat = +"-"; s = +"a-b-c-bd"; res << [s.gsub!(pat) { |m| m << "b" if m.size < 2; "0" }, s, pat]
        pat = +"-"; res << "a-b-c-bd".gsub(pat, Hash.new { |_, k| pat << "b" if pat.size < 2; k * 2 })
        pat = +"-"; res << "a-b-c-bd".sub(pat, Hash.new { |_, k| pat << "bbb"; k * 2 })
        pat = +"o"; a = []; "foo boo".gsub(pat) { a << [$~[0], $~.begin(0)]; pat << "o" if pat.size < 2; "0" }
        res << a << [$~[0], $~.begin(0)]
        res
        "##,
    );
    // A pattern that converts is checked as a String one is.
    run_test(
        r##"
        def t; yield; rescue => e; [e.class, e.message]; end
        conv = ->(s) { o = Object.new; o.define_singleton_method(:to_str) { s }; o }
        sj = "\x83A\x83A A".dup.force_encoding("Shift_JIS")
        [t { "a-b".gsub(conv.("\xff")) { "x" } }, t { "a-b".sub(conv.("\xff"), {}) },
         t { "\u3042-b".gsub(conv.("\x83A".dup.force_encoding("Shift_JIS"))) { "x" } },
         t { sj.gsub(conv.("A")) { "." }.b }, t { "a".gsub(nil) { "x" } }, t { "a".sub(1, {}) }]
        "##,
    );
}

// #2736: an empty String pattern steps the receiver the way `str_gsub`
// does (`rb_enc_fast_mbclen`): a byte that starts no character where
// it stands is stepped alone, a sequence the end of the String cut
// short is stepped whole. With thanks to the thread that handed over a
// first version of this test.
#[test]
fn gsub_empty_string_pattern_over_broken_receiver() {
    run_test(
        r##"
        def t; v = yield; v.is_a?(String) ? v.b : v; rescue => e; [e.class, e.message]; end
        res = []
        ["a\xE3\x81b", "\xE3\x81", "a\xFFb", "\x81a", "\xE3\x81\xE3\x81\x82", "\xF0\x9F\x98a",
         "\xF0\x9F\x98", "\xE0\x80", "\xC3\xE3\x81", "\u3042\xE3", "\u3042\u3044", ""].each do |s|
          res << [s.gsub("", "-").b, s.gsub("") { "-" }.b, s.gsub("", "" => "-").b, s.gsub("", Hash.new { "-" }).b,
                  s.sub("", "-").b, s.sub("") { "-" }.b, s.dup.gsub!("", "-").b]
        end
        { "EUC-JP" => ["a\x8F\xA1b\x8F\xA1", "\x8F", "\xA4a\xA4"], "Shift_JIS" => ["a\x82b\x82", "\x81\x20\x81"],
          "GB18030" => ["\x81\x30\x81\x30a\x81\x30"], "US-ASCII" => ["a\xFFb"], "BINARY" => ["a\xFFb"],
          "UTF-16LE" => ["a\x00\xD8", "a\x00b", "\x3D\xD8\x00\xDEa\x00", "\x00\xDCa\x00"],
          "UTF-32LE" => ["a\x00\x00\x00b", "\x00\x00\x11\x00a\x00\x00\x00"] }.each do |enc, list|
          d = Encoding.find(enc).ascii_compatible? ? "-" : "-".encode(enc)
          list.each do |x|
            e = x.dup.force_encoding(enc)
            res << [t { e.gsub("", d) }, t { e.gsub("") { d } }, t { e.gsub("", Hash.new(d)) }, t { e.sub("") { d } }]
          end
        end
        pos = []
        "a\xE3\x81b".gsub("") { pos << $~.begin(0); "" }
        res << pos
        # The bytes stepped over join the result before the next answer.
        n = 0
        res << t { "a\x00-\x00".dup.force_encoding("UTF-16LE").gsub("") { n += 1; "x" } } << n
        res
        "##,
    );
}

// The Ruby a `sub!` / `gsub!` runs (the block, the Hash's default, a
// `to_str`) may freeze the receiver, which is then not modified
// (`rb_check_frozen` after the block, `str_modifiable` after the
// pattern's conversion), and the answer's `to_s` runs before the
// receiver is checked.
#[test]
fn sub_bang_gsub_bang_receiver_frozen_or_changed_meanwhile() {
    run_test(
        r##"
        def t; yield; rescue => e; e.class; end
        res = []
        ["-", /-/].each do |pat|
          s = +"a-b-c"; n = 0; res << [t { s.gsub!(pat) { n += 1; s.freeze; "0" } }, n, s]
          s = +"a-b-c"; n = 0; res << [t { s.sub!(pat) { n += 1; s.freeze; "0" } }, n, s]
          s = +"a-b-c"; res << [t { s.sub!(pat, Hash.new { s.freeze; "0" }) }, s]
          s = +"a-b-c"; res << [t { s.gsub!(pat, Hash.new { s.freeze; "0" }) }, s]
          s = +"a-b-c"; res << [s.gsub(pat) { s.freeze; "0" }, s.sub(pat) { "1" }, s.frozen?]
          s = +"a-"; o = Object.new; o.define_singleton_method(:to_s) { s.replace("qqq"); "o" }
          res << t { s.gsub(pat) { o } }
          s = +"a-"; res << t { s.gsub(pat, "-" => o) }
          s = +"a-"; res << t { s.sub!(pat) { o } }
          s = +"a-"; res << [s.sub(pat) { o }, s]
        end
        freezing = ->(s, to) { o = Object.new; o.define_singleton_method(:to_str) { s.freeze; to }; o }
        s = +"a-b-c"; res << [t { s.gsub!(freezing.(s, "-"), "+") }, s]
        s = +"a-b-c"; res << [t { s.sub!(freezing.(s, "-"), "+") }, s]
        s = +"a-b-c"; res << [t { s.sub!(freezing.(s, "x"), "+") }, s]
        s = +"a-b-c"; res << [t { s.gsub!(freezing.(s, "x"), "+") }, s]
        s = +"a-b-c"; res << [t { s.gsub!(freezing.(s, "-")) { "+" } }, s]
        res
        "##,
    );
}

// The replacement of `sub` / `gsub` is asked for `to_hash` before
// `to_str` (`rb_check_hash_type`).
#[test]
fn sub_gsub_replacement_converts_by_to_hash() {
    run_test(
        r##"
        def t; yield; rescue => e; [e.class, e.message]; end
        res = []
        ["-", /-/].each do |pat|
          o = Object.new; def o.to_hash = { "-" => "h" }; def o.to_str = "s"
          res << ["a-b".gsub(pat, o), "a-b".sub(pat, o), "a-b".dup.gsub!(pat, o), "a-b".dup.sub!(pat, o)]
          o = Object.new; def o.to_hash = 1
          res << t { "a-b".gsub(pat, o) } << t { "a-b".sub(pat, o) }
          o = Object.new; def o.to_hash = nil
          res << t { "a-b".gsub(pat, o) }
          o = Object.new; def o.to_hash = nil; def o.to_str = "s"
          res << "a-b".gsub(pat, o)
          a = []; o = Object.new; o.define_singleton_method(:to_hash) { a << :hash; {} }
          q = Object.new; q.define_singleton_method(:to_str) { a << :pat; "-" }
          "a-b".gsub(pat.is_a?(String) ? q : pat, o); "a-b".sub(pat.is_a?(String) ? q : pat, o)
          res << a
        end
        res
        "##,
    );
}

// #2748: `tr` / `tr_s` read the replacement set one character for each
// character of the source set and no further, so what is wrong with
// the rest of it is never met. A negated source set reads all of it
// (it wants the last character). A backslash escapes the start of a
// range, never its end.
#[test]
fn tr_reads_the_replacement_set_as_far_as_the_source_set_reaches() {
    run_test(
        r##"
        def t; yield; rescue Exception => e; "#{e.class}: #{e.message}"; end
        [
          t { "aabb".tr("a", "xz-a") },
          t { "aabb".tr_s("a", "xz-a") },
          t { "aabb".dup.tr!("ab", "xyz-a") },
          t { "aabb".dup.tr_s!("ab", "xyz-a") },
          t { "aabb".tr("abc", "xyz-a") },
          t { "aabb".tr("^a", "xz-a") },
          t { "abc".tr("a", "x\xFF") },
          t { "abc".tr("ab", "x\xFF") },
          t { "abc".tr("^a", "x\xFF") },
          t { "abc".tr("z-a\xFF", "x") },
          t { "abc".tr("\xFFz-a", "x") },
          t { "abc".tr("a-\\z", "x") },
          t { "a+-\\b".delete("+-\\z") },
          t { "a\\bc]".tr("\\\\-a", "x") },
          t { "a-c".tr("a\\-c", "xyz") },
          t { "a-c".tr("a-", "xy") },
          t { "a-c".tr("-c", "xy") },
          t { "hello".tr("a-y", "b-z") },
          t { "hello".tr("el", "ip") },
          t { "hello".tr("lo", "x") },
          t { "hello".tr("^l", "*") },
          t { "hello".tr_s("l", "r") },
          t { "hello".tr_s("^l", "*") },
          t { "^a^".tr("^", "x") },
          t { "^a^".tr("a^", "xy") },
        ]
        "##,
    );
}

// #2749: a set that `to_str` converts is a set like any other — the
// encoding of the result is the one negotiated with it.
#[test]
fn tr_negotiates_the_encoding_with_a_converted_set() {
    run_test(
        r##"
        ts = Class.new { def initialize(s) = @s = s; def to_str = @s }
        show = ->(r) { r.nil? ? nil : [r.unpack1("H*"), r.encoding.to_s, r.valid_encoding?] }
        res = []
        ["US-ASCII", "BINARY", "ISO-8859-1", "EUC-JP", "CESU-8", "UTF-8"].each do |enc|
          recv = "abca".dup.force_encoding(enc)
          [:tr, :tr_s].each do |m|
            res << show.(recv.send(m, ts.new("a"), ts.new("\u3042")))
            res << show.(recv.send(m, "a", "\u3042"))
            s = recv.dup
            res << show.(s.send("#{m}!", ts.new("a"), ts.new("\u3042"))) << show.(s)
            res << show.(recv.send(m, ts.new("a\u3042"), "xy"))
            res << show.(recv.send(m, ts.new("z\u3042"), "xy"))
            res << show.(recv.send(m, ts.new("z"), ts.new("\u3042")))
          end
        end
        res
        "##,
    );
}

// #2750: an empty replacement set makes `tr` a `delete`, whose walk
// refuses a receiver that is broken in its own encoding, and whose
// result keeps the receiver's encoding.
#[test]
fn tr_with_an_empty_replacement_is_delete() {
    run_test(
        r##"
        def t; yield; rescue Exception => e; "#{e.class}: #{e.message}"; end
        ts = Class.new { def initialize(s) = @s = s; def to_str = @s }
        b = "a\xffa".dup.force_encoding("US-ASCII")
        show = ->(r) { r.nil? ? nil : [r.unpack1("H*"), r.encoding.to_s] }
        [
          t { b.tr("a", "") },
          t { b.dup.tr!("a", "") },
          t { b.delete("a") },
          t { b.tr("a", ts.new("")) },
          t { b.tr_s("a", "") },
          t { b.b.tr("a", "") },
          t { "a\xffa".tr("a", "") },
          t { show.("abca".tr("a".encode("EUC-JP"), "")) },
          t { show.("abca".encode("EUC-JP").tr("a", "")) },
          t { show.("abca".tr("a", "".encode("UTF-16LE"))) },
          t { show.("abca".dup.tr!("x", "")) },
          t { show.("abca".tr("^a", "")) },
          t { show.("abca".tr_s("a-b", "")) },
          t { "abca".tr("z-a", "") },
          t { show.("".tr("z-a", "")) },
          t { show.("".dup.tr!("z-a", "x")) },
        ]
        "##,
    );
}

// #2751, #2861: `delete` / `squeeze` / `count` / `strip` take their
// sets one at a time — convert, check against the receiver's
// encoding, read — so of two bad arguments the first is reported.
#[test]
fn selector_sets_are_taken_one_at_a_time() {
    run_test(
        r##"
        def t; yield; rescue Exception => e; "#{e.class}: #{e.message}"; end
        euc = "\xA4\xA2".dup.force_encoding("EUC-JP")
        u = "aab".encode("UTF-16LE")
        bad16 = "\xFF".dup.force_encoding("UTF-16LE")
        log = []
        o1 = Object.new; o1.define_singleton_method(:to_str) { log << 1; "z-a" }
        o2 = Object.new; o2.define_singleton_method(:to_str) { log << 2; "a" }
        [
          t { "\u3042".delete("z-a", euc) },
          t { "\u3042".squeeze("z-a", euc) },
          t { "\u3042".count("z-a", euc) },
          t { "\u3042".strip("z-a", euc) },
          t { "\u3042".delete(1, euc) },
          t { "\u3042".delete(euc, 1) },
          t { "\u3042".count(euc, "z-a") },
          t { u.delete(bad16, "^b") },
          t { u.count("z-a".encode("UTF-16LE"), "b") },
          t { u.squeeze("b", "z-a".encode("UTF-16LE")) },
          t { "aab".delete(o1, o2) },
          t { "aab".count(o2, o1) },
          t { "aab".squeeze(o2, o2) },
          t { "aab".lstrip(o2, o2) },
          log,
          t { "hello world".delete("l", "lo") },
          t { "hello world".count("lo", "o") },
          t { "hello world".count("a-z", "^l") },
          t { "hello  world".squeeze("a-z", "^l") },
          t { "あいあ".delete("あ-う", "^い") },
          t { "あいあ".count("^あ", "^a") },
          t { "あいあ".delete("あ-う", "a-z") },
        ]
        "##,
    );
}

// #2861: the `strip` family with a selector reads its sets before it
// looks at the receiver's encoding; `lstrip` decodes every character
// it passes, and `rstrip` refuses a dummy encoding, then a broken
// receiver.
#[test]
fn strip_selectors_on_dummy_and_broken_receivers() {
    run_test(
        r##"
        def t; yield; rescue Exception => e; "#{e.class}: #{e.message}"; end
        show = ->(r) { r.nil? ? nil : [r.unpack1("H*"), r.encoding.to_s] }
        d = "aab".encode("UTF-16")
        s = "\xFF\xFEa".dup.force_encoding("EUC-JP")
        k = "\xE3\x81\x82\xE3\x81\x84".dup.force_encoding("EUC-JP")
        res = []
        [:strip, :lstrip, :rstrip, :strip!, :lstrip!, :rstrip!].each do |m|
          res << t { show.(d.dup.send(m, "a".b)) }
          res << t { show.(d.dup.send(m, "a".encode("UTF-16"))) }
          res << t { show.(d.dup.send(m)) }
          res << t { show.(s.dup.send(m, "a")) }
          res << t { show.(s.dup.send(m)) }
          res << t { show.(k.dup.send(m, "")) }
          res << t { show.("a\xFFa".dup.send(m, "a")) }
          res << t { show.("a\xFFa".b.send(m, "a")) }
          res << t { show.("xxaxx".freeze.send(m, "z-a")) }
          res << t { show.("xxaxx".freeze.send(m, "x")) }
          res << t { show.("xxあxx".send(m, "x", "^y")) }
          res << t { show.("ああxああ".send(m, "あ")) }
          res << t { show.("ああxああ".encode("EUC-JP").send(m, "あ".encode("EUC-JP"))) }
          res << t { show.("ああxああ".encode("UTF-16LE").send(m, "あ".encode("UTF-16LE"))) }
        end
        res
        "##,
    );
}

// A range of a set counts the codes its encoding takes for
// characters by its own rough test: Shift_JIS passes over the hole in
// its katakana row (so the kana rows pair up), and UTF-8 counts the
// surrogates.
#[test]
fn tr_ranges_count_the_codes_of_the_encoding() {
    run_test(
        r##"
        show = ->(r) { [r.unpack1("H*"), r.encoding.to_s, r.valid_encoding?] }
        sjis = ->(s) { s.encode("Shift_JIS") }
        euc = ->(s) { s.encode("EUC-JP") }
        [
          sjis.("ぁあみむめんabc").tr(sjis.("ぁ-ん"), sjis.("ァ-ン")).encode("UTF-8"),
          sjis.("ァアミムメン").tr(sjis.("ァ-ン"), sjis.("ぁ-ん")).encode("UTF-8"),
          show.(sjis.("abc").tr("a-c", "\x82\xFC-\x83\x41".dup.force_encoding("Shift_JIS"))),
          euc.("ぁあみむめん").tr(euc.("ぁ-ん"), euc.("ァ-ン")).encode("UTF-8"),
          euc.("あa").delete(euc.("ぁ-ん")).encode("UTF-8"),
          euc.("あいa").count(euc.("^a-z")),
          "\uD7FF\uE000\uE001".tr("\uD7FF-\uE001", "abc"),
          "ぁあみむめん".tr("ぁ-ん", "ァ-ン"),
          "あいう".encode("UTF-16LE").tr("あ-う".encode("UTF-16LE"), "a-c".encode("UTF-16LE")).encode("UTF-8"),
          "あいう".encode("UTF-32BE").squeeze("あ-う".encode("UTF-32BE")).encode("UTF-8"),
        ]
        "##,
    );
}

// What `tr` / `delete` / `squeeze` hand back knows whether it is
// 7-bit: a result that lost its last wide character joins a String of
// another encoding, one that gained a wide character does not.
#[test]
fn tr_and_delete_results_know_their_code_range() {
    run_test(
        r##"
        def t; yield; rescue Exception => e; e.class.to_s; end
        l1 = "\xE9".dup.force_encoding("ISO-8859-1")
        show = ->(r) { [r.unpack1("H*"), r.encoding.to_s, r.ascii_only?, r.valid_encoding?, t { (r + l1).encoding.to_s }] }
        [
          t { show.("hello".tr("l", "あ")) },
          t { show.("hello".tr("l", "L")) },
          t { show.("hello".tr_s("l", "あ")) },
          t { show.("hello".tr_s("l", "L")) },
          t { show.("hあllo".tr("あ", "e")) },
          t { show.("hあllo".tr_s("あl", "e")) },
          t { show.("hあllo".tr("l", "L")) },
          t { show.("hあllo".delete("あ")) },
          t { show.("hあllo".delete("l")) },
          t { show.("hあllo".delete("^あ")) },
          t { show.("hあllo".delete("a-zあ")) },
          t { show.("hああllo".squeeze) },
          t { show.("hああllo".squeeze("あ")) },
          t { show.("hello".b.tr("l", "\xFF".b)) },
          t { show.("hello".encode("ISO-8859-1").tr("l", l1)) },
          t { show.("h\xFFllo".delete("l")) },
          t { show.("h\xFFllo".b.delete("\xFF".b)) },
          t { show.("hあllo".encode("EUC-JP").delete("あ".encode("EUC-JP"))) },
          t { show.("hあllo".encode("UTF-16LE").delete("あ".encode("UTF-16LE"))) },
          t { show.("あ".encode("UTF-16LE").delete("あ".encode("UTF-16LE"))) },
          t { show.("hello".dup.tap { |s| s.tr!("l", "あ") }) },
          t { show.("hあllo".dup.tap { |s| s.delete!("あ") }) },
          t { show.("hあllo".dup.tap { |s| s.squeeze!("l") }) },
        ]
        "##,
    );
}
