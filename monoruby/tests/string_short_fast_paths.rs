extern crate monoruby;
use monoruby::tests::*;

// Short-String fast paths in the native String methods (#2616): each
// test compares the whole family against CRuby, across the inputs that
// take the fast path and the ones that must not.

// `String#succ` / `#next` / `#succ!`: the last-byte fast path (an ASCII
// alphanumeric that does not carry) against everything that carries,
// has no alphanumeric, is not ASCII, or is not UTF-8.
#[test]
fn succ_matches_cruby() {
    run_test(
        r####"
        e = ->(&b) { begin; b.call; rescue => x; [x.class.to_s, x.message]; end }
        class SuccStr < String; end
        ins = ["a", "az", "zz", "a9", "Zz", "a-", "", "-", "<<koala>>", "1.9", "Az", "zZ9", "a!", "!", "a z", "***",
               "あ", "aあ", "あa", "aé", "\xff", "a\xff", "1.9.9", "-9", "a-9", "a-z", "0", "9", "y", "Y", "8",
               "x" * 40, "x" * 31 + "z", "ab\0", "a\n"]
        r = ins.map { |s| t = s.succ; [t, t.encoding.to_s, t.frozen?, s] }
        r << ins.map { |s| s.dup.succ! }
        r << ins.map { |s| s.next }
        r << ["ab".force_encoding("US-ASCII"), "ab".b, "ab".force_encoding("ISO-8859-1"), "ab".force_encoding("Shift_JIS"),
              "ab".encode("UTF-16LE"), "ab".force_encoding("EUC-JP")].map { |s| t = s.succ; [t.bytes, t.encoding.to_s, t.ascii_only?] }
        t = SuccStr.new("ab").succ
        r << [t, t.class.to_s]
        s = "ab".freeze
        r << [s.succ, s.succ.frozen?, e.call { s.succ! }]
        u = "ab"; v = u.succ; v << "!"
        r << [u, v]
        r
        "####,
    );
}

// `start_with?` / `end_with?`: a String argument is borrowed, not
// copied, and a receiver known to be 7-bit skips the character-boundary
// test. Multibyte receivers, partial characters, converted arguments,
// Regexp prefixes (and their `$~`) keep the general path.
#[test]
fn start_with_end_with_match_cruby() {
    run_test(
        r####"
        e = ->(&b) { begin; b.call; rescue => x; [x.class.to_s, x.message]; end }
        o = Object.new; def o.to_str = "he"
        s = "hello"; m = "héllo wörld"; j = "あいう"
        r = [
          s.start_with?("he"), s.start_with?("hello"), s.start_with?("hello!"), s.start_with?(""), s.start_with?("e"),
          s.start_with?("x", "he"), s.start_with?, s.start_with?(o), s.start_with?(/h./), s.start_with?(/e/),
          s.end_with?("lo"), s.end_with?("hello"), s.end_with?("xhello"), s.end_with?(""), s.end_with?("l"),
          s.end_with?("x", "lo"), s.end_with?, s.end_with?(o),
          m.start_with?("hé"), m.start_with?("h\xC3"), m.end_with?("rld"), m.end_with?("örld"), m.end_with?("\xB6rld"),
          j.start_with?("あ"), j.start_with?("\xE3"), j.start_with?("\xE3\x81"), j.end_with?("う"), j.end_with?("\x86"), j.end_with?("\x81\x86"),
          "".start_with?(""), "".end_with?(""), "".start_with?("a"), "".end_with?("a"),
          s.start_with?(s), s.end_with?(s),
          s.start_with?("he".b), s.end_with?("lo".force_encoding("US-ASCII")), s.b.start_with?("he"), s.b.end_with?("lo"),
          "\xffab".start_with?("\xff"), "ab\xff".end_with?("\xff"), "a\xffb".end_with?("b"), "\xffab".b.start_with?("\xff".b),
          "ab".force_encoding("Shift_JIS").start_with?("a"), "\x82\xa0b".force_encoding("Shift_JIS").end_with?("b"),
          "\x82\xa0".force_encoding("Shift_JIS").end_with?("\xa0".force_encoding("Shift_JIS")),
          ("x" * 40 + "yz").end_with?("yz"), ("ab" + "x" * 40).start_with?("ab"),
        ]
        r << e.call { s.end_with?(/o/) }
        r << e.call { s.start_with?(1) }
        r << e.call { s.end_with?(nil) }
        r << e.call { m.start_with?("h".encode("UTF-16LE")) }
        r << e.call { m.end_with?("\xF6".force_encoding("ISO-8859-1")) }
        r << e.call { s.start_with?("h".encode("UTF-16LE")) }
        $~ = nil
        r << [s.start_with?(/l+/), $~, s.start_with?(/h(e)/), $~ && $~[1]]
        r
        "####,
    );
}

// `String#ord`: the ASCII first byte is answered without decoding.
#[test]
fn ord_matches_cruby() {
    run_test(
        r####"
        e = ->(&b) { begin; b.call; rescue => x; [x.class.to_s, x.message]; end }
        r = ["a", "abc", "\0", "\x7f", "é", "あ", "😀", "aあ", "あa"].map(&:ord)
        r << ["\xff".b, "\x80a".b, "a".b, "a".force_encoding("US-ASCII"), "\xe9".force_encoding("ISO-8859-1"),
              "\x82\xa0".force_encoding("Shift_JIS"), "a".force_encoding("Shift_JIS"), "\xa4\xa2".force_encoding("EUC-JP"),
              "a".encode("UTF-16LE"), "あ".encode("UTF-16BE"), "a".encode("UTF-32LE")].map(&:ord)
        r << e.call { "".ord }
        r << e.call { "".b.ord }
        r << e.call { "\xff".ord }
        r << e.call { "\xe3\x81".ord }
        r << e.call { "\xff".force_encoding("US-ASCII").ord }
        r << e.call { "\x82".force_encoding("Shift_JIS").ord }
        r
        "####,
    );
}

// upcase / downcase / capitalize / swapcase and their bang forms take
// their options as a slice (no rest Array), and refuse a dummy encoding
// by its flag rather than by its name.
#[test]
fn case_methods_match_cruby() {
    run_test(
        r####"
        e = ->(&b) { begin; b.call; rescue => x; [x.class.to_s, x.message]; end }
        class CaseStr < String; end
        ins = ["abc", "ABC", "aBc", "", "a1!", "héllo", "ÀÉ", "ǆ", "ß", "ıİ", "あa", "x" * 40, "straße"]
        r = ins.map { |s| [s.upcase, s.downcase, s.capitalize, s.swapcase] }
        r << ins.map { |s| [s.dup.upcase!, s.dup.downcase!, s.dup.capitalize!, s.dup.swapcase!] }
        r << ins.map { |s| [s.upcase(:ascii), s.downcase(:ascii), s.capitalize(:ascii), s.swapcase(:ascii)] }
        r << ["ıİiI".upcase(:turkic), "ıİiI".downcase(:turkic), "iI".capitalize(:turkic), "iI".swapcase(:turkic),
              "ǅ".downcase(:fold), "ß".downcase(:fold), "iI".upcase(:turkic, :lithuanian), "iI".downcase(:lithuanian, :turkic)]
        r << [e.call { "a".upcase(:fold) }, e.call { "a".upcase(:bogus) }, e.call { "a".upcase("ascii") },
              e.call { "a".upcase(:ascii, :turkic) }, e.call { "a".downcase(:fold, :ascii) }, e.call { "a".upcase(:ascii, :ascii, :ascii) },
              e.call { "a".swapcase(:fold) }, e.call { "a".capitalize(:fold) }, e.call { "a".upcase(1) }, e.call { "a".downcase(nil) },
              e.call { "a".freeze.upcase! }, e.call { "A".freeze.upcase! }, e.call { "a".upcase!(:bogus) }]
        r << ["abc".b.upcase, "abc".force_encoding("US-ASCII").upcase.encoding.to_s, "\xe9".force_encoding("ISO-8859-1").upcase.bytes,
              e.call { "\xff".upcase }, e.call { "a\xff".downcase! }, "a\xff".b.swapcase.bytes, "abc".force_encoding("Shift_JIS").capitalize.encoding.to_s]
        r << [e.call { "a".encode("UTF-16").upcase }, e.call { "a".encode("UTF-32").downcase }, e.call { "a".force_encoding("UTF-7").swapcase },
              e.call { "a".force_encoding("ISO-2022-JP").capitalize }, e.call { "a".encode("UTF-16").upcase! },
              "a".encode("UTF-16LE").upcase.bytes, "a".encode("UTF-32BE").upcase.bytes]
        t = CaseStr.new("abc")
        r << [t.upcase.class.to_s, t.capitalize.class.to_s, t.dup.upcase!.class.to_s]
        s = "abc"; u = s.upcase; u << "!"
        r << [s, u, s.upcase.frozen?, "ABC".upcase.equal?("ABC")]
        r
        "####,
    );
}

// strip / lstrip / rstrip and their bang forms: no rest Array without a
// selector; with selectors the Array is built for the walk.
#[test]
fn strip_methods_match_cruby() {
    run_test(
        r####"
        e = ->(&b) { begin; b.call; rescue => x; [x.class.to_s, x.message]; end }
        class StripStr < String; end
        o = Object.new; def o.to_str = " a"
        ins = ["  abc  ", "abc", "", "   ", "\t\n abc\r\n\0", "\0 abc \0", "  あ  ", "\u3000a\u3000", "a b", " " * 40 + "x" + " " * 40,
               "\v\f a \v\f", "abc\0\0"]
        r = ins.map { |s| [s.strip, s.lstrip, s.rstrip] }
        r << ins.map { |s| [s.dup.strip!, s.dup.lstrip!, s.dup.rstrip!] }
        r << ["xxabcxx".strip("x"), "xyabcyx".strip("xy"), "xyabcyx".lstrip("xy"), "xyabcyx".rstrip("xy"), "abc".strip("a-b"),
              "abc".strip("^b"), "abcabc".strip("a", "ab"), " abc ".strip(""), "aabcaa".lstrip(o), "あいあ".strip("あ"),
              "xabcx".dup.strip!("x"), "abc".dup.strip!("x"), "xabc".dup.lstrip!("x"), "abcx".dup.rstrip!("x"),
              "a-b-a".strip("a\\-"), "abcba".strip("a-b", "^a")]
        r << [e.call { "abc".strip(1) }, e.call { "abc".strip(nil) }, e.call { "abc".lstrip(:a) }, e.call { "abc".strip("z-a") },
              e.call { " a ".freeze.strip! }, e.call { "a".freeze.strip! }, e.call { "あ".strip("\xa4\xa2".force_encoding("EUC-JP")) }]
        r << [" a ".b.strip.encoding.to_s, " a ".force_encoding("US-ASCII").strip.encoding.to_s, " a ".force_encoding("Shift_JIS").lstrip.bytes,
              " a ".encode("UTF-16LE").strip.bytes, " \x82\xa0 ".force_encoding("Shift_JIS").strip.bytes]
        r << [e.call { " \xff ".strip }, e.call { " \xff ".lstrip }, e.call { " \xff ".rstrip }, " \xff ".b.strip.bytes, " a\xff ".lstrip.bytes]
        r << [e.call { " a ".encode("UTF-16").strip }, e.call { " a ".force_encoding("UTF-7").lstrip }, e.call { " a ".encode("UTF-32").rstrip! }]
        t = StripStr.new(" a ")
        r << [t.strip.class.to_s, t.lstrip.class.to_s, t.dup.strip!.class.to_s]
        s = " a "; u = s.strip; u << "!"
        r << [s, u, s.strip.frozen?]
        r
        "####,
    );
}

// count / delete / squeeze / append_as_bytes read their arguments from
// the frame.
#[test]
fn count_delete_squeeze_match_cruby() {
    run_test(
        r####"
        e = ->(&b) { begin; b.call; rescue => x; [x.class.to_s, x.message]; end }
        o = Object.new; def o.to_str = "l"
        s = "hello world"; m = "héllo wörld あいあ"
        r = [
          s.count("l"), s.count("lo"), s.count("lo", "o"), s.count("a-z", "^l"), s.count("^a-z"), s.count(o), s.count(""), s.count("l", o),
          m.count("あ"), m.count("é", "éö"), m.count("^あ"), "".count("a"),
          s.delete("l"), s.delete("lo"), s.delete("lo", "o"), s.delete("a-z", "^l"), s.delete(o), s.delete(""), s.delete("l", o),
          m.delete("あ"), m.delete("é", "éö"), "".delete("a"),
          s.dup.delete!("l"), s.dup.delete!("z"), s.dup.delete!("l", "lo"),
          "aaabbbccc".squeeze, "aaabbbccc".squeeze("a"), "aaabbbccc".squeeze("a-b"), "aaabbbccc".squeeze("a-c", "^b"), "aaabbb".squeeze(o),
          "aabbll".squeeze(o, "l"), "ああいい".squeeze, "ああいい".squeeze("あ"), "".squeeze, "abc".squeeze, "aaa".squeeze(""),
          "aaabbb".dup.squeeze!, "abc".dup.squeeze!, "aaabbb".dup.squeeze!("b"), "aaabbb".dup.squeeze!("c"),
          ("a" * 40 + "b" * 40).squeeze, ("a" * 40).count("a"), ("a" * 40 + "b").delete("a"),
        ]
        r << [e.call { s.count }, e.call { s.delete }, e.call { s.dup.delete! }, e.call { s.count(1) }, e.call { s.delete(nil) },
              e.call { s.squeeze(:a) }, e.call { s.count("z-a") }, e.call { s.delete("l", 1) }, e.call { s.dup.freeze.delete!("l") },
              e.call { s.dup.freeze.squeeze! }, e.call { "aa".dup.squeeze!("a", 1) },
              e.call { m.count("\xa4\xa2".force_encoding("EUC-JP")) }, e.call { "\xff".count("a") }, e.call { "\xff".delete("a") }]
        b = +"ab"
        r << [b.append_as_bytes("c", 0x64, "é", 0x1ff, -1).bytes, b.encoding.to_s, (+"").append_as_bytes.bytes,
              e.call { b.append_as_bytes(:a) }, e.call { b.append_as_bytes("x", nil) }, e.call { "a".freeze.append_as_bytes("b") },
              (+"x").append_as_bytes(2**70 + 65).bytes]
        r << [s.b.count("l"), s.dup.force_encoding("US-ASCII").delete("l").encoding.to_s, "aa\x82\xa0\x82\xa0".force_encoding("Shift_JIS").squeeze.bytes]
        r
        "####,
    );
}

// A copy of a String's bytes (dup / clone / replace / String.new) is
// independent of its source, at every size around the inline capacity.
#[test]
fn copies_are_independent() {
    run_test(
        r####"
        class DupStr < String; attr_accessor :tag; end
        ins = ["", "a", "abc", "x" * 31, "x" * 32, "x" * 33, "x" * 200, "あいう", "\xff", "ab".b, "ab".force_encoding("US-ASCII")]
        r = ins.map { |s| d = s.dup; c = s.clone; d << "!"; [s, d, c, d.encoding.to_s, s.equal?(d), s.encoding == c.encoding] }
        r << ins.map { |s| t = +""; t.replace(s); t << "?"; [s, t, t.encoding.to_s] }
        r << ins.map { |s| t = String.new(s); t << "?"; [s.bytesize, t.bytesize, t.valid_encoding?, t.ascii_only?] }
        f = "abc".freeze
        r << [f.dup.frozen?, f.clone.frozen?, f.clone(freeze: false).frozen?, (+f).frozen?, (-"abc".dup).frozen?]
        t = DupStr.new("abc"); t.tag = 1
        r << [t.dup.class.to_s, t.dup.tag, t.clone.tag, t.dup << "d", t]
        big = "x" * 100; v = big[10, 50]; w = v.dup; w << "y"; v2 = v.clone
        r << [v.bytesize, w.bytesize, v2 == v, big.bytesize]
        r
        "####,
    );
}

// The methods that stopped taking a rest Array still report `*args`,
// and still take a splat, an empty `**kw`, `send` and a Method object.
#[test]
fn arity_and_splat_are_unchanged() {
    run_test(
        r####"
        e = ->(&b) { begin; b.call; rescue => x; [x.class.to_s, x.message]; end }
        none = []; one = [:ascii]; sets = ["a-c", "^b"]; kw = {}
        names = %i[upcase downcase capitalize swapcase upcase! downcase! capitalize! swapcase!
                   strip lstrip rstrip strip! lstrip! rstrip! delete delete! count squeeze squeeze! append_as_bytes]
        r = names.map { |m| u = String.instance_method(m); [u.arity, u.parameters] }
        r << ["abc".upcase(*none), "abc".upcase(*one), "aXa".strip(*none), "abcab".strip(*sets), "abcab".count(*sets),
              "abcab".delete(*sets), "aabbcc".squeeze(*sets), "aabb".squeeze(*none), "abc".upcase(**kw), " a ".strip(**kw),
              "abc".send(:upcase, :ascii), "abcab".public_send(:count, "a", "a-b"), "abcab".method(:delete).call("a"),
              "abc".then { |s| s.swapcase(*one) }, (+"ab").append_as_bytes(*["c", 100])]
        r << [e.call { "abc".upcase(a: 1) }, e.call { "abc".strip(a: 1) }, e.call { "abc".count(*none) }, e.call { "abc".delete(**kw) },
              e.call { "abc".upcase(*[:ascii, :ascii, :ascii, :ascii, :ascii, :ascii, :ascii, :ascii, :ascii, :ascii]) },
              "abcdefghij".count(*%w[a-j a-i a-h a-g a-f a-e a-d a-c a-b a]), "abcdefghij".delete(*%w[a-j a-i a-h a-g a-f a-e a-d a-c a-b a])]
        r
        "####,
    );
}
