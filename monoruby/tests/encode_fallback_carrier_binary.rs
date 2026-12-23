extern crate monoruby;
use monoruby::tests::*;

// #2904, #2903, #2902: what `String#encode` asks its `fallback:`, how a
// conversion to ASCII-8BIT reads its source, and the carrier emoji
// encodings on the ISO-2022-JP-KDDI line.

/// `fallback:` is asked for whatever a hop of the conversion refuses —
/// a character the destination has no room for, or a cell of the
/// source that holds no character — with the bytes tagged as that
/// hop's source, and its answer is text of the destination (#2904).
#[test]
fn fallback_is_asked_for_everything_a_hop_refuses() {
    run_test_once(
        r##"
        t = ->(&b) { begin; v = b.call; v.is_a?(String) ? [v.bytes, v.encoding.to_s] : v; rescue => e; [e.class, e.message]; end }
        res = []
        log = []
        fb = ->(c) { log << [c.bytes, c.encoding.to_s]; "<#{c.unpack1('H*')}>" }
        # A cell of the source that holds no character, and a character the
        # destination has no room for: the same question to the fallback.
        res << t.() { "a\x85\x40b".force_encoding("Windows-31J").encode("UTF-8", fallback: fb) }
        res << t.() { "a\xa9\xdfb".force_encoding("CP51932").encode("Shift_JIS", fallback: fb) }
        res << t.() { "a\x80b".force_encoding("IBM869").encode("UTF-16LE", fallback: fb) }
        res << t.() { "a\x8f\xa1\xa1b".force_encoding("EUC-JP").encode("UTF-8", fallback: fb) }
        res << t.() { "a\u3042b\u3044".encode("US-ASCII", fallback: fb) }
        res << t.() { "a\u3042b".encode("ISO-8859-1", fallback: { "\u3042" => "A" }) }
        res << t.() { "a\u3042b".encode("ISO-8859-1", fallback: { "\u3044" => "A" }) }
        res << t.() { "a\u3042b".encode("ISO-8859-1", fallback: "x".method(:+)) }
        res << log.dup
        # What the fallback may answer.
        o = Object.new; def o.to_str = "S"
        res << t.() { "\u3042".encode("US-ASCII", fallback: ->(_) { o }) }
        res << t.() { "\u3042".encode("US-ASCII", fallback: ->(_) { 1 }) }
        res << t.() { "\u3042".encode("US-ASCII", fallback: ->(_) { nil }) }
        res << t.() { "\u3042".encode("US-ASCII", fallback: ->(_) { "\u3044" }) }
        res << t.() { "\u3042".encode("ISO-8859-1", fallback: ->(_) { "\xe9".force_encoding("ISO-8859-1") }) }
        res << t.() { "\u00e9".encode("Shift_JIS", fallback: ->(_) { "\u3042".encode("EUC-JP") }) }
        res << t.() { "\u3042".encode("US-ASCII", fallback: Object.new) }
        # `undef: :replace` answers first; `invalid: :replace` works beside it.
        res << t.() { "a\u3042".encode("US-ASCII", undef: :replace, fallback: ->(_) { raise "asked" }) }
        res << t.() { "a\xff\u3042b".encode("US-ASCII", invalid: :replace, fallback: fb) }
        res << t.() { "a\u3042\xffb".encode("US-ASCII", fallback: fb) }
        # The answer is text of the destination: the newline decorators have
        # been through, and do not come back for it.
        res << t.() { "a\n\u3042\n".encode("US-ASCII", crlf_newline: true, fallback: ->(_) { "<\n>" }) }
        res << t.() { "a\r\n\u3042\r".encode("US-ASCII", universal_newline: true, fallback: ->(_) { "<\r>" }) }
        res << t.() { "a\n\u3042".encode("IBM037", crlf_newline: true, fallback: ->(_) { "?" }) }
        # Destinations that are written from another encoding, and sources that
        # cannot be cut into characters.
        res << t.() { "a\u{1f600}b".encode("ISO-2022-JP", fallback: ->(_) { "\u3042" }) }
        res << t.() { "a\u{1f600}b".encode("CP50221", fallback: ->(_) { "?" }) }
        res << t.() { "a\u{1f600}b".encode("Shift_JIS").bytes rescue $!.class }
        res << t.() { "a\x85\x40b".force_encoding("Windows-31J").encode("UTF-16", fallback: ->(_) { "?" }) }
        res << t.() { "a\u3042b\uff71".encode("ISO-2022-JP").encode("ISO-8859-1", fallback: fb) }
        res << t.() { "\ufeffa\u3042b".encode("UTF-16").encode("US-ASCII", fallback: fb) }
        res << t.() { "a\u3042b".encode("UTF-16LE").encode("US-ASCII", fallback: fb) }
        res << t.() { "a\u3042b".force_encoding("UTF8-MAC").encode("US-ASCII", fallback: fb) }
        res << log.dup
        # Many misses in a long text: every one is asked, in order.
        n = 0
        long = ("abc" * 400 + "\u3042") * 6 + "x" * 3000 + "\u3044\u3046" + "y" * 70000 + "\u3048"
        out = long.encode("US-ASCII", fallback: ->(c) { n += 1; "[#{c.ord}]" })
        res << [n, out.size, out.hash == long.gsub(/[^\x00-\x7f]/) { "[#{$&.ord}]" }.hash, out.encoding.to_s]
        out = long.encode("Shift_JIS").encode("ISO-8859-1", fallback: ->(c) { n += 1; "?" })
        res << [n, out.size, out.count("?")]
        # The receiver must stay what it was.
        s = +"a\u3042b"
        res << t.() { s.encode("US-ASCII", fallback: ->(_) { s << "x"; "?" }) }
        res
        "##,
    );
}

/// ASCII-8BIT is a destination like any other: the source is read by
/// the converter every other destination gets (#2903).
#[test]
fn a_conversion_to_binary_reads_its_source_like_any_other() {
    run_test_once(
        r##"
        t = ->(&b) { begin; v = b.call; v.is_a?(String) ? [v.bytes, v.encoding.to_s] : v; rescue => e; [e.class, e.message]; end }
        res = []
        fold = ->(v) { v.inspect.each_byte.inject(0) { |h, b| (h * 31 + b) % 0x1fffffffffffff } }
        # ASCII-8BIT is a destination like US-ASCII: the source is read by its
        # own converter, so the character it names is the one CRuby's tables
        # name, and a cell with no character is an undefined conversion of the
        # source's.
        %w[Big5 Big5-HKSCS Big5-UAO CP950 CP951 GBK GB18030 GB2312 GB12345 EUC-TW EUC-KR CP949 Shift_JIS EUC-JP ISO-8859-1 ISO-8859-2 KOI8-R IBM437 UTF-16LE UTF-32BE US-ASCII].each do |e|
          cells = ["ab", "\xa1\x40", "\xa4\x40", "\xa3\xe1", "\x81\x40", "\xf9\xd6", "\xfe\xfe", "\xc8\xa1", "\xa2\xe3", "\x80", "\xa0", "a\xe9"]
          res << [e, fold.(cells.map { |c|
            s = c.b.force_encoding(e)
            [t.() { s.encode("ASCII-8BIT") }, t.() { s.encode("ASCII-8BIT", undef: :replace) }, t.() { s.encode("ASCII-8BIT", invalid: :replace, undef: :replace, replace: "*") }]
          })]
        end
        res << t.() { "a\xa4\x40b".force_encoding("Big5").encode("ASCII-8BIT") }
        res << t.() { "a\xa4\x40b".force_encoding("Big5").encode("ASCII-8BIT", fallback: ->(c) { "<#{c.bytes.join(',')}:#{c.encoding}>" }) }
        res << t.() { "a\xfe\xfeb".force_encoding("Big5").encode("ASCII-8BIT") }
        res << t.() { "a\x81\x30\x81\x30b".force_encoding("GB18030").encode("ASCII-8BIT") }
        res << t.() { "a\xa3\xe1b".force_encoding("Big5-HKSCS").encode("BINARY", undef: :replace) }
        res << t.() { "ab\n".force_encoding("GBK").encode("ASCII-8BIT", crlf_newline: true) }
        res << t.() { "a\u3042".encode("UTF-16LE").encode("ASCII-8BIT") }
        res << t.() { "ab".encode("UTF-16").encode("ASCII-8BIT") }
        res << t.() { "a\x80".force_encoding("US-ASCII").encode("ASCII-8BIT") }
        res << t.() { "a\u3042".encode("ASCII-8BIT", xml: :text) }
        res
        "##,
    );
}

/// The carriers convert among themselves by their own tables, the two
/// ISO-2022-JP-KDDI forms included, and say which hop refused (#2902).
#[test]
fn carrier_emoji_cross_the_kddi_line() {
    run_test_once(
        r##"
        t = ->(&b) { begin; v = b.call; v.is_a?(String) ? [v.unpack1("H*"), v.encoding.to_s] : v; rescue => e; [e.class, e.message]; end }
        res = []
        carriers = %w[SJIS-DoCoMo SJIS-KDDI SJIS-SoftBank UTF8-DoCoMo UTF8-KDDI UTF8-SoftBank ISO-2022-JP-KDDI stateless-ISO-2022-JP-KDDI]
        # An emoji goes from carrier to carrier by their own tables, the two
        # ISO-2022-JP-KDDI forms included, whether or not Unicode has it.
        sun = "\u2600"
        carriers.each do |se|
          s = sun.encode(se)
          res << [se, s.unpack1("H*")] + carriers.map { |d| t.() { s.encode(d) } }
        end
        # Emoji only one carrier has, and the hop that refuses them.
        [["SJIS-DoCoMo", "f9d4"], ["SJIS-SoftBank", "f7b1"], ["SJIS-KDDI", "f3e7"], ["SJIS-DoCoMo", "f9af"], ["ISO-2022-JP-KDDI", "1b2442785b1b2842"], ["stateless-ISO-2022-JP-KDDI", "92f8db"]].each do |se, hex|
          s = [hex].pack("H*").force_encoding(se)
          res << [se, hex] + (carriers - [se] + %w[UTF-8 Shift_JIS ISO-2022-JP]).map { |d|
            [t.() { s.encode(d) }, t.() { s.encode(d, undef: :replace) }, t.() { s.encode(d, fallback: ->(c) { "<#{c.unpack1('H*')}:#{c.encoding}>" }) }]
          }
        end
        # A cell the carrier holds nothing for is refused, and replaced, where
        # it is read.
        %w[SJIS-DoCoMo SJIS-KDDI SJIS-SoftBank].each do |se|
          s = "a\x85\x40b".b.force_encoding(se)
          res << (carriers - [se] + %w[UTF-8 EUC-JP US-ASCII]).map { |d| [t.() { s.encode(d) }, t.() { s.encode(d, undef: :replace) }] }
        end
        # Malformed bytes are the source's, with or without a replacement, and
        # the newline decorators run once behind the last hop.
        carriers.first(6).each do |se|
          s = ("a" + sun.encode(se).b + "\xff".b + "b\n").force_encoding(se)
          res << (carriers - [se] + %w[UTF-8 Windows-31J UTF-16LE]).map { |d|
            [t.() { s.encode(d) }, t.() { s.encode(d, invalid: :replace) }, t.() { s.encode(d, invalid: :replace, replace: "*", crlf_newline: true) }]
          }
          u = ("a\r\n" + sun.encode(se).b + "\n").force_encoding(se)
          res << (carriers - [se]).map { |d| [t.() { u.encode(d, crlf_newline: true) }, t.() { u.encode(d, universal_newline: true) }] }
        end
        # Of two characters refused by different hops, the first in the text is
        # the error.
        %w[SJIS-DoCoMo UTF8-DoCoMo SJIS-KDDI UTF8-SoftBank].each do |se|
          s = "a\u3042\u{1f600}b".encode(se)
          res << %w[US-ASCII ISO-8859-1 ASCII-8BIT EUC-KR].map { |d| t.() { s.encode(d) } }
          res << t.() { ("\u{1f600}".encode(se) + "\u3042".encode(se)).encode("US-ASCII") }
        end
        res
        "##,
    );
}
