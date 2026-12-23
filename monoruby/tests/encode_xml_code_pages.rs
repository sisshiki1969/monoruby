extern crate monoruby;
use monoruby::tests::*;

// #2935, #2936: `xml:` as a decorator on the ordinary conversion, and
// the cells single-byte code pages leave unassigned.

/// `xml:` does not change the path a text takes: carrier emoji convert
/// by the carriers' own tables, a refused character is a numeric
/// reference only when it has a Unicode meaning (otherwise it is the
/// error, and the fallback's), and what is inserted is behind the
/// decorators (#2935). One source character that becomes two on the
/// way keeps the one that converts.
#[test]
fn xml_is_a_decorator_on_the_conversion() {
    run_test_once(
        r##"
        t = ->(&b) { begin; v = b.call; v.is_a?(String) ? [v.b, v.encoding.to_s] : v; rescue => e; [e.class, e.message]; end }
        res = []
        log = []
        fb = ->(c) { log << [c.bytes, c.encoding.to_s]; "[#{c.unpack1('H*')}<]" }
        # The text takes the path it takes without the option: carrier emoji
        # convert by the carriers' own tables, with no Unicode in between.
        s = "\u{1f600}".encode("SJIS-DoCoMo")
        res << t.() { s.encode("SJIS-KDDI", xml: :text) }
        res << t.() { s.encode("UTF8-DoCoMo", xml: :text) }
        res << t.() { ("<" + s.b + "&").force_encoding("SJIS-DoCoMo").encode("UTF8-KDDI", xml: :attr) }
        res << t.() { "\xf9\xaf".force_encoding("SJIS-DoCoMo").encode("UTF8-KDDI", xml: :attr) }
        res << t.() { ("a<" + s.b).force_encoding("SJIS-DoCoMo").encode("US-ASCII", xml: :text) }
        res << t.() { ("a<" + s.b).force_encoding("SJIS-DoCoMo").encode("US-ASCII", xml: :text, fallback: fb) }
        # A cell of the source without a character has no reference to be written
        # as: it is the error, and so the fallback's.
        res << t.() { "a\xa9\xdf<".force_encoding("CP51932").encode("UTF-8", xml: :text, fallback: fb) }
        res << t.() { "a\x85\x40<".force_encoding("Windows-31J").encode("UTF-8", xml: :text, fallback: fb) }
        res << t.() { "a\x85\x40<".force_encoding("Windows-31J").encode("UTF-16LE", xml: :attr, fallback: fb) }
        res << t.() { "a\x85\x40<".force_encoding("Windows-31J").encode("UTF-8", xml: :text) }
        res << t.() { "a\x85\x40<".force_encoding("Windows-31J").encode("UTF-8", xml: :text, fallback: ->(_) { nil }) }
        res << t.() { "a\x81<".force_encoding("Windows-1252").encode("UTF-8", xml: :text, fallback: { "\x81".force_encoding("Windows-1252") => "?&" }) }
        res << t.() { "a\xff<".b.encode("UTF-8", xml: :text, fallback: fb) }
        # A character the destination lacks is a reference, and nobody is asked.
        res << t.() { "a\u3042<\u{1f600}&\u00e9".encode("US-ASCII", xml: :text, fallback: fb) }
        res << t.() { "a\u3042<\u{1f600}&\u00e9".encode("ISO-8859-1", xml: :attr, undef: :replace) }
        res << t.() { "a\u3042<\u{1f600}&\u00e9".encode("Shift_JIS", xml: :text) }
        res << t.() { "a\u3042<\u{1f600}&\u00e9".encode("Windows-1252", xml: :attr) }
        res << t.() { "a\u3042<\u{1f600}&\u00e9".encode("ISO-2022-JP", xml: :text) }
        res << t.() { "a\u3042<\u{1f600}&\u00e9".encode("UTF-16", xml: :attr) }
        res << t.() { "a\u3042<\u{1f600}&\u00e9".encode("IBM037", xml: :text) }
        res << t.() { "a\u3042<\uff71".encode("Shift_JIS").encode("ISO-8859-1", xml: :text) }
        res << t.() { "a\u3042<\uff71".encode("EUC-JP").encode("US-ASCII", xml: :attr) }
        res << t.() { "a<\u3042>".encode("ISO-2022-JP").encode("US-ASCII", xml: :text) }
        res << t.() { "\ufeffa<\u3042>".encode("UTF-16").encode("ISO-8859-1", xml: :attr) }
        res << t.() { "a<\u304c>".encode("UTF8-MAC").encode("US-ASCII", xml: :text) }
        res << t.() { "a\x8f\xab\xb1<".force_encoding("EUC-JP").encode("ISO-2022-JP", xml: :text) }
        # One character of the source that becomes two on the way, the second
        # refused: the first is converted.
        res << t.() { "\xf7\x40&".force_encoding("SJIS-KDDI").encode("US-ASCII", xml: :text) }
        res << t.() { "\xf7\x40&".force_encoding("SJIS-KDDI").encode("US-ASCII", fallback: fb) }
        res << t.() { "a\xf7\x40\xf7\x41b".force_encoding("SJIS-KDDI").encode("ISO-8859-1", fallback: ->(c) { "(#{c.ord.to_s(16)})" }) }
        # What is inserted is behind the decorators: not escaped, and no newline
        # of it rewritten.
        res << t.() { "a\n\x85\x40<\n".force_encoding("Windows-31J").encode("UTF-8", xml: :text, crlf_newline: true, fallback: ->(_) { "<\n>" }) }
        res << t.() { "a\xff<\n".force_encoding("Windows-31J").encode("UTF-8", xml: :attr, invalid: :replace, replace: "<\n>") }
        res << t.() { "a\xff<\n".force_encoding("Windows-31J").encode("UTF-8", xml: :text, invalid: :replace, replace: "<\n>", crlf_newline: true) }
        res << t.() { "a\xff<\n".force_encoding("Windows-31J").encode("UTF-16LE", xml: :attr, invalid: :replace, replace: "&", crlf_newline: true) }
        res << t.() { "a\xff<\u3042\n".force_encoding("UTF-8").encode("Shift_JIS", xml: :text, invalid: :replace) }
        res << t.() { "a\xff<".force_encoding("UTF-8").encode("Shift_JIS", xml: :text) }
        res << t.() { "a\r\n<\rb\u3042\r".encode("US-ASCII", xml: :attr, universal_newline: true) }
        res << t.() { "a\n<\u3042\n".encode("UTF-16LE", xml: :attr, crlf_newline: true) }
        # No conversion, the decorators alone; and the receiver's class.
        res << t.() { "a<\xff&\"'".encode("UTF-8", xml: :text) }
        res << t.() { "a<\xff&\"'".encode("UTF-8", xml: :attr) }
        res << t.() { "".encode("US-ASCII", xml: :attr) }
        res << t.() { "a<".encode("UTF-8", xml: :other) }
        res << t.() { "a<".encode("UTF-8", xml: nil) }
        res << t.() { "a<".encode("UTF-7", xml: :text) }
        res << t.() { "a<\u3042".encode("US-ASCII", xml: :text, replace: "\u3042") }
        c = Class.new(String)
        res << t.() { r = c.new("a<\u3042").encode("US-ASCII", xml: :text); [r, r.class == c] }
        res << t.() { r = +"a<\u3042>"; r.encode!("US-ASCII", xml: :attr); r }
        big = "<b>\u65e5\u672c</b> & caf\u00e9\n" * 3000
        res << t.() { r = big.encode("ISO-8859-1", xml: :text); [r.bytesize, r.b[0, 60], r.b[-40, 40], r.bytes.sum] }
        res << t.() { r = big.encode("Shift_JIS", xml: :text, crlf_newline: true); [r.bytesize, r.b[0, 60], r.bytes.sum] }
        res << t.() { r = big.encode("Shift_JIS").encode("US-ASCII", xml: :attr); [r.bytesize, r.b[0, 60], r.bytes.sum] }
        res << log
        # The same next to a cell without a character, which keeps the
        # text in front of the hop both are read by.
        fb = ->(c) { "[#{c.unpack1('H*')} #{c.encoding}]" }
        ["<\xF7\x40a\x85\x40", "\x85\x40<\xF7\x40\xF7\x40a"].each do |b|
          x = b.dup.force_encoding("SJIS-KDDI")
          %w[US-ASCII UTF-8 EUC-JP UTF-16LE CP50221].each do |d|
            res << t.() { x.encode(d, fallback: fb) }
            res << t.() { x.encode(d, xml: :text, fallback: fb) }
            res << t.() { x.encode(d, xml: :text) }
          end
        end
        # A control the destination's encoder refuses is a character like
        # any other: a reference, or the fallback's (#2892).
        %w[CP50221 ISO-2022-JP].each do |d|
          res << t.() { "a\e<b\u3042".encode(d, xml: :text) }
          res << t.() { "a\e<b\u3042".encode(d, xml: :attr, crlf_newline: true) }
          res << t.() { "a\x0e<\nb".encode(d, xml: :text, crlf_newline: true, fallback: ->(c) { "<#{c.unpack1('H*')}>" }) }
          res << t.() { "a\e<b".encode("Shift_JIS").encode(d, xml: :text) }
        end
        res << t.() { "a\e<b".encode("ISO-2022-JP-KDDI", xml: :text) }
        res
        "##,
    );
}

/// A byte a code page assigns no character to is an undefined
/// conversion in both directions, for the Windows code pages, the
/// ISO-8859 parts with holes and KOI8-U (whose table is not KOI8-RU's),
/// and Windows-1255 writes the Hebrew presentation forms as letter
/// and point (#2936).
#[test]
fn unassigned_cells_of_code_pages_are_undefined_conversions() {
    run_test_once(
        r##"
        t = ->(&b) { begin; v = b.call; v.is_a?(String) ? [v.b, v.encoding.to_s] : v; rescue => e; [e.class, e.message]; end }
        res = []
        pages = %w[Windows-1250 Windows-1251 Windows-1252 Windows-1253 Windows-1254 Windows-1255 Windows-1257 ISO-8859-3 ISO-8859-6 ISO-8859-7 ISO-8859-8 KOI8-U]
        # Every byte of the high half: the character it holds, or none.
        pages.each do |n|
          cells = (0x80..0xff).map { |b| b.chr.force_encoding(n).encode("UTF-8").ord rescue nil }
          res << [n, cells.count(nil), cells.compact.sum, cells.each_with_index.sum { |c, i| (c || 1) * (i + 1) % 65521 }]
          # and the way back, for every character of the BMP
          back = 0
          (0x80..0xffff).each do |cp|
            next if (0xd800..0xdfff).cover?(cp)
            r = begin; [cp].pack("U").encode(n); rescue Encoding::UndefinedConversionError; nil; end
            back += cp * 31 + r.bytes.sum * (r.bytesize + 1) if r
          end
          res << back
        end
        # An unassigned cell is an undefined conversion, whatever the destination:
        # `undef:` and `fallback:` see it, `invalid:` does not.
        res << t.() { "a\x81b".force_encoding("Windows-1252").encode("UTF-8") }
        res << t.() { "a\x81b".force_encoding("Windows-1252").encode("UTF-16LE") }
        res << t.() { "a\x81b".force_encoding("Windows-1252").encode("ISO-8859-1") }
        res << t.() { "a\x81b".force_encoding("Windows-1252").encode("Shift_JIS") }
        res << t.() { "a\x81b".force_encoding("Windows-1252").encode("ASCII-8BIT") }
        res << t.() { "a\x83b".force_encoding("Windows-1250").encode("UTF-8", undef: :replace) }
        res << t.() { "a\x83b".force_encoding("Windows-1250").encode("UTF-8", invalid: :replace) }
        res << t.() { "a\xa5b".force_encoding("ISO-8859-3").encode("UTF-8") }
        res << t.() { "a\xa5b".force_encoding("ISO-8859-3").encode("UTF-8", invalid: :replace) }
        res << t.() { "a\xa5b".force_encoding("ISO-8859-3").encode("US-ASCII", undef: :replace, replace: "*") }
        res << t.() { "a\xaeb".force_encoding("ISO-8859-7").encode("UTF-8", fallback: ->(c) { "[#{c.unpack1('H*')} #{c.encoding}]" }) }
        res << t.() { "a\xd9b".force_encoding("Windows-1255").encode("UTF-8", xml: :text) }
        res << t.() { "a\xc1b".force_encoding("ISO-8859-6").valid_encoding? }
        res << t.() { "\xae\xbe".force_encoding("KOI8-U").encode("UTF-8") }
        res << t.() { "\u255d\u256c\u045e\u040e".encode("KOI8-U", undef: :replace) }
        # The way back: a C1 control has no cell in a Windows code page.
        res << t.() { "\u0081".encode("Windows-1252") }
        res << t.() { "a\u0081\u20ac\u00e9".encode("Windows-1252", undef: :replace) }
        res << t.() { "a\u0081\u20ac\u00e9".encode("Windows-1252", xml: :text) }
        res << t.() { "\u0080\u00a0\u05d0".encode("ISO-8859-8") }
        res << t.() { "\u00a5".encode("ISO-8859-3") }
        # Windows-1255 writes a Hebrew letter with its point as the two.
        res << t.() { "\ufb2e\ufb1d\ufb2c\u05d0".encode("Windows-1255") }
        res << t.() { "\ufb37".encode("Windows-1255") }
        res << t.() { "\ufb2e".encode("ISO-8859-8") }
        # A converter stops at the cell and says so.
        res << t.() { ec = Encoding::Converter.new("Windows-1252", "UTF-8"); d = +""; r = ec.primitive_convert(+"a\x81b", d); [r, d, ec.primitive_errinfo] }
        res << t.() { ec = Encoding::Converter.new("ISO-8859-6", "UTF-8", undef: :replace); ec.convert("a\xa2b") }
        # Long texts, where the table is searched rather than walked.
        long = "caf\u00e9 na\u00efve \u20ac \u0160\u0161 \u00df" * 500
        res << t.() { r = long.encode("Windows-1252"); [r.bytesize, r.bytes.sum, r.encode("UTF-8") == long] }
        heb = "\u05d0\u05d1\u05d2 \u20aa \ufb2e " * 500
        res << t.() { r = heb.encode("Windows-1255"); [r.bytesize, r.bytes.sum] }
        res << t.() { ("\u0434\u0456\u0454 " * 500).encode("KOI8-U").bytes.sum }
        res << t.() { (long + "\u3042").encode("Windows-1252") }
        res
        "##,
    );
}
