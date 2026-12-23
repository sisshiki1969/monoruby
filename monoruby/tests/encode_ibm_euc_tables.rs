extern crate monoruby;
use monoruby::tests::*;

// #2668: the DOS code pages that had no converter (IBM857, IBM860 to
// IBM865, IBM869), the EUC-JP variants that converted through EUC-JP's
// table (EUC-JIS-2004 is JIS X 0213, eucJP-ms has its own vendor rows
// and user-defined area, CP51932 has no cell behind 8F), and the path
// an UndefinedConversionError and `search_convpath` name for the
// encodings that do not hang off UTF-8.

/// Each code page's high half as CRuby maps it, both ways, and the
/// converter API on top of it.
#[test]
fn ibm_code_pages_convert() {
    run_test_once(
        r##"
        t = ->(&b) { begin; v = b.call; v.is_a?(String) ? [v.bytes, v.encoding.to_s] : v; rescue => e; [e.class, e.message]; end }
        res = []
        pages = %w[IBM857 IBM860 IBM861 IBM862 IBM863 IBM864 IBM865 IBM869]
        pages.each do |e|
          res << (0x80..0xff).map { |b| begin; b.chr.force_encoding(e).encode("UTF-8").ord; rescue Encoding::UndefinedConversionError; -1; end }
          res << (0x80..0xff).count { |b| s = b.chr.force_encoding(e); begin; s.encode("UTF-8").encode(e) == s; rescue; false; end }
          res << (0x00..0x7f).all? { |b| b.chr.force_encoding(e).encode("UTF-8") == b.chr }
          res << t.() { "\u00e7\u20ac\u3042".encode(e, undef: :replace) }
          res << t.() { "\u3042".encode(e) }
          res << t.() { "\u3042".encode("EUC-JP").encode(e) }
          res << t.() { "\xd5".force_encoding(e).encode("UTF-16LE") }
          res << t.() { "\xd5\xff".force_encoding(e).encode("Shift_JIS", undef: :replace) }
          res << t.() { Encoding::Converter.search_convpath(e, "Shift_JIS").map { |p| p.map(&:to_s) } }
          res << t.() { ec = Encoding::Converter.new("UTF-8", e); [ec.convert("ab\u00e7"), ec.finish].map(&:bytes) }
          res << t.() { ec = Encoding::Converter.new(e, "UTF-8"); d = "".dup; [ec.primitive_convert("\x80\xd5".b, d), d, ec.primitive_errinfo] }
          res << t.() { ec = Encoding::Converter.new("UTF-8", e); d = "".dup; [ec.primitive_convert("\u3042".dup, d), d, ec.primitive_errinfo] }
        end
        res
        "##,
    );
}

/// Every two-byte cell and every cell behind 8F of the three variants,
/// folded, and the characters and cells that tell them apart from
/// EUC-JP: U+00E9 is `A9 DF` in EUC-JIS-2004 and `8F AB B1` elsewhere.
#[test]
fn euc_jp_variants_have_their_own_tables() {
    run_test_once(
        r##"
        t = ->(&b) { begin; v = b.call; v.is_a?(String) ? [v.bytes, v.encoding.to_s] : v; rescue => e; [e.class, e.message]; end }
        # Every two-byte cell and every cell behind 8F, read and written back:
        # a fold of what each decodes to, how many decode, how many come back
        # as the same bytes.
        sum = ->(e, lead) {
          h = 0; n = 0; back = 0; bad = 0
          (0xa1..0xfe).each do |r|
            (0xa1..0xfe).each do |c|
              s = (lead + [r, c]).pack("C*").force_encoding(e)
              begin
                u = s.encode("UTF-8")
                h = (h * 31 + u.ord + u.size) % 0x1fffffffffffff
                n += 1
                back += 1 if u.encode(e) == s
              rescue Encoding::UndefinedConversionError
                h = (h * 31 + 1) % 0x1fffffffffffff
              rescue Encoding::InvalidByteSequenceError
                bad += 1
              end
            end
          end
          [h, n, back, bad]
        }
        res = %w[eucJP-ms CP51932 EUC-JIS-2004].map { |e| [e, sum.(e, []), sum.(e, [0x8f])] }
        # The characters the variants spell differently from EUC-JP.
        chars = ["\u00e9", "\u00a5", "\u203e", "\uff5e", "\u2225", "\uff0d", "\u2460", "\u3231", "\u2252",
                 "\u{20b9f}", "\u{2a6b2}", "\u304b\u309a", "\ue000", "\ue757", "\u4e02", "\u9fa5", "\uffe2"]
        %w[EUC-JP eucJP-ms CP51932 EUC-JIS-2004].each do |e|
          res << chars.map { |ch| begin; ch.encode(e).unpack1("H*"); rescue => err; err.class.to_s; end }
        end
        cells = ["\xa9\xdf", "\xad\xa1", "\xf5\xa1", "\xfe\xfe", "\x8f\xa1\xa1", "\x8f\xb0\xa1", "\x8f\xf5\xa1",
                 "\x8f\xfe\xf6", "\x8e\xb1", "\xa1\xc1", "\xa1\xc0", "\xa4\xf7", "\xfc\xfc"]
        %w[EUC-JP eucJP-ms CP51932 EUC-JIS-2004].each do |e|
          res << cells.map { |s| begin; s.dup.force_encoding(e).encode("UTF-8").codepoints; rescue => err; [err.class.to_s, err.message]; end }
        end
        res << t.() { "\u00e9".encode("EUC-JIS-2004") }
        res << t.() { "a\u00e9\u3042".encode("EUC-JIS-2004").encode("Shift_JIS", undef: :replace) }
        res << t.() { "\u{20b9f}".encode("UTF-16LE").encode("EUC-JIS-2004") }
        res << t.() { ec = Encoding::Converter.new("UTF-8", "EUC-JIS-2004"); [ec.convert("\u00e9\u{20b9f}"), ec.finish].map(&:bytes) }
        res << t.() { ec = Encoding::Converter.new("eucJP-ms", "UTF-8"); [ec.convert("\xf5\xa1\x8f\xf5\xa1".b), ec.finish].map(&:codepoints) }
        res << t.() { "\xa4\xa2\x8f\xb0\xa1".force_encoding("CP51932").encode("UTF-8") }
        res << t.() { "\xa4\xa2\x8f\xb0\xa1".force_encoding("CP51932").encode("UTF-8", invalid: :replace).codepoints }
        res
        "##,
    );
}

/// The message names the hops CRuby's converter is made of, whichever
/// of them refused, and `search_convpath` answers the same path for
/// every pair of encodings.
#[test]
fn conversion_path_in_messages_and_convpath() {
    run_test_once(
        r##"
        t = ->(&b) { begin; v = b.call; v.is_a?(String) ? [v.bytes, v.encoding.to_s] : v; rescue => e; [e.class, e.message]; end }
        res = []
        # The path CRuby names, for the destinations that hang off another
        # encoding than UTF-8.
        %w[SJIS-DoCoMo SJIS-KDDI SJIS-SoftBank stateless-ISO-2022-JP ISO-2022-JP IBM037 CP50220 CP50221
           ISO-2022-JP-KDDI stateless-ISO-2022-JP-KDDI UTF8-MAC IBM857].each do |d|
          res << t.() { "\u00e9".encode(d) }
          res << t.() { "\u{1f600}".encode("UTF-16LE").encode(d) }
          res << begin
            "\u00e9".encode(d); nil
          rescue Encoding::UndefinedConversionError => e
            [e.source_encoding_name, e.destination_encoding_name, e.error_char.unpack1("H*"), e.error_char.encoding.to_s,
             e.source_encoding.to_s, e.destination_encoding.to_s]
          end
          res << t.() { ec = Encoding::Converter.new("UTF8-MAC", d); ec.convert("\u0e01") }
        end
        # An undefined cell of the source names the whole path too.
        %w[Shift_JIS UTF-16LE EUC-JP stateless-ISO-2022-JP SJIS-KDDI IBM037 ISO-2022-JP-KDDI].each do |d|
          res << t.() { "\xa9\xdf".force_encoding("CP51932").encode(d) }
          res << t.() { "\x8f\xb0\xa1".force_encoding("EUC-JIS-2004").encode(d) }
        end
        res << t.() { "\u{1f600}".encode("SJIS-DoCoMo").encode("UTF8-MAC") }
        res << t.() { "\u{1f600}".encode("SJIS-KDDI").encode("EUC-JP") }
        res << begin
          ec = Encoding::Converter.new("UTF-8", "ISO-2022-JP-KDDI"); ec.convert("\u00e9"); nil
        rescue Encoding::UndefinedConversionError => e
          [e.message, e.source_encoding_name, e.error_char.unpack1("H*"), e.error_char.encoding.to_s]
        end
        # Every pair of encodings: the path's length and a fold of its names.
        list = Encoding.list
        n = 0; h = 0; none = 0
        list.each do |a|
          list.each do |b|
            next if a == b
            begin
              path = Encoding::Converter.search_convpath(a, b)
              n += path.size
              path.flatten.each { |e| e.to_s.each_byte { |c| h = (h * 31 + c) % 0x1fffffffffffff } }
            rescue Encoding::ConverterNotFoundError
              none += 1
            end
          end
        end
        res << [n, h, none]
        [%w[SJIS-DoCoMo SJIS-KDDI], %w[CP50220 Shift_JIS], %w[UTF-16LE IBM037], %w[ISO-2022-JP ISO-2022-JP-KDDI],
         %w[EUC-JP Shift_JIS], %w[UTF8-MAC stateless-ISO-2022-JP], %w[SJIS-SoftBank UTF8-DoCoMo],
         %w[CP50221 CP50220], %w[IBM037 EUC-JIS-2004]].each do |a, b|
          res << t.() { Encoding::Converter.search_convpath(a, b).map { |p| p.map(&:to_s) } }
          res << t.() { Encoding::Converter.new(a, b).convpath.map { |p| p.map(&:to_s) } }
        end
        res
        "##,
    );
}

/// The attributes of the error, next to its message: the hop that
/// refused, by the names its transcoder carries, and the character in
/// the encoding that hop reads.
#[test]
fn conversion_error_names_the_hop_that_refused() {
    run_test_once(
        r##"
        attrs = ->(&b) {
          begin
            b.call; nil
          rescue Encoding::UndefinedConversionError => e
            [e.message, e.source_encoding_name, e.destination_encoding_name, e.error_char.unpack1("H*"),
             e.error_char.encoding.to_s, e.source_encoding.to_s, e.destination_encoding.to_s]
          end
        }
        res = []
        # The hop between DoCoMo's two encodings spells its source in upper case.
        res << attrs.() { "\u00e9".encode("UTF8-DoCoMo").encode("SJIS-DoCoMo") }
        res << attrs.() { "\u00e9".encode("UTF8-KDDI").encode("SJIS-KDDI") }
        # A carrier emoji with no Unicode meaning, refused on the way out of UTF8-*.
        %w[SJIS-DoCoMo SJIS-KDDI SJIS-SoftBank UTF8-DoCoMo].each do |c|
          s = "\u{1f600}".encode(c)
          %w[UTF-8 EUC-JP UTF8-MAC UTF-16LE].each { |d| res << attrs.() { s.encode(d) } }
        end
        # An undefined cell of the source, named with the whole path.
        res << attrs.() { "\x8f\xb0\xa1".dup.force_encoding("EUC-JIS-2004").encode("Shift_JIS") }
        res << attrs.() { "\xa9\xdf".dup.force_encoding("CP51932").encode("ISO-2022-JP") }
        res << attrs.() { ec = Encoding::Converter.new("UTF-8", "ISO-2022-JP-KDDI"); ec.convert("\u00e9") }
        res << attrs.() { ec = Encoding::Converter.new("EUC-JIS-2004", "UTF-16LE"); ec.convert("\x8f\xb0\xa1".b) }
        res
        "##,
    );
}
