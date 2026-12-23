extern crate monoruby;
use monoruby::tests::*;

// Which hop of a conversion an error names. A conversion is a chain of
// CRuby's transcoders (`Shift_JIS -> UTF-8 -> CP51932 -> CP50221`), and
// an error is the hop's that met it, under the names that hop's
// transcoder gives its two ends (#2994).

/// Drives a converter to the end of `src` and collects what each step
/// that stopped reported, and the text written.
const DRIVE: &str = r##"
        drive = ->(from, to, src) do
          ec = Encoding::Converter.new(from, to)
          src = src.b
          out = +""
          log = []
          12.times do
            r = ec.primitive_convert(src, out)
            log << ec.primitive_errinfo
            break if r == :finished
            e = ec.last_error
            log << [e.message, e.source_encoding_name, e.destination_encoding_name]
          end
          [from, to, log, out.b]
        end
        encode = ->(from, to, src) do
          src.dup.force_encoding(from).encode(to).b
        rescue Encoding::UndefinedConversionError => e
          [e.message, e.source_encoding_name, e.destination_encoding_name, e.error_char.b, e.error_char.encoding.to_s]
        rescue Encoding::InvalidByteSequenceError => e
          [e.message, e.source_encoding_name, e.destination_encoding_name, e.error_bytes, e.readagain_bytes]
        end
"##;

fn check(body: &str) {
    run_test_once(&format!("{DRIVE}\n{body}"));
}

/// A cell of the source that stands for no character is refused by the
/// first hop with a table, however far the conversion goes on.
#[test]
fn an_unassigned_cell_is_the_first_table_s() {
    check(
        r##"
        res = []
        cells = {
          "EUC-JP" => "\xA9\xA1A", "CP51932" => "\xA9\xA1A", "eucJP-ms" => "\xA9\xA1A",
          "EUC-JIS-2004" => "\x8F\xA2\xAFA",
          "Shift_JIS" => "\x81\xADA", "Windows-31J" => "\x81\xADA",
          "SJIS-DoCoMo" => "\x81\xADA", "SJIS-KDDI" => "\x81\xADA", "SJIS-SoftBank" => "\x81\xADA",
          "ISO-2022-JP" => "\e$B)!\e(BA", "stateless-ISO-2022-JP" => "\x92\xA9\xA1A",
          "CP50220" => "\e$B#!\e(BA", "CP50221" => "\e$B#!\e(BA",
          "ISO-8859-3" => "\xA5A",
        }
        cells.each do |from, src|
          %w[UTF-8 UTF-16LE ISO-8859-1 EUC-JP Shift_JIS ISO-2022-JP CP50221 CP50220
             stateless-ISO-2022-JP ISO-2022-JP-KDDI SJIS-KDDI SJIS-DoCoMo UTF8-SoftBank IBM037].each do |to|
            next if from == to
            res << drive.(from, to, src) << encode.(from, to, src)
          end
        end
        res
        "##,
    );
}

/// The two neighbours a table spells its own way: `cp51932` is what the
/// hop out of CP5022x writes and `CP51932` what the next one reads, and
/// `UTF8-DOCOMO` is next to `SJIS-DOCOMO` only.
#[test]
fn a_hop_is_named_by_its_own_transcoder() {
    check(
        r##"
        res = []
        ["\xFF", "\x81\xFFA", "\xF9\x96A"].each do |src|
          %w[UTF-8 EUC-JP CP50221 UTF8-DoCoMo SJIS-KDDI].each do |to|
            res << drive.("SJIS-DoCoMo", to, src) << encode.("SJIS-DoCoMo", to, src)
          end
        end
        %w[UTF-8 UTF8-KDDI UTF8-DoCoMo].each do |from|
          %w[SJIS-DoCoMo SJIS-KDDI SJIS-SoftBank].each do |to|
            ["\xFFA", "\xE3\x81A"].each { |src| res << drive.(from, to, src) << encode.(from, to, src) }
          end
        end
        res
        "##,
    );
}

/// An ESC that starts no escape sequence is malformed alone: the byte
/// after it is text again, or the ESC of a sequence that is one. It was
/// lost, and the kanji after `ESC ESC $ B` came out as ASCII.
#[test]
fn an_escape_that_starts_no_sequence_keeps_the_next_byte() {
    check(
        r##"
        res = []
        %w[ISO-2022-JP CP50221 CP50220 ISO-2022-JP-KDDI].each do |from|
          ["a\eb", "\e\e$B0l\e(B", "\e[31mred\e[0m", "\e$B0l\eA\e(B", "\e", "\e$", "\e(", "\e$C", "a\e\e"].each do |src|
            res << drive.(from, "UTF-8", src) << encode.(from, "UTF-8", src)
            bin = src.dup.force_encoding(from)
            res << bin.encode("UTF-8", invalid: :replace).b
            ec = Encoding::Converter.new(from, "UTF-8", invalid: :replace)
            res << (ec.convert(src) + ec.finish).b
            # The same bytes, one at a time.
            ec = Encoding::Converter.new(from, "EUC-JP")
            res << src.each_byte.map { |b| ec.convert(b.chr).b rescue [$!.message, ec.putback] }
            res << (ec.finish.b rescue $!.message)
          end
        end
        res
        "##,
    );
}

/// What stands in front of a malformed run is converted first, through
/// every hop: its text is written and its errors come first.
#[test]
fn the_text_in_front_of_a_malformed_run_comes_first() {
    check(
        r##"
        res = []
        %w[ISO-2022-JP CP50221 CP50220].each do |from|
          %w[UTF-8 CP51932 stateless-ISO-2022-JP Shift_JIS].each do |to|
            ["\e$B0l#!\eXA", "\e$B0l)!\x7FA", "ab\xFFc"].each do |src|
              res << drive.(from, to, src) << encode.(from, to, src)
              ec = Encoding::Converter.new(from, to)
              left = src.b
              12.times do
                out = +""
                r = ec.primitive_convert(left, out, nil, 1)
                res << [r, out.b, left.dup]
                break if r == :finished
              end
            end
          end
        end
        res << encode.("ISO-2022-JP-KDDI", "UTF-8", "\e$B)!\eXA")
        res
        "##,
    );
}

/// ISO-2022-JP-KDDI is on KDDI's own line: its emoji reach the carriers'
/// encodings without a stop at UTF-8, where most have no character.
#[test]
fn kddi_emoji_reach_the_carriers_through_a_converter() {
    check(
        r##"
        res = []
        ["\e$Bu+\e(BA", "\e$By!0l\e(B", "\e$B0l"].each do |src|
          %w[UTF8-KDDI SJIS-KDDI SJIS-DoCoMo SJIS-SoftBank UTF8-DoCoMo UTF-8].each do |to|
            res << drive.("ISO-2022-JP-KDDI", to, src)
          end
        end
        res
        "##,
    );
}

/// A half-width kana ISO-8859-1 has no cell for is named as itself, not
/// as the full-width kana CP50220 writes for it.
#[test]
fn a_kana_read_from_cp50220_is_named_as_it_was_read() {
    check(
        r##"
        %w[ISO-8859-1 IBM037 UTF-16LE ISO-2022-JP].flat_map do |to|
          ["\e(I1\e(BA", "\xB1A", "\x0E1\x0FA"].flat_map do |src|
            [drive.("CP50220", to, src), encode.("CP50220", to, src)]
          end
        end
        "##,
    );
}

/// ESC, SO and SI are no text of ISO-2022-JP-KDDI's writer, which reads
/// them as malformed; the error names that hop and the byte.
#[test]
fn a_control_the_kddi_writer_refuses_names_its_hop() {
    check(
        r##"
        %w[UTF-8 EUC-JP SJIS-KDDI stateless-ISO-2022-JP-KDDI].flat_map do |from|
          ["a\eb", "\x0Ea"].map { |src| [drive.(from, "ISO-2022-JP-KDDI", src), encode.(from, "ISO-2022-JP-KDDI", src)] }
        end
        "##,
    );
}
