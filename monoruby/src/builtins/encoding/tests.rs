/// RbConfig's UNICODE_VERSION / UNICODE_EMOJI_VERSION name the
/// versions of the regexp engine's Unicode tables. naraku carries
/// newer tables than the pinned CRuby's Onigmo (18.0 against 4.0.9's
/// 17.0), so `startup.rb` puts the engine's versions over the vendored
/// snapshot's.
#[test]
fn rbconfig_unicode_version_is_the_engines() {
    let v = crate::tests::run_test_no_result_check(
        r#"[RbConfig::CONFIG["UNICODE_VERSION"], RbConfig::CONFIG["UNICODE_EMOJI_VERSION"], Encoding::UNICODE_VERSION]"#,
    );
    let v: Vec<String> = v
        .as_array_inner()
        .iter()
        .map(|s| s.as_rstring_inner().to_str().unwrap().to_string())
        .collect();
    assert_eq!(naraku_regex::UNICODE_VERSION, v[0]);
    assert_eq!(naraku_regex::UNICODE_EMOJI_VERSION, v[1]);
    assert_eq!(naraku_regex::UNICODE_VERSION, v[2]);
}

/// Every object with a record in `Globals::encoding_of_object` is an
/// `Encoding` constant and is kept alive. The records are keyed by
/// address: one left for an object that was replaced under its name
/// (`CESU_8` was listed twice) outlived the object, and the String
/// `"US-ASCII"` allocated in its cell made `force_encoding` answer
/// CESU-8.
#[test]
fn encoding_object_records_are_constants() {
    let globals = crate::Globals::new_test();
    let enc = super::encoding_class(&globals);
    let constants: Vec<u64> = globals
        .store
        .get_constant_names(enc)
        .into_iter()
        .filter_map(|name| globals.store.get_constant_noautoload(enc, name))
        .map(|v| v.id())
        .collect();
    let (objects, records) = globals.registered_encoding_objects();
    assert_eq!(objects.len(), records);
    assert!(
        records > 90,
        "only {records} Encoding objects have a record"
    );
    for v in objects {
        assert!(
            constants.contains(&v.id()),
            "{} has a record and is no constant",
            v.inspect(&globals.store)
        );
    }
}

/// The names `String#encode` has resolved (#2642): a name is found
/// only under the bytes it was given as, the table stops growing at
/// its capacity, and a name added to the encoding tables at run time
/// (`rb_enc_alias`, `rb_define_dummy_encoding`) empties it, since the
/// new name can change what a spelling stands for.
#[test]
fn the_encoding_name_memo_is_bounded_and_emptied_by_new_names() {
    use crate::value::Encoding as E;
    let mut globals = crate::Globals::new_test();
    assert_eq!(globals.memoized_encoding_name(b"utf-8"), None);
    globals.memoize_encoding_name((*b"utf-8").into(), E::Utf8(0));
    globals.memoize_encoding_name((*b"eucJP").into(), E::EUC_JP);
    assert_eq!(globals.memoized_encoding_name(b"utf-8"), Some(E::Utf8(0)));
    assert_eq!(globals.memoized_encoding_name(b"eucJP"), Some(E::EUC_JP));
    assert_eq!(globals.memoized_encoding_name(b"UTF-8"), None);
    assert_eq!(globals.memoized_encoding_name(b""), None);
    for i in 0..1000 {
        globals.memoize_encoding_name(format!("name-{i}").into_bytes().into(), E::UsAscii);
    }
    assert_eq!(globals.memoized_encoding_name(b"name-0"), Some(E::UsAscii));
    assert_eq!(globals.memoized_encoding_name(b"name-999"), None);
    assert_eq!(globals.memoized_encoding_name(b"utf-8"), Some(E::Utf8(0)));

    globals.add_encoding_alias("MY-UTF8".to_string(), "UTF-8".to_string());
    assert_eq!(globals.memoized_encoding_name(b"utf-8"), None);
    assert_eq!(globals.memoized_encoding_name(b"name-0"), None);

    globals.memoize_encoding_name((*b"utf-8").into(), E::Utf8(0));
    let obj = crate::Value::nil();
    globals.push_encoding(obj);
    assert_eq!(globals.memoized_encoding_name(b"utf-8"), None);
}

/// The same through Ruby: a name that is not a constant (the String
/// operand of `force_encoding`) is read as a name whatever cell it
/// sits in, also after the constant's object is gone.
#[test]
fn force_encoding_by_name_after_collections() {
    crate::tests::run_test_once(
        r##"
            res = []
            3.times do
              GC.start
              names = Array.new(20_000) { |i| i.even? ? "US-ASCII".dup : "ISO-8859-7".dup }
              res << names.map { |n| "a".dup.force_encoding(n).encoding.to_s }.tally
            end
            res
            "##,
    );
}

#[test]
fn newly_registered_encodings_match_cruby() {
    // Ten names that raised `unknown encoding name` — or, for
    // CP852 / CP855 / CP950 / CP951, resolved to a *relative* —
    // until #1555. Each is byte-structurally identical to an
    // encoding already here (checked over every one- and two-byte
    // sequence), so they ride its walk and keep their own name.
    crate::tests::run_test_once(
        r##"
            names = %w[CP852 CP855 CP950 CP951 GB1988 IBM037 IBM720
                       ISO-2022-JP-2 ISO-2022-JP-KDDI Windows-874
                       CP720 CP874 ebcdic-cp-us ISO2022-JP2
                       IBM852 IBM855 Big5 Big5-HKSCS]
            sample = ["\x41\x42", "\xE6\x9D\x94", "\xA4\xA2", "\x81\xA0",
                      "\xFF", "\xA1\x40", "\x0a"]
            names.map { |n|
              e = Encoding.find(n)
              [n, e.name, e.names.sort, e.dummy?, e.ascii_compatible?,
               sample.map { |s|
                 t = s.b.dup.force_encoding(e)
                 [t.valid_encoding?, t.length]
               }]
            }
            "##,
    );
}

/// `unquote_error_bytes` reads back what `quote_error_bytes` wrote,
/// the mnemonics included: an error message's leading quoted run is
/// where `error_char` comes from when the failing hop does not read
/// UTF-8 (#2668).
#[test]
fn quoted_error_bytes_read_back() {
    use crate::value::transcode::quote_error_bytes;
    let all: Vec<u8> = (0u8..=255).collect();
    for bytes in [
        &all[..],
        b"\x8f\xab\xb1",
        b"\x07\x08\t\n\x0b\x0c\r\x1b",
        b"a\"b\\c",
        b"",
    ] {
        let msg = format!(
            "{} to UTF-8 in conversion from X to UTF-8 to Y",
            quote_error_bytes(bytes)
        );
        assert_eq!(super::unquote_error_bytes(&msg).as_deref(), Some(bytes));
    }
    // Not a quoted run, or one that does not end.
    assert_eq!(
        super::unquote_error_bytes("U+00E9 from UTF-8 to EUC-JP"),
        None
    );
    assert_eq!(super::unquote_error_bytes("\"\\xC3"), None);
    assert_eq!(super::unquote_error_bytes("\"\\xZZ\""), None);
}

#[test]
fn the_euc_jp_family_keeps_its_own_names() {
    // `eucJP-ms`, `CP51932` and `EUC-JIS-2004` share EUC-JP's byte
    // structure exactly — checked over every one- and two-byte
    // sequence against CRuby — and differ only in their mapping
    // tables. They used to collapse onto EUC-JP, so a string asked
    // to be `CP51932` came back labelled `EUC-JP` while
    // `Encoding.find` answered correctly (#1562).
    crate::tests::run_test_once(
        r##"
            sample = ["\x41\x42", "\xA4\xA2", "\x8E\xB1", "\x8F\xA1\xA1",
                      "\xE6\x9D\x94", "\xFF", "\xA1", "\x81\xA0"]
            %w[EUC-JP eucJP eucJP-ms euc-jp-ms CP51932
               EUC-JIS-2004 EUC-JISX0213
               stateless-ISO-2022-JP stateless-ISO-2022-JP-KDDI].map { |n|
              e = Encoding.find(n)
              [n, e.name, e.names.sort, e.dummy?, e.ascii_compatible?,
               "abc".b.dup.force_encoding(n).encoding.name,
               sample.map { |s|
                 t = s.b.dup.force_encoding(e)
                 [t.valid_encoding?, t.length]
               }]
            }
            "##,
    );
}

#[test]
fn stateless_iso_2022_jp_is_not_an_euc_jp_variant() {
    // CRuby names it with the EUC-JP family and monoruby read it
    // as one, but it is ISO-2022-JP's repertoire without the
    // escapes: ASCII plus a lead in 0x81..0x8F and a trail in
    // 0xA0..0xFF. The two disagree on 10182 of the one- and
    // two-byte sequences, so it has a walk of its own (#1562).
    crate::tests::run_test_once(
        r##"
            st = Encoding.find("stateless-ISO-2022-JP")
            eu = Encoding.find("EUC-JP")
            seqs = (0..255).flat_map { |x| [[x].pack("C"), [x, 0xA0].pack("C2"),
                                            [x, 0x41].pack("C2"), [x, 0xFF].pack("C2")] }
            agree = seqs.count { |s|
              a = s.dup.force_encoding(st); b = s.dup.force_encoding(eu)
              a.valid_encoding? == b.valid_encoding? && a.length == b.length
            }
            [seqs.size, agree,
             seqs.count { |s| s.dup.force_encoding(st).valid_encoding? }]
            "##,
    );
    // A `0x90..=0x99` lead names a two-byte set, so the sequence
    // is three bytes long; the walk read it as a stray byte and a
    // two-byte one (#1600).
    crate::tests::run_test_once(
        r##"
            st = "stateless-ISO-2022-JP"
            r = []
            [[0x92, 0xB0, 0xEC], [0x90, 0xB0, 0xEC], [0x91, 0xB0, 0xEC],
             [0x99, 0xB0, 0xEC], [0x81, 0xA1], [0x81, 0x41], [0x8E, 0xA1],
             [0x92, 0xB0], [0x92], [0x80], [0xA4, 0xA2],
             [0x41, 0x92, 0xB0, 0xEC, 0x42]].each do |bytes|
              s = bytes.pack("C*").force_encoding(st)
              r << [bytes.map { |b| "%02X" % b }.join, s.valid_encoding?, s.chars.size,
                    s.chars.map { |c| c.bytesize }]
            end
            r
            "##,
    );
}

#[test]
fn the_jis_family_converts_cell_to_cell_through_iso_2022_jp() {
    // The family is a line — ISO-2022-JP — stateless-ISO-2022-JP —
    // EUC-JP — Shift_JIS — with UTF-8 hanging off EUC-JP's end, so
    // a conversion inside it never asks Unicode. ISO-2022-JP was
    // outside that line, going through `encoding_rs`'s WHATWG
    // table instead: cells Unicode has no character for could not
    // reach it (#1609) and 343 characters CRuby refuses could
    // (#1612).
    crate::tests::run_test_once(
        r##"
            [["EUC-JP","ISO-2022-JP"],["ISO-2022-JP","EUC-JP"],["Shift_JIS","ISO-2022-JP"],
             ["ISO-2022-JP","Shift_JIS"],["EUC-JP","Shift_JIS"],["UTF-8","ISO-2022-JP"],
             ["ISO-2022-JP","UTF-8"],["stateless-ISO-2022-JP","EUC-JP"],
             ["ISO-2022-JP","stateless-ISO-2022-JP"],["stateless-ISO-2022-JP","ISO-2022-JP"]].map do |a, b|
              begin
                Encoding::Converter.new(a, b).convpath.map { |x| x.is_a?(Array) ? x.map(&:to_s) : x.to_s }
              rescue
                $!.class.to_s
              end
            end
            "##,
    );
    // A cell with no character crosses like any other, and the
    // duplicate-mapping rows keep JIS's reading rather than
    // Windows's.
    crate::tests::run_test_once(
        r##"
            [[0xA2,0xAF],[0xA1,0xBD],[0xA1,0xC1],[0xA1,0xF1],[0xA2,0xCC],[0xB0,0xEC],[0xFE,0xFE]].map do |l, t|
              e = [l, t].pack("C*").force_encoding("EUC-JP")
              [("%02X%02X" % [l, t]),
               begin; e.dup.encode("ISO-2022-JP").bytes; rescue; $!.class.to_s; end,
               begin; e.dup.encode("Shift_JIS").encode("ISO-2022-JP").bytes; rescue; $!.class.to_s; end,
               begin
                 Encoding::Converter.new("EUC-JP", "ISO-2022-JP").convert(e.dup).bytes
               rescue
                 $!.class.to_s
               end]
            end
            "##,
    );
    // Half-width katakana and JIS X 0212 have no ISO-2022-JP cell,
    // and no longer quietly become full-width ones.
    crate::tests::run_test_once(
        r##"
            r = []
            ["\u{FF71}", "\u{FF61}", "\u{2116}", "\u{00A5}", "\u{203E}"].each do |c|
              r << [c.codepoints, begin; c.encode("ISO-2022-JP").bytes; rescue; $!.class.to_s; end]
            end
            r << ("\u{4E00}\u{3042}".encode("ISO-2022-JP").bytes)
            r
            "##,
    );
    // The escape grammar, and the designation surviving a chunk:
    // it stays in effect across `#convert`, and the closing escape
    // comes from `#finish`.
    crate::tests::run_test_once(
        r##"
            e = "ISO-2022-JP"
            r = []
            [[0x1B,0x24,0x42,0x30,0x6C,0x1B,0x28,0x42], [0x1B,0x24,0x42,0x30,0x6C],
             [0x1B,0x24,0x40,0x30,0x6C,0x1B,0x28,0x42], [0x1B,0x28,0x4A,0x5C,0x1B,0x28,0x42],
             [0x1B,0x24,0x42,0x7E,0x7E,0x1B,0x28,0x42], [0x1B,0x24,0x42,0x20,0x21],
             [0x1B,0x24,0x42,0x21,0x7F], [0x1B,0x24,0x49,0x21], [0x1B], [0x1B,0x24], [0x80]].each do |bytes|
              s = bytes.pack("C*").force_encoding(e)
              r << [bytes.map { |b| "%02X" % b }.join,
                    begin; s.encode("stateless-ISO-2022-JP").bytes; rescue; [$!.class.to_s, $!.message]; end,
                    begin; s.encode("UTF-8").codepoints; rescue; $!.class.to_s; end]
            end
            ec = Encoding::Converter.new("UTF-8", e)
            r << "\u{4E00}\u{3042}".each_char.map { |c| ec.convert(c).bytes }
            r << ec.finish.bytes
            ec2 = Encoding::Converter.new(e, "UTF-8")
            d = +""
            r << [ec2.primitive_convert([0x1B,0x24].pack("C*").dup.force_encoding(e), d, nil, nil, partial_input: true), d.bytes]
            r << [ec2.primitive_convert([0x42,0x30,0x6C].pack("C*").dup.force_encoding(e), d, nil, nil, partial_input: true), d.bytes]
            r << [ec2.primitive_convert("".dup.force_encoding(e), d), d.bytes]
            r
            "##,
    );
}

#[test]
fn iso_2022_jp_stops_where_the_destination_fills_not_where_the_error_is() {
    // The source is read in order, so a cap that stops among the
    // bytes *before* a malformed run reports the full destination
    // and leaves the run for the next call to trip over (#1609).
    crate::tests::run_test_once(
        r##"
            e = "ISO-2022-JP"
            [[0x41,0x80,0x42], [0x1B,0x24,0x42,0x30,0x6C,0x80], [0x1B,0x24,0x49,0x21]].map do |bytes|
              [bytes.map { |b| "%02X" % b }.join,
               (0..4).map do |cap|
                 ec = Encoding::Converter.new(e, "UTF-8")
                 d = +""; s = bytes.pack("C*").force_encoding(e)
                 r = ec.primitive_convert(s, d, nil, cap)
                 [r, d.bytes, s.bytes,
                  ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }]
               end]
            end
            "##,
    );
    // Stopping means stopping: an escape sequence that follows the
    // character the destination could not hold writes nothing, but
    // it is never read, so it stays in `src`.
    crate::tests::run_test_once(
        r##"
            e = "ISO-2022-JP"
            r = []
            { "cell+esc+ascii" => [0x1B,0x24,0x42,0x30,0x6C,0x1B,0x28,0x42,0x41,0x42],
              "cell+esc"       => [0x1B,0x24,0x42,0x30,0x6C,0x1B,0x28,0x42],
              "ascii+esc+cell" => [0x41,0x1B,0x24,0x42,0x30,0x6C] }.each do |name, bytes|
              (0..7).each do |cap|
                ec = Encoding::Converter.new(e, "UTF-8")
                s = bytes.pack("C*").force_encoding(e); d = +""
                r << [name, cap, ec.primitive_convert(s, d, nil, cap), d.bytes, s.bytes]
              end
              ec = Encoding::Converter.new(e, "US-ASCII")
              s = bytes.pack("C*").force_encoding(e); d = +""
              r << [name, ec.primitive_convert(s, d), d.bytes, s.bytes,
                    ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }]
            end
            r
            "##,
    );
}

#[test]
fn an_iso_2022_jp_destination_reads_through_the_character_that_did_not_fit() {
    // A cap stops the encoder on the character whose escape
    // sequence and cell do not both fit; that character is read,
    // the bytes after it are not, and the output already written
    // is held for the next call rather than left in `src` (#1609).
    crate::tests::run_test_once(
        r##"
            s = "stateless-ISO-2022-JP"
            [[0x41,0x92,0xA4,0xA2,0x42], [0x92,0xA4,0xA2,0x92,0xA4,0xA4],
             [0x41,0x80,0x42], [0x41,0x92,0xA4,0xA2,0x80,0x42],
             [0x41,0x91,0xA4,0xA2,0x42]].map do |bytes|
              [bytes.map { |b| "%02X" % b }.join,
               (0..11).map do |cap|
                 ec = Encoding::Converter.new(s, "ISO-2022-JP")
                 src = bytes.pack("C*").force_encoding(s); d = +""
                 [cap, ec.primitive_convert(src, d, nil, cap), d.bytes, src.bytes]
               end]
            end
            "##,
    );
    // A destination filled to the last byte is still full when
    // the stream ends in ASCII — the closing reset has nowhere to
    // run — and finished when the closing escape was what filled
    // it.
    crate::tests::run_test_once(
        r##"
            [["UTF-8", "EUC-JP", "ab"], ["UTF-8", "ISO-2022-JP", "ab"],
             ["stateless-ISO-2022-JP", "ISO-2022-JP", "ab"],
             ["UTF-8", "UTF-16BE", "ab"]].map do |s, d, str|
              bytes = str.dup.force_encoding(s)
              full = Encoding::Converter.new(s, d).convert(bytes.dup).bytesize
              [s, d, [full - 1, full, full + 1].map do |cap|
                ec = Encoding::Converter.new(s, d); src = bytes.dup; dst = +""
                [cap, ec.primitive_convert(src, dst, nil, cap), dst.bytes, src.bytes]
              end]
            end
            "##,
    );
}

#[test]
fn a_source_bound_for_iso_2022_jp_maps_a_cap_back_through_the_line() {
    // The cap counts ISO-2022-JP bytes, so a source that is not
    // already stateless-ISO-2022-JP has to map the offset back
    // along its own hop to say what it read — with or without a
    // malformed run waiting past it (#1609).
    crate::tests::run_test_once(
        r##"
            e = "ISO-2022-JP"
            [["EUC-JP", [0x41,0xA4,0xA2,0x42]], ["Shift_JIS", [0x41,0x82,0xA0,0x42]],
             ["UTF-8", [0x41,0xE3,0x81,0x82,0x42]], ["CP949", [0x41,0x42]],
             ["Shift_JIS", [0x41,0x82,0xA0,0x80,0x42]],
             ["UTF-8", [0x41,0xE3,0x81,0x82,0x80,0x42]]].map do |src, bytes|
              [src, bytes.map { |b| "%02X" % b }.join,
               (0..12).map do |cap|
                 ec = Encoding::Converter.new(src, e)
                 s = bytes.pack("C*").force_encoding(src); d = +""
                 [cap, ec.primitive_convert(s, d, nil, cap), d.bytes, s.bytes,
                  ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }]
               end]
            end
            "##,
    );
    // An ISO-2022-JP source that stops mid-escape is incomplete,
    // not malformed, and says so whatever the destination.
    crate::tests::run_test_once(
        r##"
            e = "ISO-2022-JP"
            r = []
            [[0x41,0x1B], [0x41,0x1B,0x24], [0x1B,0x24,0x42,0x30]].each do |bytes|
              [nil, 2].each do |cap|
                ["UTF-8", "stateless-ISO-2022-JP"].each do |d|
                  ec = Encoding::Converter.new(e, d)
                  s = bytes.pack("C*").force_encoding(e); dst = +""
                  r << [bytes.map { |b| "%02X" % b }.join, cap, d,
                        ec.primitive_convert(s, dst, nil, cap), dst.bytes, s.bytes,
                        ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }]
                end
                ec = Encoding::Converter.new(e, "UTF-8")
                s = bytes.pack("C*").force_encoding(e); dst = +""
                r << [bytes.map { |b| "%02X" % b }.join, cap, "partial",
                      ec.primitive_convert(s, dst, nil, cap, partial_input: true),
                      dst.bytes, s.bytes]
              end
            end
            r
            "##,
    );
}

#[test]
fn an_error_writing_iso_2022_jp_does_not_close_the_designation() {
    // The closing `ESC ( B` belongs to the end of the stream, and
    // an error is not one: writing it there put three bytes into
    // the destination that CRuby does not (#1609).
    crate::tests::run_test_once(
        r##"
            [["Shift_JIS", [0x41,0x82,0xA0,0x80,0x42]], ["UTF-8", [0x41,0xE3,0x81,0x82,0x80,0x42]],
             ["stateless-ISO-2022-JP", [0x41,0x92,0xA4,0xA2,0x80,0x42]]].map do |src, bytes|
              ec = Encoding::Converter.new(src, "ISO-2022-JP")
              s = bytes.pack("C*").force_encoding(src); d = +""
              [src, ec.primitive_convert(s, d), d.bytes, s.bytes,
               ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }]
            end
            "##,
    );
}

#[test]
fn a_capped_stateless_destination_holds_the_character_it_cut() {
    // Whatever the cap, a loop that keeps calling until it is
    // finished writes the same bytes: the half of a character
    // that did not fit is held for the next call, not dropped
    // (#1532).
    crate::tests::run_test_once(
        r##"
            e = "ISO-2022-JP"; s = "stateless-ISO-2022-JP"
            [[0x41,0x42,0x43], [0x41,0x1B,0x24,0x42,0x30,0x6C,0x1B,0x28,0x42,0x42],
             [0x1B,0x24,0x42,0x30,0x6C,0x30,0x6D], [0x1B,0x24,0x42,0x30,0x6C,0x1B,0x28,0x42]].map do |bytes|
              [bytes.map { |b| "%02X" % b }.join,
               (1..4).map do |cap|
                 ec = Encoding::Converter.new(e, s)
                 src = bytes.pack("C*").force_encoding(e); out = +""; n = 0
                 loop do
                   d = +""
                   r = ec.primitive_convert(src, d, nil, cap)
                   out << d; n += 1
                   break if r == :finished || n > 50
                   break unless r == :destination_buffer_full
                 end
                 [cap, out.bytes]
               end]
            end
            "##,
    );
}

#[test]
fn iso_2022_jp_names_the_hop_that_read_the_source() {
    // The escape sequences come off first, so a malformed run is
    // reported against `ISO-2022-JP → stateless-ISO-2022-JP` —
    // never against the conversion's real destination (#1609).
    crate::tests::run_test_once(
        r##"
            e = "ISO-2022-JP"
            ["UTF-8", "EUC-JP", "Shift_JIS", "stateless-ISO-2022-JP", "UTF-16BE",
             "ISO-8859-1", "CP949"].map do |d|
              [[0x41,0x80,0x42], [0x1B,0x24,0x49,0x21,0x21]].map do |bytes|
                ec = Encoding::Converter.new(e, d)
                s = bytes.pack("C*").force_encoding(e); dst = +""
                [d, ec.primitive_convert(s, dst), dst.bytes, s.bytes,
                 ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }]
              end
            end
            "##,
    );
    // The same rule read from the other end: the hop that reads a
    // source *bound* for the family is its own first hop, which is
    // EUC-JP for everything that reaches ISO-2022-JP through it.
    // What was converted before the malformed run is written, not
    // thrown away with it.
    crate::tests::run_test_once(
        r##"
            [["UTF-8", [0x41,0x80,0x42]], ["Shift_JIS", [0x41,0x80,0x42]],
             ["stateless-ISO-2022-JP", [0x41,0x80,0x42]],
             ["stateless-ISO-2022-JP", [0x41,0x91,0xA4,0xA2,0x42]],
             ["CP949", [0x41,0x80,0x42]]].map do |src, bytes|
              (["ISO-2022-JP", "stateless-ISO-2022-JP"] - [src]).map do |d|
                ec = Encoding::Converter.new(src, d)
                s = bytes.pack("C*").force_encoding(src); dst = +""
                [src, d, ec.primitive_convert(s, dst), dst.bytes, s.bytes,
                 ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }]
              end
            end
            "##,
    );
}

#[test]
fn a_newline_decorator_runs_before_an_ascii_incompatible_encoder() {
    // The decorator rewrites LF, so CRuby puts it before the hop
    // that writes ISO-2022-JP's escape sequences or UTF-16's code
    // units, and after everything otherwise (#1609).
    crate::tests::run_test_once(
        r##"
            ["ISO-2022-JP", "UTF-16BE", "UTF-16LE", "UTF-32BE", "UTF-32LE", "EUC-JP",
             "Shift_JIS", "Windows-31J", "stateless-ISO-2022-JP"].map do |d|
              [d, Encoding::Converter.new("UTF-8", d, crlf_newline: true).convpath
                    .map { |x| x.is_a?(Array) ? x.map(&:to_s) : x.to_s },
                  Encoding::Converter.search_convpath("ISO-2022-JP", "EUC-JP", crlf_newline: true)
                    .map { |x| x.is_a?(Array) ? x.map(&:to_s) : x.to_s }]
            end
            "##,
    );
}

#[test]
fn iso_2022_jp_substitutes_a_malformed_run_in_the_set_it_was_in() {
    // `invalid: :replace` on a stateful source has to resume in
    // the designation that was in effect: the byte after a
    // substituted one is still that character set's, not ASCII
    // (#1609).
    crate::tests::run_test_once(
        r##"
            e = "ISO-2022-JP"
            [[0x41,0x80,0x42], [0x1B,0x24,0x42,0x30,0x6C,0x80,0x1B,0x28,0x42],
             [0x1B,0x24,0x49,0x21,0x1B,0x28,0x42], [0x1B,0x24,0x42,0x20,0x21,0x1B,0x28,0x42],
             [0x1B,0x24,0x42,0x21,0x7F,0x1B,0x28,0x42], [0x41,0x1B,0x24,0x42,0x30,0x6C]].map do |bytes|
              s = bytes.pack("C*").force_encoding(e)
              [bytes.map { |b| "%02X" % b }.join,
               ["UTF-8", "EUC-JP", "stateless-ISO-2022-JP"].map do |d|
                 [begin; s.dup.encode(d, invalid: :replace).bytes; rescue; $!.class.to_s; end,
                  begin
                    Encoding::Converter.new(e, d, invalid: :replace).convert(s.dup).bytes
                  rescue
                    $!.class.to_s
                  end]
               end]
            end
            "##,
    );
    // An *incomplete* escape is only malformed once the input has
    // ended: `#convert` holds it and `#finish` substitutes it, so
    // the converter cannot take the single-shot shortcut that
    // sees one whole input.
    crate::tests::run_test_once(
        r##"
            e = "ISO-2022-JP"
            r = []
            [[0x1B], [0x1B, 0x24], [0x41, 0x1B, 0x24]].each do |bytes|
              s = bytes.pack("C*").force_encoding(e)
              ec = Encoding::Converter.new(e, "UTF-8", invalid: :replace)
              r << [bytes.map { |b| "%02X" % b }.join, ec.convert(s.dup).bytes, ec.finish.bytes]
              ec2 = Encoding::Converter.new(e, "UTF-8", invalid: :replace)
              d = +""
              r << [ec2.primitive_convert(s.dup, d), d.bytes]
            end
            r
            "##,
    );
    // A malformed run in a stateless source bound for ISO-2022-JP
    // is settled at that hop too.
    crate::tests::run_test_once(
        r##"
            [[0x41,0x81,0xA1,0x42], [0x41,0x8E,0xA1]].map do |bytes|
              s = bytes.pack("C*").force_encoding("stateless-ISO-2022-JP")
              [bytes.map { |b| "%02X" % b }.join,
               begin; s.dup.encode("ISO-2022-JP").bytes; rescue; [$!.class.to_s, $!.message]; end,
               begin; s.dup.encode("ISO-2022-JP", invalid: :replace).bytes; rescue; $!.class.to_s; end]
            end
            "##,
    );
}

#[test]
fn stateless_iso_2022_jp_converts_through_euc_jp() {
    // It is ISO-2022-JP with the character set named by a lead
    // byte instead of by an escape sequence still in effect, and
    // the cell after it written as EUC-JP writes it. `0x90` and
    // `0x92` are JIS X 0208, 1978 and 1983, mapping to the same
    // cells; encoding always writes `0x92` (#1600).
    crate::tests::run_test_once(
        r##"
            st = "stateless-ISO-2022-JP"
            ["\u{4E00}", "\u{3042}", "\u{FF21}", "\u{2015}", "?", "A"].map do |c|
              to = begin; c.encode(st).bytes; rescue; [$!.class.to_s, $!.message]; end
              # Both JIS X 0208 leads read back to the same character.
              read = [0x92, 0x90].map do |lead|
                begin
                  e = c.encode("EUC-JP")
                  bytes = e.bytesize == 1 ? e.b : ([lead].pack("C") + e).b
                  bytes.force_encoding(st).encode("UTF-8").codepoints
                rescue
                  $!.class.to_s
                end
              end
              [c.codepoints, to, read, read[0] == read[1]]
            end
            "##,
    );
    // Half-width katakana and JIS X 0212 reach EUC-JP and stop
    // there, so the error quotes the EUC-JP bytes and names that
    // hop; a character EUC-JP itself has no cell for stops one
    // hop earlier and is named by codepoint. Both spell the chain
    // unless the source was EUC-JP.
    crate::tests::run_test_once(
        r##"
            st = "stateless-ISO-2022-JP"
            [["UTF-8", "\u{00A5}"], ["UTF-8", "\u{FF71}"], ["UTF-8", "\u{02D8}"],
             ["UTF-8", "\u{1F600}"], ["Shift_JIS", "\u{FF71}"], ["EUC-JP", "\u{FF71}"],
             ["EUC-JP", "\u{02D8}"], ["Windows-31J", "\u{2460}"],
             ["UTF-16BE", "\u{00A5}"], ["ISO-8859-1", "\u{00A5}"]].map do |se, c|
              src = begin; c.encode(se); rescue; nil; end
              next [se, c.codepoints, "SRC-UNENCODABLE"] if src.nil?
              [se, c.codepoints,
               begin; src.encode(st).bytes; rescue; [$!.class.to_s, $!.message]; end,
               begin; src.dup.encode(st, undef: :replace).bytes; rescue; $!.class.to_s; end]
            end
            "##,
    );
    // The malformed run is the transcoder's, not the walk's:
    // `0x91` is a lead the walk accepts and the transcoder does
    // not, so it is one byte on its own, while `0x92` holds what
    // it has read and reads the disproving byte again.
    crate::tests::run_test_once(
        r##"
            st = "stateless-ISO-2022-JP"
            [[0xA4,0xA2],[0x91],[0x91,0xB0],[0x91,0xB0,0xEC],[0x92],[0x92,0xB0],
             [0x92,0x41],[0x92,0xB0,0x41],[0x92,0xA0,0xA1],[0x92,0xA1,0xA0],
             [0x80],[0x8E,0xA1],[0x81,0xA1],[0xFF],[0x99,0xB0,0xEC],
             [0x41,0xA4,0xA2,0x42]].map do |bytes|
              s = bytes.pack("C*").force_encoding(st)
              ec = Encoding::Converter.new(st, "UTF-8")
              d = +""
              res = ec.primitive_convert(s.dup, d)
              [bytes.map { |b| "%02X" % b }.join, res, d.bytes,
               ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x },
               begin; s.encode("UTF-8"); "ok"; rescue; [$!.class.to_s, $!.message]; end]
            end
            "##,
    );
    // EUC-JP is the one partner this *is* the conversion for —
    // the two hold the same cells, so one with no character
    // crosses like any other and no codec is asked.
    crate::tests::run_test_once(
        r##"
            st = "stateless-ISO-2022-JP"
            [[0xA2,0xAF],[0xB0,0xEC],[0xA1,0xBD],[0xFE,0xFE]].map do |l, t|
              s = [0x92, l, t].pack("C*").force_encoding(st)
              e = [l, t].pack("C*").force_encoding("EUC-JP")
              [("%02X%02X" % [l, t]),
               begin; s.dup.encode("EUC-JP").bytes; rescue; $!.class.to_s; end,
               begin; Encoding::Converter.new(st, "EUC-JP").convert(s.dup).bytes; rescue; $!.class.to_s; end,
               begin; e.dup.encode(st).bytes; rescue; $!.class.to_s; end,
               begin; Encoding::Converter.new("EUC-JP", st).convert(e.dup).bytes; rescue; $!.class.to_s; end]
            end
            "##,
    );
    // The converter *into* it, which the one-shot path does not
    // reach: a destination cap holds what will not fit and takes
    // exactly the source bytes that were read, and a cell with no
    // stateless home is an undefined conversion named against the
    // EUC-JP hop.
    crate::tests::run_test_once(
        r##"
            st = "stateless-ISO-2022-JP"
            r = []
            ["UTF-8", "EUC-JP", "Shift_JIS"].each do |src|
              s = "a\u{4E00}b\u{3042}".encode(src)
              ec = Encoding::Converter.new(src, st)
              r << [src, ec.convert(s.dup).bytes, ec.finish.bytes]
              (1..6).each do |cap|
                e2 = Encoding::Converter.new(src, st)
                d = +""
                t = s.dup
                r << [src, cap, e2.primitive_convert(t, d, nil, cap), d.bytes, t.bytes]
              end
            end
            [[0x8E, 0xB1], [0x8F, 0xA2, 0xAF]].each do |bytes|
              s = bytes.pack("C*").force_encoding("EUC-JP")
              ec = Encoding::Converter.new("EUC-JP", st)
              d = +""
              r << [bytes.map { |x| "%02X" % x }.join, ec.primitive_convert(s.dup, d), d.bytes,
                    ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }]
              r << begin
                Encoding::Converter.new("EUC-JP", st, undef: :replace).convert(s.dup).bytes
              rescue
                $!.class.to_s
              end
            end
            r
            "##,
    );
    // The converter *from* it: a destination cap fills to the byte
    // and holds the rest of that character, taking the whole of it
    // out of `src`, and a malformed run still stops the stream
    // where the transcoder says.
    crate::tests::run_test_once(
        r##"
            st = "stateless-ISO-2022-JP"
            good = [0x41, 0x92, 0xB0, 0xEC, 0x42].pack("C*").force_encoding(st)
            r = []
            (0..6).each do |cap|
              ec = Encoding::Converter.new(st, "EUC-JP")
              d = +""
              t = good.dup
              r << [cap, ec.primitive_convert(t, d, nil, cap), d.bytes, t.bytes]
            end
            [[0x41, 0x80], [0x41, 0x92], [0x41, 0x92, 0xB0], [0x92, 0xA0, 0xA1]].each do |bytes|
              s = bytes.pack("C*").force_encoding(st)
              ec = Encoding::Converter.new(st, "EUC-JP")
              d = +""
              r << [bytes.map { |b| "%02X" % b }.join, ec.primitive_convert(s.dup, d), d.bytes,
                    ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }]
            end
            ["UTF-8", "EUC-JP", "Shift_JIS"].each do |d|
              bad = [0x41, 0x92, 0xB0, 0xEC, 0x80, 0x42].pack("C*").force_encoding(st)
              r << [d, begin
                Encoding::Converter.new(st, d, invalid: :replace).convert(bad.dup).bytes
              rescue
                $!.class.to_s
              end]
            end
            r
            "##,
    );
    // A malformed run in a stateless source is settled at that
    // hop, so `invalid: :replace` puts the *destination's*
    // replacement between the runs either side — it never has to
    // be spellable in EUC-JP, which routing it through the pivot
    // would have required.
    crate::tests::run_test_once(
        r##"
            st = "stateless-ISO-2022-JP"
            s = [0x41, 0x92, 0xB0, 0xEC, 0x80, 0x42].pack("C*").force_encoding(st)
            [begin; s.dup.encode("UTF-8", invalid: :replace).codepoints; rescue; $!.class.to_s; end,
             begin
               Encoding::Converter.new(st, "UTF-8", invalid: :replace).convert(s.dup).codepoints
             rescue
               $!.class.to_s
             end,
             begin; s.dup.encode("EUC-JP", invalid: :replace).bytes; rescue; $!.class.to_s; end,
             begin; s.dup.encode("UTF-8"); "ok"; rescue; [$!.class.to_s, $!.message]; end]
            "##,
    );
    // With a converter to it, ISO-2022-JP's replacement lands
    // where CRuby puts it: the input of the conversion's last
    // step, which for that destination is stateless-ISO-2022-JP
    // rather than ISO-2022-JP itself (#1583 left it with the
    // destination because there was nowhere else to put it).
    crate::tests::run_test_once(
        r##"
            c = Encoding::Converter.new("UTF-8", "ISO-2022-JP")
            r = [[c.replacement.bytes, c.replacement.encoding.name]]
            c.replacement = "\u{4E00}"
            r << [c.replacement.bytes, c.replacement.encoding.name]
            c.replacement = "?"
            r << [c.replacement.bytes, c.replacement.encoding.name]
            r << Encoding::Converter.asciicompat_encoding("ISO-2022-JP").name
            r
            "##,
    );
}

#[test]
fn the_euc_jp_family_converts_under_its_own_name() {
    // The characters all four spell alike. (When this was written the
    // variants converted through EUC-JP's table and raised for the
    // characters their own tables place elsewhere; they carry those
    // tables now, #2668 — `tests/encode_ibm_euc_tables.rs`.)
    crate::tests::run_test_once(
        r##"
            ["A", "\uFFE5", "\u3042", "\u4E2D"].map { |ch|
              [ch] + %w[EUC-JP eucJP-ms CP51932 EUC-JIS-2004].map { |n|
                t = ch.encode(n)
                [t.encoding.name, t.bytes.map { |b| "%02X" % b }.join]
              }
            }
            "##,
    );
}

#[test]
fn iso_2022_jp_is_a_dummy_encoding() {
    // Stateful, so Ruby gives it no character decoder: every byte
    // string labelled with it is valid, and `length` counts bytes.
    // monoruby used to decode it through `encoding_rs`, which made
    // the same bytes Broken here and Valid as CP50220 — its own
    // variant — and `length` 2 where `chars.size` was 10 (#1554).
    crate::tests::run_test_once(
        r##"
            s = "\xE6\x9D\x94".b
            j = "\e$B4A;z\e(B".b
            %w[ISO-2022-JP CP50220 CP50221 UTF-7].map { |e|
              t = s.dup.force_encoding(e)
              [e, t.valid_encoding?, t.length, t.chars.size]
            } + %w[ISO-2022-JP CP50220].map { |e|
              t = j.dup.force_encoding(e)
              [e, t.valid_encoding?, t.length, t.chars.size]
            }
            "##,
    );
}

#[test]
fn force_encoding_never_answers_a_name_with_another_encoding() {
    // The two resolvers have to agree: `Encoding.find` reads the
    // registry, `force_encoding` the enum's own alias table, and
    // the table used to map `ISO-2022-JP-2` / `-KDDI` / `-2004`
    // onto plain ISO-2022-JP. So a name `Encoding.find` rejected
    // silently relabelled the string as an encoding the caller
    // never asked for (#1554). Asserting they agree rather than
    // what they answer keeps this about that bug — which names
    // are *registered* is #1555.
    crate::tests::run_test_once(
        r##"
            # The carrier-emoji encodings are the ones left out: their
            # conversion is a vendor table monoruby does not carry, so
            # naming them would silently hand back plain UTF-8 or
            # Shift_JIS (#1562).
            names = %w[ISO-2022-JP ISO2022-JP ISO-2022-JP-2 ISO-2022-JP-KDDI
                       ISO-2022-JP-2004 CP50220 CP50221 UTF-7
                       UTF-8 Big5-HKSCS Shift_JIS Windows-31J MacJapanese
                       EUC-JP eucJP eucJP-ms euc-jp-ms CP51932
                       stateless-ISO-2022-JP stateless-ISO-2022-JP-KDDI
                       EUC-JIS-2004 EUC-JISX0213
                       UTF8-MAC UTF8_MAC UTF-8-MAC UTF-8-HFS
                       CESU-8 CESU8 NOPE]
            names.map { |n|
              found = (begin; Encoding.find(n).name; rescue ArgumentError; nil; end)
              forced = (begin; "abc".b.force_encoding(n).encoding.name; rescue ArgumentError; nil; end)
              [n, found == forced]
            }
            "##,
    );
}

#[test]
fn encode_fallback_option() {
    // fallback: consulted per undefined character — Hash (with
    // default / default_proc), proc, #[] object; #to_str on the
    // result; nil / missing key re-raises; unencodable replacement
    // is "too big fallback string".
    crate::tests::run_test_once(
        r##"(r=[]; r << "B�".encode(Encoding::US_ASCII, fallback: { "�" => "bar" }); r << "B�".encode(Encoding::US_ASCII, fallback: proc { |c| c.bytes.inspect }); h={}; h.default="dbar"; r << "B�".encode(Encoding::US_ASCII, fallback: h); o=Object.new; def o.to_str; "tbar"; end; r << "B�".encode(Encoding::US_ASCII, fallback: { "�" => o }); r << (begin; "B�".encode(Encoding::US_ASCII, fallback: { "x" => "y" }); rescue => e; e.class; end); r << (begin; "B�".encode(Encoding::US_ASCII, fallback: { "�" => "￮" }); rescue => e; [e.class, e.message]; end); r << (begin; "B�".encode(Encoding::US_ASCII, fallback: { "�" => Object.new }); rescue => e; e.class; end); r << (begin; "B�".encode(Encoding::US_ASCII, fallback: Object.new); rescue => e; e.class; end); r)"##,
    );
}

#[test]
fn encode_binary_source_undefined_conversion() {
    // BINARY with an 8-bit byte -> real codec: CRuby's
    // UndefinedConversionError, direct and pivot message forms.
    run_test_once(
        r#"(a = (begin; "\xC3\xA9".b.encode("UTF-8"); rescue => e; [e.class.to_s, e.message]; end); b = (begin; "\xC3\xA9".b.encode("UTF-16BE"); rescue => e; [e.class.to_s, e.message]; end); [a, b])"#,
    );
}

#[test]
fn converter_streaming_state() {
    // primitive_convert error reporting: errinfo tuples, read-again
    // buffering (putback), last_error objects with byte attributes.
    crate::tests::run_test_once(
        r##"(r=[]; ec=Encoding::Converter.new("utf-8","iso-8859-1"); r << ec.primitive_errinfo << ec.last_error; r << ec.primitive_convert(+"\xf1abcd", +""); r << ec.primitive_errinfo; e=ec.last_error; r << e.class << [e.error_bytes, e.readagain_bytes, e.incomplete_input?]; r << ec.primitive_convert("ok".dup.force_encoding("utf-8"), +"") << ec.primitive_errinfo << ec.last_error; ec2=Encoding::Converter.new("EUC-JP","ISO-8859-1"); s=+"abc\xa1def"; d=+""; r << ec2.primitive_convert(s,d,nil,10) << [s,d] << ec2.putback << ec2.putback; s=ec2.putback+s; r << ec2.primitive_convert(s,d,nil,10) << [s,d]; ec3=Encoding::Converter.new("utf-16le","iso-8859-1"); s3=+"\x00\xd8\x61\x00"; r << ec3.primitive_convert(s3,+"") << ec3.primitive_errinfo.map{|x| x.is_a?(String) ? x.bytes : x} << ec3.putback(2).bytes; ec4=Encoding::Converter.new("EUC-JP","ISO-8859-1"); r << ec4.primitive_convert(+"\xa4",+"",nil,10) << ec4.primitive_errinfo << ec4.last_error.class << ec4.last_error.incomplete_input?; r)"##,
    );
}

#[test]
fn encode_to_binary_undefined_conversion() {
    // ASCII-8BIT is a byte bucket, not a character encoding: CRuby
    // has no conversion to it from any character above U+007F, so
    // every source encoding raises UndefinedConversionError — in the
    // direct form from UTF-8 and through the spelled-out UTF-8 pivot
    // from anything else. ASCII-only content still converts, a
    // BINARY receiver is the identity, and `undef: :replace`
    // substitutes.
    run_test_once(
        r#"(f=->(&b){ begin; v=b.call; [v.bytes, v.encoding.name]; rescue => e; [e.class.to_s, e.message]; end }; [
              f.call { "\u3042".encode("ASCII-8BIT") },
              f.call { "caf\u00e9".encode("BINARY") },
              f.call { "\u3042".encode("EUC-JP").encode("ASCII-8BIT") },
              f.call { "\u3042".encode("Shift_JIS").encode("ASCII-8BIT") },
              f.call { "\u00e9".encode("ISO-8859-1").encode("ASCII-8BIT") },
              f.call { "\u3042".encode("UTF-16LE").encode("ASCII-8BIT") },
              f.call { "\u3042".encode("UTF-32BE").encode("ASCII-8BIT") },
              f.call { "abc".encode("ASCII-8BIT") },
              f.call { "abc".encode("US-ASCII").encode("ASCII-8BIT") },
              f.call { "ab".encode("UTF-16LE").encode("ASCII-8BIT") },
              f.call { "\xff\xfe".b.encode("ASCII-8BIT") },
              f.call { "\u3042".encode("ASCII-8BIT", undef: :replace) },
              f.call { "caf\u00e9\u3042".encode("BINARY", undef: :replace) },
              f.call { "\u3042".encode("EUC-JP").encode("ASCII-8BIT", undef: :replace) },
              f.call { "\u3042".encode("ASCII-8BIT", undef: :replace, replace: "!") },
              f.call { "\u3042".encode("ASCII-8BIT", undef: :replace, xml: :text) },
              f.call { "\xff".dup.force_encoding("UTF-8").encode("ASCII-8BIT", invalid: :replace) },
            ])"#,
    );
}

#[test]
fn encode_undefined_conversion_pivot_message() {
    // The `U+XXXX from <src> to <dst>` form is CRuby's only for a
    // UTF-8(-compatible) source; every other source converts through
    // the UTF-8 pivot and the message names the whole chain — with
    // ISO-2022-JP taking the long way round through EUC-JP.
    run_test_once(
        r#"(f=->(&b){ begin; b.call; rescue => e; e.message; end }; [
              f.call { "\u3042".encode("EUC-JP").encode("US-ASCII") },
              f.call { "\u00e9".encode("ISO-8859-1").encode("US-ASCII") },
              f.call { "\u3042".encode("UTF-16LE").encode("US-ASCII") },
              f.call { "\u3042".encode("EUC-JP").encode("IBM437") },
              f.call { "\u3042".encode("ISO-2022-JP").encode("IBM437") },
              f.call { "\u3042".encode("ISO-2022-JP").encode("US-ASCII") },
              f.call { "\u20ac".encode("UTF-8").encode("EUC-JP") },
              f.call { "\u20ac".encode("UTF-16LE").encode("EUC-JP") },
            ])"#,
    );
}

#[test]
fn invalid_byte_sequence_error_names_the_bytes() {
    // CRuby's `InvalidByteSequenceError` names the offending
    // sequence and the encoding it was read as, never the
    // destination — the bytes were already ill-formed as *source*.
    // Three shapes: a plain run, a valid prefix broken by the next
    // byte (which is re-read), and a valid prefix the input ran out
    // on (`incomplete_input?`).
    run_test_once(
        r#"(f=->(&b){ begin; b.call; rescue Encoding::InvalidByteSequenceError => e;
                 [e.message, e.error_bytes, e.readagain_bytes, e.incomplete_input?,
                  e.source_encoding_name, e.destination_encoding_name,
                  e.source_encoding&.name, e.destination_encoding&.name]; end }
               g=->(s, enc){ s.dup.force_encoding(enc) }; [
              f.call { g.call("\xff", "UTF-8").encode("EUC-JP") },
              f.call { g.call("\xff", "UTF-8").encode("US-ASCII") },
              f.call { g.call("\xff", "UTF-8").encode("ASCII-8BIT") },
              f.call { g.call("\x82", "EUC-JP").encode("UTF-8") },
              f.call { g.call("\xff", "US-ASCII").encode("UTF-8") },
              f.call { g.call("abc\xff", "UTF-8").encode("EUC-JP") },
              f.call { g.call("\xc0\x80", "UTF-8").encode("EUC-JP") },
              f.call { g.call("\xf5\x80\x80\x80", "UTF-8").encode("EUC-JP") },
            ])"#,
    );
}

#[test]
fn invalid_byte_sequence_prefix_and_readagain() {
    // The prefix/read-again split, and the incomplete cases: a
    // truncated multibyte character at the end of the input, and
    // the same character broken by a byte that cannot continue it.
    run_test_once(
        r#"(f=->(&b){ begin; b.call; rescue Encoding::InvalidByteSequenceError => e;
                 [e.message, e.error_bytes, e.readagain_bytes, e.incomplete_input?]; end }
               g=->(s, enc){ s.dup.force_encoding(enc) }; [
              f.call { g.call("abc\xc2", "UTF-8").encode("EUC-JP") },
              f.call { g.call("\xe3\x81", "UTF-8").encode("Shift_JIS") },
              f.call { g.call("\xf0\x90", "UTF-8").encode("EUC-JP") },
              f.call { g.call("\xed\xa0\x80", "UTF-8").encode("EUC-JP") },
              f.call { g.call("\xe3\x81\x20", "UTF-8").encode("EUC-JP") },
              f.call { g.call("\xf0\x90\x80\x20", "UTF-8").encode("EUC-JP") },
              f.call { g.call("\x81", "Shift_JIS").encode("UTF-8") },
              f.call { g.call("\x81\x20", "Shift_JIS").encode("UTF-8") },
              f.call { g.call("\x81\x40\x81", "Shift_JIS").encode("UTF-8") },
              f.call { g.call("\xa1", "EUC-JP").encode("Shift_JIS") },
              f.call { g.call("\xa1\x20", "EUC-JP").encode("UTF-8") },
              f.call { g.call("\x8f\xa1", "EUC-JP").encode("UTF-8") },
              f.call { g.call("\x8f\xa1\x20", "EUC-JP").encode("UTF-8") },
              f.call { g.call("\x8f\x20", "EUC-JP").encode("UTF-8") },
            ])"#,
    );
}

#[test]
fn invalid_byte_sequence_utf16_and_utf32() {
    // UTF-16 and UTF-32 are walked here rather than by
    // `encoding_rs`, and their truncated-group rules are their own:
    // a big-endian low surrogate can never be completed, and a
    // short UTF-32 group is incomplete only while some completion
    // would still be a scalar (`"\x00\x10"` yes, `"\x00\x11"` no).
    run_test_once(
        r#"(f=->(&b){ begin; b.call; rescue Encoding::InvalidByteSequenceError => e;
                 [e.message, e.error_bytes, e.readagain_bytes, e.incomplete_input?]; end }
               g=->(s, enc){ s.dup.force_encoding(enc) }; [
              f.call { g.call("\x00\x41\x00", "UTF-16BE").encode("UTF-8") },
              f.call { g.call("\xd8\x00", "UTF-16BE").encode("UTF-8") },
              f.call { g.call("\xdc\x00", "UTF-16BE").encode("UTF-8") },
              f.call { g.call("\xd8\x00\x00\x41", "UTF-16BE").encode("UTF-8") },
              f.call { g.call("\xd8\x00\x41", "UTF-16BE").encode("UTF-8") },
              f.call { g.call("\xdc", "UTF-16BE").encode("UTF-8") },
              f.call { g.call("\xd8", "UTF-16BE").encode("UTF-8") },
              f.call { g.call("\x41\x00\x00", "UTF-16LE").encode("UTF-8") },
              f.call { g.call("\x00\x00\x00", "UTF-32BE").encode("UTF-8") },
              f.call { g.call("\x00\x11", "UTF-32BE").encode("UTF-8") },
              f.call { g.call("\x00\x10", "UTF-32BE").encode("UTF-8") },
              f.call { g.call("\x00\x00\xd8", "UTF-32BE").encode("UTF-8") },
              f.call { g.call("\xff", "UTF-32BE").encode("UTF-8") },
              f.call { g.call("\x00\x11\x00\x00", "UTF-32BE").encode("UTF-8") },
              f.call { g.call("\x00\x00\xd8\x00", "UTF-32BE").encode("UTF-8") },
              f.call { g.call("\x00\x00\x11", "UTF-32LE").encode("UTF-8") },
              f.call { g.call("\x00\x00\x10", "UTF-32LE").encode("UTF-8") },
              f.call { g.call("\x00\xd8\x00", "UTF-32LE").encode("UTF-8") },
              f.call { g.call("\xff\xff", "UTF-32LE").encode("UTF-8") },
            ])"#,
    );
}

#[test]
fn converter_reads_no_bom() {
    // `Encoding::Converter` built its decoder with `encoding_rs`'s
    // BOM-sniffing constructor where `String#encode` did not, so it
    // swallowed a leading BOM and held a leading `\xFF` back as half
    // of a UTF-16LE one (#1499). CRuby's converter strips nothing.
    run_test_once(
        r#"(t=->(&b){ begin; b.call; rescue => e; [e.class.to_s, e.message]; end }
               g=->(s, enc){ s.dup.force_encoding(enc) }; [
              t.call { Encoding::Converter.new("UTF-8", "EUC-JP").convert(g.call("\xEF\xBB\xBFa", "UTF-8")) },
              t.call { Encoding::Converter.new("UTF-16LE", "UTF-8").convert(g.call("\xFF\xFEa\x00", "UTF-16LE")).bytes },
              t.call { Encoding::Converter.new("UTF-8", "EUC-JP").convert(g.call("\xff", "UTF-8")) },
              t.call { Encoding::Converter.new("UTF-8", "EUC-JP").convert(g.call("a\xffb", "UTF-8")) },
              t.call { c = Encoding::Converter.new("UTF-8", "EUC-JP")
                       c.convert(g.call("\xff", "UTF-8")) rescue nil
                       c.finish },
            ])"#,
    );
}

#[test]
fn converter_error_detail_matches_the_one_shot_path() {
    // The converter's `primitive_errinfo` now says what
    // `String#encode`'s error says: the same bytes, the same
    // incomplete-vs-invalid split, and no `invalid byte sequence`
    // preamble on the message (#1499). A destination `encoding_rs`
    // has no encoder for (`US-ASCII`, BINARY) walks characters, so
    // it has to find the failing bytes again — it reported none.
    run_test_once(
        r#"(p=->(src, dst, s){ c = Encoding::Converter.new(src, dst); d = "".dup
                 r = c.primitive_convert(s.dup.force_encoding(src), d)
                 [r, d.bytes, c.primitive_errinfo] }; [
              p.call("UTF-8", "EUC-JP", "\xff"),
              p.call("UTF-8", "EUC-JP", "a\xffb"),
              p.call("UTF-8", "EUC-JP", "\xff\xfe"),
              p.call("UTF-8", "EUC-JP", "\xc2"),
              p.call("UTF-8", "EUC-JP", "\xe3\x81"),
              p.call("UTF-8", "US-ASCII", "\xff"),
              p.call("UTF-8", "US-ASCII", "a\xffb"),
              p.call("UTF-8", "US-ASCII", "\xc2"),
              p.call("UTF-8", "US-ASCII", "\xe3\x81"),
              p.call("UTF-8", "US-ASCII", "\xa1\xa1"),
              p.call("UTF-8", "ASCII-8BIT", "\xff"),
              p.call("Shift_JIS", "UTF-8", "\x81"),
              p.call("EUC-JP", "UTF-8", "\x82"),
            ])"#,
    );
}

#[test]
fn converter_still_converts() {
    // The decoder swap is an error-path and BOM change only.
    run_test_once(
        r#"(p=->(src, dst, s){ Encoding::Converter.new(src, dst)
                 .convert(s.dup.force_encoding(src)).bytes }; [
              p.call("UTF-8", "EUC-JP", "a\xe3\x81\x82b"),
              p.call("EUC-JP", "UTF-8", "a\xa4\xa2b"),
              p.call("Shift_JIS", "UTF-8", "a\x82\xa0b"),
              p.call("UTF-8", "Shift_JIS", "a\xe3\x81\x82b"),
              p.call("UTF-8", "US-ASCII", "abc"),
              "a\xffb".dup.force_encoding("UTF-8").encode("EUC-JP", invalid: :replace).bytes,
              "a\xffb".dup.force_encoding("UTF-8").encode("US-ASCII", invalid: :replace, undef: :replace).bytes,
            ])"#,
    );
}

#[test]
fn invalid_byte_sequence_past_the_first_block() {
    // The walk streams: an input whose decoded prefix overruns the
    // sink several times still names the sequence that follows it,
    // and so does a destination of BINARY, which decodes through the
    // UTF-8 pivot on its own path.
    run_test_once(
        r#"(f=->(&b){ begin; b.call; rescue Encoding::InvalidByteSequenceError => e;
                 [e.message, e.error_bytes, e.readagain_bytes, e.incomplete_input?]; end }
               g=->(s, enc){ s.dup.force_encoding(enc) }; [
              f.call { g.call("a" * 3000 + "\xff", "UTF-8").encode("EUC-JP") },
              f.call { g.call("\xe3\x81\x82" * 1000 + "\xff", "UTF-8").encode("EUC-JP") },
              f.call { g.call("\xd8\x00", "UTF-16BE").encode("ASCII-8BIT") },
              f.call { g.call("\xdc\x00", "UTF-16BE").encode("ASCII-8BIT") },
              f.call { g.call("\x00\x11\x00\x00", "UTF-32BE").encode("ASCII-8BIT") },
              f.call { g.call("\x81", "Shift_JIS").encode("ASCII-8BIT") },
            ])"#,
    );
}

#[test]
fn invalid_byte_sequence_after_a_well_formed_run() {
    // The walk has to get *past* what decodes before it reaches what
    // does not — a surrogate pair in UTF-16, a whole group in
    // UTF-32 — rather than stopping at the first wide character.
    run_test_once(
        r#"(f=->(&b){ begin; b.call; rescue Encoding::InvalidByteSequenceError => e;
                 [e.message, e.error_bytes, e.readagain_bytes, e.incomplete_input?]; end }
               g=->(s, enc){ s.dup.force_encoding(enc) }; [
              f.call { g.call("\xd8\x00\xdc\x00\xdc\x00", "UTF-16BE").encode("UTF-8") },
              f.call { g.call("\xd8\x00\xdc\x00\x41", "UTF-16BE").encode("UTF-8") },
              f.call { g.call("\x00\x00\x11\x00", "UTF-32LE").encode("UTF-8") },
              f.call { g.call("A\x00\x00\x00\x00\x00\x11\x00", "UTF-32LE").encode("UTF-8") },
              f.call { g.call("\x00\x00\x00A\x00\x11\x00\x00", "UTF-32BE").encode("UTF-8") },
              f.call { g.call("\x41", "UTF-32LE").encode("UTF-8") },
            ])"#,
    );
}

#[test]
fn invalid_byte_sequence_replace_still_replaces() {
    // Naming the bytes is an error-path change only: `invalid:
    // :replace` still substitutes rather than raising, and the
    // converter's own messages are untouched.
    run_test_once(
        r#"(g=->(s, enc){ s.dup.force_encoding(enc) }; [
              g.call("a\xffb", "UTF-8").encode("EUC-JP", invalid: :replace).bytes,
              g.call("a\xffb", "UTF-8").encode("UTF-8", invalid: :replace, replace: "?"),
              g.call("\x82", "EUC-JP").encode("UTF-8", invalid: :replace, replace: "!"),
              g.call("\xe3\x81", "UTF-8").encode("UTF-8", invalid: :replace, replace: "?"),
              g.call("\x81", "Shift_JIS").encode("UTF-8", invalid: :replace, replace: "?"),
              g.call("a\xffb", "UTF-8").scrub("*"),
              g.call("\xd8\x00", "UTF-16BE").encode("UTF-8", invalid: :replace, replace: "?"),
            ])"#,
    );
}

#[test]
fn encode_newline_decorators() {
    crate::tests::run_test_once(
        r##"(a="a\nb\nc".encode("UTF-8", crlf_newline: true); b="a\nb".encode("UTF-8", cr_newline: true); c="a\r\nb\rc\n".encode("UTF-8", universal_newline: true); d="a\nb".encode(Encoding::US_ASCII, crlf_newline: true); e2="a\nb".encode("UTF-16LE", crlf_newline: true).bytes; [a,b,c,d,e2])"##,
    );
}

#[test]
fn encode_seven_bit_and_dummy_wide() {
    // 7-bit content converts into codec-less encodings; 8-bit
    // raises ConverterNotFoundError; the dummy UTF-16 target gets a
    // BOM + big-endian body and #lines does not split it; dummy
    // UTF-7 #lines raises.
    crate::tests::run_test_once(
        r##"(a="\x79".dup.force_encoding(Encoding::BINARY).encode(Encoding::Emacs_Mule); b=(begin; [0x80].pack("C").force_encoding(Encoding::BINARY).encode(Encoding::Emacs_Mule); rescue => e; e.class; end); c=(begin; Encoding::Converter.new(Encoding::Emacs_Mule, Encoding::BINARY); rescue => e; e.class; end); s="a\nb".encode(Encoding::UTF_16); d=s.bytes; e2=s.encoding.name; f=s.lines.map(&:bytes); g="\x00\n\n\x00".dup.force_encoding(Encoding::UTF_16); h=(g.lines == [g]); i=(begin; "a\nb".dup.force_encoding(Encoding::UTF_7).lines; rescue => e; e.class; end); [a,b,c,d,e2,f,h,i])"##,
    );
}

#[test]
fn converter_convert_finish_and_convpath() {
    // #convert buffers partial input and raises with observable
    // state; #finish flags buffered incompletes; convpath /
    // search_convpath report the UTF-8 pivot and decorators.
    crate::tests::run_test_once(
        r##"(t=lambda{|&b| begin; b.call; rescue Exception => e; [e.class, e.message]; end}; r=[]; ec=Encoding::Converter.new("utf-8","iso-8859-1"); r << t.call{ec.convert("\xf1abcd")} << ec.primitive_errinfo << ec.last_error.class; ec2=Encoding::Converter.new("iso-8859-1","Big5"); r << t.call{ec2.convert("\xE9")}[0] << ec2.last_error.message.include?("from ISO-8859-1 to UTF-8 to Big5"); ec3=Encoding::Converter.new("EUC-JP","ISO-8859-1"); r << ec3.convert("\xa4") << t.call{ec3.finish} << ec3.primitive_errinfo; r << Encoding::Converter.new("ASCII","UTF-8").convpath.map{|p| p.map(&:name)} << Encoding::Converter.new("ascii","Big5").convpath.map{|p| p.map(&:name)}; r << Encoding::Converter.new("iso-8859-1","EUC-JP",crlf_newline: true).convpath.last; r << Encoding::Converter.search_convpath("ISO-8859-1","EUC-JP",crlf_newline: true).last; r << Encoding::InvalidByteSequenceError.new.incomplete_input?; r)"##,
    );
}

#[test]
fn iso8859_tables_are_the_iso_ones() {
    // `encoding_rs` resolves `iso-8859-1` / `-9` / `-11` the WHATWG
    // way, onto windows-1252 / -1254 / -874. CRuby uses the real
    // ISO tables, so all three needed one of their own (#1508).
    run_test_once(
        r#"(f=->(enc){ (0x80..0xff).map { |b|
                 s = [b].pack("C*").dup.force_encoding(enc)
                 begin; s.encode("UTF-8").ord; rescue => e; e.class.to_s; end } }; [
              f.call("ISO-8859-1"), f.call("ISO-8859-9"), f.call("ISO-8859-11"),
            ])"#,
    );
}

#[test]
fn iso8859_round_trips_and_refuses_what_it_has_no_cell_for() {
    // The encode direction reads the same tables backwards, and
    // ISO-8859-11's eight unassigned cells are an *undefined
    // conversion* — the byte is a character of the source that
    // Unicode has nowhere to put — not an invalid byte.
    run_test_once(
        r#"(t=->(&b){ begin; b.call; rescue => e; [e.class.to_s, e.message]; end }
               g=->(s, enc){ s.dup.force_encoding(enc) }; [
              t.call { g.call("\xDB", "ISO-8859-11").encode("UTF-8") },
              t.call { g.call("\xDB", "ISO-8859-11").encode("EUC-JP") },
              t.call { g.call("a\xDBb", "ISO-8859-11").encode("UTF-8", undef: :replace).bytes },
              t.call { g.call("a\xDBb", "ISO-8859-11").encode("UTF-8", undef: :replace, replace: "?") },
              t.call { g.call("\xDB", "ISO-8859-11").valid_encoding? },
              t.call { "\u{11E}".encode("ISO-8859-9").bytes },
              t.call { "\u{E01}".encode("ISO-8859-11").bytes },
              t.call { "\u{FF}".encode("ISO-8859-1").bytes },
              t.call { "\u{201A}".encode("ISO-8859-1") },
              t.call { "\u{100}".encode("ISO-8859-1") },
              t.call { (0x80..0xff).map { |b|
                         s = [b].pack("C*").dup.force_encoding("ISO-8859-1")
                         s.encode("UTF-8").encode("ISO-8859-1").bytes[0] } },
            ])"#,
    );
}

#[test]
fn iso8859_converter_matches_the_one_shot_path() {
    // `Encoding::Converter` went straight to `encoding_rs`, so it
    // kept the Windows readings after `String#encode` stopped using
    // them. It consults the same tables now, in both directions,
    // and still reports what it consumed the way CRuby does.
    run_test_once(
        r#"(t=->(&b){ begin; b.call; rescue => e; [e.class.to_s, e.message]; end }
               c=->(src, dst, s){ Encoding::Converter.new(src, dst)
                 .convert(s.dup.force_encoding(src)).bytes }; [
              t.call { c.call("ISO-8859-1", "UTF-8", "\x82\x80\xff") },
              t.call { c.call("ISO-8859-9", "UTF-8", "\xD0\xDD\xFE") },
              t.call { c.call("ISO-8859-11", "UTF-8", "\xA1\xFB") },
              t.call { c.call("UTF-8", "ISO-8859-1", "\u{FF}") },
              t.call { c.call("UTF-8", "ISO-8859-9", "\u{11E}") },
              t.call { c.call("ISO-8859-1", "ISO-8859-9", "\xD0") },
              # The bytes after an undefined character stay in `src`,
              # and what converted before it still reaches `dst`.
              t.call { ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
                       s = "\u{9878}abcd".dup; d = "".dup
                       [ec.primitive_convert(s, d), s, d, ec.primitive_errinfo] },
              # A source byte the encoding assigns nothing to: the
              # classification and what it consumes are CRuby's; the
              # message the converter builds for it is #1511.
              t.call { ec = Encoding::Converter.new("ISO-8859-11", "UTF-8")
                       s = "a\xDBb".dup.force_encoding("ISO-8859-11"); d = "".dup
                       [ec.primitive_convert(s, d), s.bytes, d.bytes] },
            ])"#,
    );
}

#[test]
fn encode_named_byte_encodings() {
    // String#encode routes the named byte encodings through the
    // transcoder: Windows-125x / KOI8-R / IBM866 via encoding_rs,
    // IBM437 via the in-tree table. Round-trips compare bytes.
    run_test_once(
        r##"(a="é".encode("Windows-1250").bytes; b="é".encode("Windows-1250").encoding.name; c="Ω≈±".encode("IBM437").bytes; d="Ω≈±".encode("IBM437").encode("UTF-8"); e2="Привет".encode("KOI8-R").bytes; f="Привет".encode("KOI8-R").encode("UTF-8"); g="Тест".encode("IBM866").bytes; h="абв".encode("Windows-1251").encode("UTF-8"); [a,b,c,d,e2,f,g,h])"##,
    );
    run_test_once(
        r##"(a=(begin; "→".encode("IBM437"); rescue Encoding::UndefinedConversionError => e; e.class; end); b="a→b".encode("IBM437", undef: :replace); [a, b.bytes])"##,
    );
}

#[test]
fn encode_named_byte_constants_and_converter() {
    // CP-numbered constants alias the canonical objects; the
    // Converter handles named byte encodings; ASCII-only content
    // passes through dummy encodings (Big5-UAO) unchanged.
    run_test_once(
        r##"(a=(Encoding::CP1251 == Encoding::Windows_1251); b=(Encoding::CP437 == Encoding::IBM437); c=Encoding::CP1250.name; ec=Encoding::Converter.new("UTF-8", "Windows-1251"); d=ec.convert("да").bytes; e2=ec.destination_encoding.name; f="abc".dup.force_encoding("Big5-UAO").encode("UTF-8"); [a,b,c,d,e2,f])"##,
    );
}
use crate::tests::*;

#[test]
fn encoding_object_round_trip_without_names() {
    // `force_encoding(Encoding::X)` reads the object's recorded
    // `Encoding` and `String#encoding` answers from a memo, so every
    // registered constant — including the shared-object aliases and
    // the name-only encodings — has to round-trip to the same
    // object CRuby returns, and the name path must be untouched.
    run_tests(&[
        r#"s = +"abc"; [Encoding::UTF_8, Encoding::ASCII_8BIT, Encoding::BINARY, Encoding::US_ASCII, Encoding::ASCII, Encoding::CP65001, Encoding::UTF_16LE, Encoding::UTF_16BE, Encoding::UTF_32LE, Encoding::Shift_JIS, Encoding::SHIFT_JIS, Encoding::Windows_31J, Encoding::EUC_JP, Encoding::ISO_8859_1, Encoding::ISO_8859_15, Encoding::Big5, Encoding::Windows_1252, Encoding::IBM437, Encoding::CP437, Encoding::UTF_7, Encoding::ISO_2022_JP].map { |e| s.force_encoding(e); [s.encoding.name, s.encoding.equal?(e)] }"#,
        r#"s = +"abc"; ["UTF-8", "ASCII-8BIT", "BINARY", "US-ASCII", "utf-8", "Shift_JIS", "Windows-31J", "Big5", "UTF-16LE"].map { |n| s.force_encoding(n); [s.encoding.name, s.encoding.equal?(Encoding.find(n))] }"#,
        r#"o = Object.new; def o.to_str; "US-ASCII"; end; s = +"abc"; s.force_encoding(o); [s.encoding.name, s.encoding.equal?(Encoding::US_ASCII)]"#,
        r#"a = "x".encoding; b = "y".encoding; c = "z".b.encoding; [a.equal?(b), a.equal?(Encoding::UTF_8), c.equal?(Encoding::BINARY), c.equal?(Encoding::ASCII_8BIT), "w".force_encoding("US-ASCII").encoding.equal?(Encoding::US_ASCII)]"#,
        r#"s = +"\xe3\x81\x82"; r = []; [Encoding::BINARY, Encoding::UTF_8, Encoding::Shift_JIS, Encoding::UTF_8].each { |e| s.force_encoding(e); r << [s.encoding.name, s.valid_encoding?, s.length] }; r"#,
        // `Integer#chr`'s mock-encoding override still takes
        // precedence over the string's real encoding.
        r#"c = 0x80.chr(Encoding::Windows_1252); [c.encoding.name, c.bytes, c.encoding.equal?(Encoding::Windows_1252)]"#,
    ]);
    run_test_error(r#""Ruby".force_encoding(Encoding)"#);
    run_test_error(r#""Ruby".force_encoding(Object.new)"#);
    run_test_error(r#""Ruby".force_encoding(nil)"#);
}

#[test]
fn force_encoding() {
    run_tests(&[
        r#""Ruby".force_encoding("ASCII-8BIT")"#,
        r#""Ruby".force_encoding("UTF-8")"#,
        r#""Ruby".force_encoding(Encoding::UTF_8)"#,
        r#""Ruby".force_encoding(Encoding::ASCII_8BIT)"#,
    ]);
    run_test_error(r#""Ruby".force_encoding(:ASCII)"#);
}

#[test]
fn encoding_misc_group_1() {
    // The new (Phase 1) encoding tags round-trip through
    // `force_encoding`/`#encoding`.
    run_tests(&[
        r#""abc".force_encoding("UTF-16LE").encoding == Encoding::UTF_16LE"#,
        r#""abc".force_encoding("UTF-16BE").encoding == Encoding::UTF_16BE"#,
        r#""abc".force_encoding("ISO-8859-1").encoding == Encoding::ISO_8859_1"#,
        r#""abc".force_encoding("ISO-8859-15").encoding == Encoding::ISO_8859_15"#,
        r#""abc".force_encoding("EUC-JP").encoding == Encoding::EUC_JP"#,
        r#""abc".force_encoding("Windows-31J").encoding == Encoding::Windows_31J"#,
        r#"'abc123'.ascii_only?"#,
        r#"''.ascii_only?"#,
        r#"'日本語'.ascii_only?"#,
        r#"'日本語abc123'.ascii_only?"#,
        // `force_encoding("UTF-8")` on bytes that aren't valid UTF-8
        // can now be observed via `valid_encoding?`. Previously the
        // tag silently asserted validity.
        r#"[0xff].pack("C").force_encoding("UTF-8").valid_encoding?"#,
        r#""abc".force_encoding("UTF-8").valid_encoding?"#,
        // UTF-16 needs an even byte count to validate as a code-unit
        // sequence.
        r#""abc".force_encoding("UTF-16LE").valid_encoding?"#,
        r#""ab".force_encoding("UTF-16LE").valid_encoding?"#,
        r#"Encoding.compatible?("abc", "def".encode("US-ASCII")) == Encoding::US_ASCII"#,
        // 7-bit US-ASCII is compatible with any ASCII-compatible
        // encoding; result encoding is the non-7-bit side.
        r#"Encoding.compatible?("abc".force_encoding("US-ASCII"), "\xff") == Encoding::ASCII_8BIT"#,
        // Two distinct non-ASCII-only encodings → nil.
        r#"Encoding.compatible?("\xff".force_encoding("UTF-8"), "\xff".force_encoding("ASCII-8BIT"))"#,
        // Both ASCII-compatible AND both 7-bit → the *first*
        // (left-side) encoding wins, matching CRuby's
        // `rb_enc_compatible`.
        r#"
              utf8 = "abc".force_encoding("UTF-8")
              ascii = "def".force_encoding("US-ASCII")
              left = Encoding.compatible?(utf8, ascii) == Encoding::UTF_8
              right = Encoding.compatible?(ascii, utf8) == Encoding::US_ASCII
              [left, right]
            "#,
        // 7-bit ASCII-compatible string + ISO-8859 with non-ASCII
        // → ISO-8859 wins.
        r#"
              ascii = "abc"
              iso = "\xff".force_encoding("ISO-8859-1")
              Encoding.compatible?(ascii, iso) == Encoding::ISO_8859_1
            "#,
        // Same encoding always compatible, returns that encoding.
        r#"Encoding.compatible?("abc", "def") == Encoding::UTF_8"#,
        r#"Encoding.compatible?("\xff".force_encoding("UTF-8"), "\xfe".force_encoding("UTF-8")) == Encoding::UTF_8"#,
        // `nil` / Integer arguments are not strings or Encoding
        // objects, so the helper returns `nil`. (CRuby additionally
        // accepts Symbols / Regexps / IOs; Phase 1 keeps the
        // Symbol/Regexp/IO paths unimplemented and they fall
        // through to nil too.)
        r#"Encoding.compatible?("abc", nil).nil?"#,
        r#"Encoding.compatible?("abc", 42).nil?"#,
    ]);
}

#[test]
fn force_encoding_round_trips_iso8859_variants() {
    // Each ISO-8859-N variant has its own constant and
    // `force_encoding` round-trips through `#encoding`.
    for n in [1, 2, 5, 9, 13, 15, 16] {
        let src =
            format!(r#""abc".force_encoding("ISO-8859-{n}").encoding == Encoding::ISO_8859_{n}"#);
        run_test(&src);
    }
}

#[test]
fn force_encoding_round_trips_utf32() {
    run_tests(&[
        r#""abcd".force_encoding("UTF-32LE").encoding == Encoding::UTF_32LE"#,
        r#""abcd".force_encoding("UTF-32BE").encoding == Encoding::UTF_32BE"#,
        // Accept an `Encoding` object as the argument, not just a
        // String.
        r#""Ruby".force_encoding(Encoding::ISO_8859_1).encoding == Encoding::ISO_8859_1"#,
        r#""Ruby".force_encoding(Encoding::UTF_16LE).encoding == Encoding::UTF_16LE"#,
    ]);
}

#[test]
fn encoding_list_is_in_cruby_order() {
    // An encoding's index, what a C extension sees, is its position
    // here, so the order is CRuby's own and not the names sorted.
    run_test_once("Encoding.list.map(&:name)");
    run_test_once(
        "Encoding.list.each_with_index.all? { |e, i| Encoding.find(e.name).equal?(Encoding.list[i]) }",
    );
}

#[test]
fn force_encoding_unknown_name_raises() {
    run_test_error(r#""abc".force_encoding("Bogus-7")"#);
    run_test_error(r#""abc".force_encoding("UTF-99")"#);
}

#[test]
fn encoding_methods_group_1() {
    // `Encoding#name` reports the canonical CRuby name for
    // each variant.
    run_tests(&[
        r#"Encoding::UTF_16LE.name"#,
        r#"Encoding::ISO_8859_5.name"#,
        r#"Encoding::EUC_JP.name"#,
        r#"Encoding::Windows_31J.name"#,
        // `ascii_compatible?` is false for the UTF-16/32 family,
        // true for the ASCII-compatible ones.
        r#"Encoding::UTF_16LE.ascii_compatible?"#,
        r#"Encoding::UTF_32BE.ascii_compatible?"#,
        r#"Encoding::ISO_8859_1.ascii_compatible?"#,
        r#"Encoding::EUC_JP.ascii_compatible?"#,
        // After `force_encoding("US-ASCII")`, a high byte makes the
        // string non-ASCII-only AND invalid.
        r#"
              s = "\xff".force_encoding("US-ASCII")
              [s.ascii_only?, s.valid_encoding?]
            "#,
        // Mutating a single byte via `setbyte` flips the cached
        // classification — `valid_encoding?` should reflect the new
        // bytes on the next call (the test would expose the cache
        // not being cleared).
        r#"
              s = "abc"
              before = s.valid_encoding?
              s.setbyte(0, 0xff)
              [before, s.valid_encoding?]
            "#,
        // Two broken halves can combine into a valid scalar.
        // CRuby reports the resulting string as `valid_encoding?
        // == true`, which only works if the cache is cleared on
        // every `<<` / `+`.
        r#"
              a = [0xC3].pack("C").force_encoding("UTF-8")
              b = [0xA9].pack("C").force_encoding("UTF-8")
              [a.valid_encoding?, b.valid_encoding?, (a + b).valid_encoding?]
            "#,
        // The same bytes can be SevenBit under one encoding and
        // Broken under another — the cache must clear when the
        // tag changes.
        r#"
              s = "abc"
              first = s.valid_encoding?
              s.force_encoding("UTF-16LE")
              [first, s.valid_encoding?]
            "#,
        // Marshal-dumping a string whose declared encoding is a
        // dummy (UTF-16LE here) writes the bytes opaquely; the
        // round-trip recovers the bytes (the encoding tag isn't
        // preserved because monoruby doesn't currently emit a
        // `:encoding` ivar for non-UTF-8 strings).
        r#"
              s = "abcd".force_encoding("UTF-16LE")
              loaded = Marshal.load(Marshal.dump(s))
              [loaded.bytes, loaded.bytesize]
            "#,
    ]);
}

#[test]
fn string_concat_raises_compat_error() {
    // Two distinct broken sides cannot be concatenated.
    run_test_error(r#""\xff".force_encoding("UTF-8") + "\xff".force_encoding("ASCII-8BIT")"#);
    run_test_error(
        r#"
              s = "\xff".force_encoding("UTF-8")
              s << "\xff".force_encoding("ASCII-8BIT")
            "#,
    );
}

#[test]
fn string_concat_empty_adopts_other_encoding() {
    // Empty side adopts the other side's encoding (matters for
    // non-ASCII-compatible encodings).
    run_tests(&[
        r#"("".force_encoding("UTF-16LE") + "abc").encoding == Encoding::UTF_8"#,
        r#"
              s = "".force_encoding("UTF-16LE")
              s << "abc"
              s.encoding == Encoding::UTF_8
            "#,
    ]);
}

#[test]
fn gsub_raises_compat_error_on_replacement() {
    // Receiver is UTF-8 with non-ASCII content that survives the
    // replace, replacement is an ASCII-8BIT byte → CompatibilityError.
    // (When the receiver's only non-ASCII text is what gets
    // replaced, CRuby lets the result take the replacement's
    // encoding instead: `"é".gsub(/é/, "\xff".b)` is "\xFF" in
    // BINARY — see tests/gsub_binary_replacement.rs.)
    run_test_error(r#""éa".gsub(/a/, "\xff".force_encoding("ASCII-8BIT"))"#);
}

#[test]
fn index_assign_raises_compat_error_on_replacement() {
    run_test_error(
        r#"
              s = "é"
              s[0] = "\xff".force_encoding("ASCII-8BIT")
            "#,
    );
}

#[test]
fn length_for_dummy_encodings() {
    run_tests(&[
        // UTF-16: count code units (surrogate pairs count as 2).
        r#""ab".force_encoding("UTF-16LE").length"#,
        r#""abc".force_encoding("UTF-16LE").length"#, // 1.5 + 1 (broken trailing)
        // UTF-32: 1 char per 4 bytes.
        r#""abcd".force_encoding("UTF-32LE").length"#,
        // ISO-8859-N: 1 byte per char.
        r#""\xff\xfe".force_encoding("ISO-8859-1").length"#,
        // Broken UTF-8: each invalid byte counts as one char.
        r#""\xF4\x90\x80\x80".length"#,
        r#""a\xF4\x90\x80\x80b".length"#,
        r#""é\xF4\x90\x80\x80è".length"#,
        // Each yielded character carries the source encoding.
        r#""abc".force_encoding("ASCII-8BIT").chars.all? { |c| c.encoding == Encoding::ASCII_8BIT }"#,
        r#""ab".force_encoding("ISO-8859-1").chars.map(&:encoding) == [Encoding::ISO_8859_1, Encoding::ISO_8859_1]"#,
    ]);
}

#[test]
fn inspect_under_default_external() {
    // `Encoding.default_external` is now stateful (get/set via a
    // gvar). Container #inspect escapes non-ASCII as \uXXXX and
    // tags the result US-ASCII unless default_external is UTF-8.
    run_tests(&[
        // round-trips get/set
        r#"o = Encoding.default_external
               Encoding.default_external = Encoding::US_ASCII
               r = Encoding.default_external.name
               Encoding.default_external = o
               r"#,
        // non-UTF-8 default_external => escaped + US-ASCII result
        r#"o = Encoding.default_external
               Encoding.default_external = Encoding::US_ASCII
               r = [{ "あ": 1 }.inspect, ["café"].inspect,
                    [1, 2].inspect.encoding.name,
                    { a: 1 }.inspect]
               Encoding.default_external = o
               r"#,
        r#"o = Encoding.default_external
               Encoding.default_external = Encoding.find('UTF-32')
               r = [["jp".encode("EUC-JP"), "utf8"].inspect,
                    ["jp".encode("EUC-JP"), "utf8"].inspect.encoding.name,
                    { あ: 1 }.to_s]
               Encoding.default_external = o
               r"#,
        // UTF-8 default_external => unchanged (bare, UTF-8 result)
        r#"o = Encoding.default_external
               Encoding.default_external = Encoding::UTF_8
               r = [{ あ: 1 }.inspect, ["café"].inspect,
                    ["café"].inspect.encoding.name]
               Encoding.default_external = o
               r"#,
    ]);
}

#[test]
fn container_inspect_encoding() {
    // #1841: a container's `#inspect` takes the encoding of its first
    // piece, then that of a non-ASCII one, as CRuby's `inspect_ary` /
    // `inspect_hash` / `inspect_range` build it — not the result
    // encoding wholesale. The harness runs under a UTF-8
    // `default_external`, where `[1].inspect` is still US-ASCII.
    run_tests(&[
        r#"[[].inspect, [1].inspect, [nil].inspect, ["a"].inspect, [1, "a"].inspect,
                ["a", 1].inspect, [:a].inspect, [:"a b"].inspect, [1, "é"].inspect,
                [[1]].inspect, [1..2].inspect].map { [_1, _1.encoding.name] }"#,
        r#"[{}.inspect, { a: 1 }.inspect, { "a b": 1 }.inspect, { "a" => 1 }.inspect,
                { 1 => "é" }.inspect, { あ: 1 }.inspect, { a: "x" }.inspect].map { [_1, _1.encoding.name] }"#,
        r#"[(1..2).inspect, (1..).inspect, (..1).inspect, ("a".."b").inspect,
                (nil..nil).inspect, (1...2).inspect, (1..2).to_s, ("a".."b").to_s,
                (..1).to_s, (nil..nil).to_s].map { [_1, _1.encoding.name] }"#,
        r#"[:a.inspect, :"a b".inspect, :あ.inspect, :"あ b".inspect, :+.inspect,
                :a=.inspect].map { [_1, _1.encoding.name] }"#,
        // The encoding reaches interpolation (a US-ASCII first piece
        // takes the next one's).
        r##"["#{[1]}#{"a".b}".encoding.name, "#{{a: 1}}#{"a".b}".encoding.name,
                "#{1..2}#{"a".b}".encoding.name]"##,
        // A user-defined `#inspect` decides its piece's encoding.
        r#"c = Class.new { def initialize(s) = @s = s; def inspect = @s }
               [[c.new("x".b)], [c.new("x".encode("EUC-JP"))], [c.new("é")],
                [1, c.new("é")], [c.new("あ".encode("EUC-JP"))], { c.new("x".b) => 1 }]
                 .map { [_1.inspect, _1.inspect.encoding.name] }"#,
        // Recursion markers.
        r#"a = [1]; a << a; h = {}; h[:a] = h
               [a.inspect, a.inspect.encoding.name, h.inspect, h.inspect.encoding.name]"#,
    ]);
    for enc in ["US_ASCII", "ASCII_8BIT", "EUC_JP"] {
        run_tests(&[format!(
            r#"o = Encoding.default_external
                   Encoding.default_external = Encoding::{enc}
                   r = [[1], [nil], [1, "a"], ["a", 1], [:a], {{ a: 1 }}, {{ "a" => 1 }},
                        1..2, ..1, "a".."b", :a, :"a b", ["é"], {{ 1 => "é" }}]
                         .map {{ [_1.inspect.b, _1.inspect.encoding.name, _1.to_s.encoding.name] }}
                   Encoding.default_external = o
                   r"#
        )]);
    }
}

#[test]
fn encoding_default_internal() {
    run_tests(&[
        r#"Encoding.default_internal"#,
        // setter and getter round-trip
        r#"
            Encoding.default_internal = Encoding::UTF_8
            res = Encoding.default_internal == Encoding::UTF_8
            Encoding.default_internal = nil
            res
        "#,
        r#"
            Encoding.default_internal = nil
            Encoding.default_internal
        "#,
        // string argument to setter
        r#"
            Encoding.default_internal = "UTF-8"
            res = Encoding.default_internal == Encoding::UTF_8
            Encoding.default_internal = nil
            res
        "#,
        r#"
            list = Encoding.list
            list.is_a?(Array)
            "#,
    ]);
}

#[test]
fn encoding_find() {
    run_test_no_result_check(
        r#"
            raise unless Encoding.find("UTF-8").is_a?(Encoding)
            raise unless Encoding.find("ASCII-8BIT").is_a?(Encoding)
            raise unless Encoding.find("US-ASCII").is_a?(Encoding)
            raise unless Encoding.find("BINARY").is_a?(Encoding)
            raise unless Encoding.find("ASCII").is_a?(Encoding)
            raise unless Encoding.find("locale").is_a?(Encoding)
            raise unless Encoding.find("Shift_JIS").is_a?(Encoding)
            raise unless Encoding.find("ISO-8859-1").is_a?(Encoding)
            raise unless Encoding.find("EUC-JP").is_a?(Encoding)
            "#,
    );
}

#[test]
fn encoding_aliases() {
    run_tests(&[
        r#"
            Encoding.aliases.is_a?(Hash)
            "#,
        r#""hello".encode("UTF-8")"#,
        r#""hello".encode("US-ASCII")"#,
        r#""hello".encode("UTF-8").encoding.name"#,
        r#"s = "hello"; s.encode!("UTF-8"); s.encoding.name"#,
        // PR #361: `String#encode` (Ruby override + Rust encode) updates
        // the encoding tag of the result instead of returning self verbatim.
        r#""hello".encode("US-ASCII").encoding.name"#,
        r#""hello".encode("ASCII-8BIT").encoding.name"#,
        r#""hello".encode(Encoding::US_ASCII).encoding.name"#,
        // Original is untouched; encode returns a copy.
        r#"s = "hello"; s.encode("US-ASCII"); s.encoding.name"#,
        r#"
            Encoding.compatible?("a", "b").nil?.!
            "#,
    ]);
}

#[test]
fn warning_module() {
    // Warning[] returns category status
    run_tests(&[
        "Warning[:deprecated]",
        "Warning[:experimental]",
        "Warning[:performance]",
        // Warning[]= sets category
        r#"
            old = Warning[:deprecated]
            Warning[:deprecated] = false
            res = Warning[:deprecated]
            Warning[:deprecated] = old
            res
        "#,
    ]);
    // Invalid category raises ArgumentError
    run_test_error("Warning[:nonexistent]");
}

#[test]
fn encoding_constants_group_1() {
    run_tests(&[
        // Encoding::CompatibilityError exists and inherits from EncodingError
        "Encoding::CompatibilityError.is_a?(Class)",
        "Encoding::CompatibilityError < EncodingError",
        // ASCII-compatible encodings
        r#"Encoding::UTF_8.ascii_compatible?"#,
        r#"Encoding::US_ASCII.ascii_compatible?"#,
        r#"Encoding::ASCII_8BIT.ascii_compatible?"#,
        r#"Encoding::ISO_8859_1.ascii_compatible?"#,
        r#"Encoding::Shift_JIS.ascii_compatible?"#,
        r#"Encoding::EUC_JP.ascii_compatible?"#,
        // Non-ASCII-compatible encodings
        r#"Encoding::UTF_16.ascii_compatible?"#,
        r#"Encoding::UTF_16BE.ascii_compatible?"#,
        r#"Encoding::UTF_16LE.ascii_compatible?"#,
        r#"Encoding::UTF_32.ascii_compatible?"#,
        r#"Encoding::UTF_32BE.ascii_compatible?"#,
        r#"Encoding::UTF_32LE.ascii_compatible?"#,
        // Non-dummy encodings
        r#"Encoding::UTF_8.dummy?"#,
        r#"Encoding::US_ASCII.dummy?"#,
        r#"Encoding::ASCII_8BIT.dummy?"#,
        r#"Encoding::UTF_16BE.dummy?"#,
        r#"Encoding::UTF_16LE.dummy?"#,
        r#"Encoding::Shift_JIS.dummy?"#,
        // Dummy encodings (stateful / no-BOM UTF-16/32)
        r#"Encoding::UTF_16.dummy?"#,
        r#"Encoding::UTF_32.dummy?"#,
        r#"Encoding::ISO_2022_JP.dummy?"#,
        // Defined and reachable as Encoding objects (CRuby uses
        // mixed-case canonical identifiers for the dummy / mac-family
        // names — this is the literal constant identifier).
        r#"Encoding::UTF_7.is_a?(Encoding)"#,
        r#"Encoding::Emacs_Mule.is_a?(Encoding)"#,
        r#"Encoding::CP50220.is_a?(Encoding)"#,
        r#"Encoding::CP50221.is_a?(Encoding)"#,
        // Their `dummy?` is true (CRuby-strict set).
        r#"Encoding::UTF_7.dummy?"#,
        r#"Encoding::CP50220.dummy?"#,
        // Mac-family aliases reachable, dummy? false.
        r#"Encoding::MacCyrillic.is_a?(Encoding)"#,
        r#"Encoding::MacGreek.is_a?(Encoding)"#,
        r#"Encoding::MacRoman.is_a?(Encoding)"#,
        r#"Encoding::MacTurkish.dummy?"#,
        r#"Encoding::Big5_HKSCS.is_a?(Encoding)"#,
        // ASCII <-> US_ASCII share the same Value (object identity).
        r#"Encoding::ASCII.equal?(Encoding::US_ASCII)"#,
        r#"Encoding::ASCII == Encoding::US_ASCII"#,
        // CP65001 <-> UTF_8 share the same Value.
        r#"Encoding::CP65001.equal?(Encoding::UTF_8)"#,
        r#"Encoding::CP65001 == Encoding::UTF_8"#,
        // BINARY <-> ASCII_8BIT (existing behaviour, asserted for parity).
        r#"Encoding::BINARY.equal?(Encoding::ASCII_8BIT)"#,
        // Pre-existing: Encoding.find with a String name.
        r#"Encoding.find("UTF-8").is_a?(Encoding)"#,
        // New: Encoding.find with an Encoding object returns it as-is.
        r#"Encoding.find(Encoding::UTF_8).equal?(Encoding::UTF_8)"#,
        r#"Encoding.find(Encoding::ASCII_8BIT).equal?(Encoding::ASCII_8BIT)"#,
        r#"Encoding.name_list.is_a?(Array)"#,
        r#"Encoding.name_list.all? { |n| n.is_a?(String) }"#,
        r#"Encoding.name_list.include?("UTF-8")"#,
        r#"Encoding.name_list.include?("ASCII-8BIT")"#,
        // Aliases listed alongside canonical names.
        r#"Encoding.name_list.include?("BINARY")"#,
        r#"Encoding.name_list.include?("CP65001")"#,
        r#"Encoding::UTF_8.names.is_a?(Array)"#,
        r#"Encoding::UTF_8.names.include?("UTF-8")"#,
        r#"Encoding::UTF_8.names.include?("CP65001")"#,
        r#"Encoding::ASCII_8BIT.names.include?("ASCII-8BIT")"#,
        r#"Encoding::ASCII_8BIT.names.include?("BINARY")"#,
        r#"Encoding::US_ASCII.names.include?("US-ASCII")"#,
        r#"Encoding::US_ASCII.names.include?("ASCII")"#,
        // ASCII-8BIT renders as the 3.4+ canonical `BINARY (ASCII-8BIT)` form.
        r#"Encoding::ASCII_8BIT.inspect"#,
        // Plain non-dummy encoding: `#<Encoding:NAME>`.
        r#"Encoding::UTF_8.inspect"#,
        r#"Encoding::US_ASCII.inspect"#,
        // Dummy encoding: `(dummy)` suffix.
        r#"Encoding::UTF_7.inspect"#,
        r#"Encoding::ISO_2022_JP.inspect"#,
        r#"Encoding::UTF_16.inspect"#,
    ]);
}

#[test]
fn force_encoding_accepts_dummy_aliases() {
    // The new dummy / Mac-family aliases are accepted without
    // raising. monoruby internally normalises the encoding tag to
    // ASCII-8BIT (it doesn't transcode), so we just assert that
    // the call returns a String.
    run_test_no_result_check(
        r#"
            raise unless "abc".force_encoding("UTF-7").is_a?(String)
            raise unless "abc".force_encoding("Emacs-Mule").is_a?(String)
            raise unless "abc".force_encoding("CP50220").is_a?(String)
            raise unless "abc".force_encoding("MacCyrillic").is_a?(String)
            "#,
    );
}

#[test]
fn converter_group_1() {
    run_tests(&[
        // src/dst encodings round-trip through the stashed ivars, and
        // a basic ASCII-only convert returns the input bytes tagged
        // with the destination encoding.
        r#"Encoding::Converter.new("UTF-8", "Shift_JIS").source_encoding == Encoding::UTF_8"#,
        r#"Encoding::Converter.new("UTF-8", "Shift_JIS").destination_encoding == Encoding::Shift_JIS"#,
        r#"Encoding::Converter.new("UTF-8", "Shift_JIS").convert("hello")"#,
        r#"Encoding::Converter.new("UTF-8", "Shift_JIS").convert("hello").encoding == Encoding::Shift_JIS"#,
        // CRuby formats Converters as `#<Encoding::Converter: SRC to DST>`.
        r#"Encoding::Converter.new("UTF-8", "Shift_JIS").inspect"#,
        r#"Encoding::Converter.new("Shift_JIS", "UTF-8").inspect"#,
        // After `#finish`, subsequent `#convert` raises ArgumentError.
        // `finish` itself returns an empty string in the dst encoding.
        r#"Encoding::Converter.new("UTF-8", "Shift_JIS").finish"#,
        r#"Encoding::Converter.new("UTF-8", "Shift_JIS").finish.encoding == Encoding::Shift_JIS"#,
        r#"
              ec = Encoding::Converter.new("UTF-8", "Shift_JIS")
              ec.finish
              begin
                ec.convert("x")
                :no_raise
              rescue ArgumentError
                :ok
              end
            "#,
        // Default replacement: "?" tagged US-ASCII for non-UTF dst,
        // "�" tagged UTF-8 for UTF-8 dst.
        r#"Encoding::Converter.new("UTF-8", "Shift_JIS").replacement"#,
        r#"Encoding::Converter.new("UTF-8", "Shift_JIS").replacement.encoding == Encoding::US_ASCII"#,
        r#"Encoding::Converter.new("Shift_JIS", "UTF-8").replacement"#,
        r#"Encoding::Converter.new("Shift_JIS", "UTF-8").replacement.encoding == Encoding::UTF_8"#,
        // Setter validates encodability against the destination.
        r#"
              ec = Encoding::Converter.new("UTF-8", "Shift_JIS")
              ec.replacement = "?"
              ec.replacement
            "#,
        // Unencodable replacement raises Encoding::UndefinedConversionError.
        // ISO-8859-1 has an `encoding_rs` entry, so the encodability
        // check actually runs (US-ASCII would skip it because monoruby
        // routes UsAscii through a fast path that bypasses
        // `encoding_to_rs`).
        r#"
              ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
              begin
                ec.replacement = "日"
                :no_raise
              rescue Encoding::UndefinedConversionError
                :ok
              end
            "#,
        // Two Converters compare equal iff they share src and dst.
        r#"
              a = Encoding::Converter.new("UTF-8", "Shift_JIS")
              b = Encoding::Converter.new("UTF-8", "Shift_JIS")
              a == b
            "#,
        r#"
              a = Encoding::Converter.new("UTF-8", "Shift_JIS")
              b = Encoding::Converter.new("Shift_JIS", "UTF-8")
              a == b
            "#,
    ]);
}

#[test]
fn converter_utf16_32_pairs_supported() {
    // UTF-16/UTF-32 (LE/BE) now have hand-rolled codecs, so
    // `Encoding::Converter.new` accepts these pairs (it used to
    // raise ConverterNotFoundError for UTF-32).
    run_tests(&[
        r#"Encoding::Converter.new("UTF-8", "UTF-32BE").class.name"#,
        r#"Encoding::Converter.new("UTF-32LE", "UTF-8").class.name"#,
        r#"Encoding::Converter.new("UTF-16LE", "UTF-8").class.name"#,
        r#"Encoding::Converter.new("UTF-16BE", "UTF-32LE").class.name"#,
        r#"Encoding::Converter.new("UTF-32LE", "UTF-16BE").class.name"#,
    ]);
}

#[test]
fn converter_utf16_32_transcodes_both_ways() {
    // The UTF-16/UTF-32 codecs are reached through a UTF-8 pivot,
    // so both a wide source and a wide destination convert, and a
    // wide pair converts through the middle.
    run_tests(&[
        r#"Encoding::Converter.new("UTF-8", "UTF-16LE").convert("a\u3042").bytes"#,
        r#"Encoding::Converter.new("UTF-8", "UTF-32BE").convert("a\u3042").bytes"#,
        r#"Encoding::Converter.new("UTF-16LE", "UTF-8").convert("a\u3042".encode("UTF-16LE")).bytes"#,
        r#"Encoding::Converter.new("UTF-16BE", "UTF-32LE").convert("a\u3042".encode("UTF-16BE")).bytes"#,
        r#"
              c = Encoding::Converter.new("UTF-8", "UTF-16BE")
              s = +"abc"
              d = +""
              r = c.primitive_convert(s, d)
              [r, s, d.bytes]
            "#,
        // A destination cap that cuts the output mid-way stops with
        // `:destination_buffer_full`, and a cap that cannot hold a
        // whole code unit writes none of it.
        r#"
              c = Encoding::Converter.new("UTF-8", "UTF-16LE")
              s = +"abc"
              d = +""
              [c.primitive_convert(s, d, nil, 2), d.bytes]
            "#,
        r#"
              c = Encoding::Converter.new("UTF-8", "UTF-32LE")
              s = +"abc"
              d = +""
              c.primitive_convert(s, d, nil, 3)
            "#,
        r#"
              c = Encoding::Converter.new("UTF-8", "UTF-16LE")
              s = +"\u3042b"
              d = +""
              [c.primitive_convert(s, d, nil, 2), d.bytes]
            "#,
        r#""a\u3042".encode("UTF-32LE").encode("UTF-8").bytes"#,
        // `invalid: :replace` on a wide source replaces the bad
        // unit and converts the rest, in either byte order.
        r#""a\x00\x00\xd8\x62\x00".b.force_encoding("UTF-16LE").encode("UTF-8", invalid: :replace).bytes"#,
        r#""\x00\x61\xd8\x00\x00\x62".b.force_encoding("UTF-16BE").encode("UTF-8", invalid: :replace).bytes"#,
    ]);
}

#[test]
fn a_converter_streams_the_pivot_wrappers() {
    // CESU-8 and `UTF8-MAC` are the ordinary pipeline with a
    // rewrite on one side, so a converter runs them a chunk at a
    // time. Before #1576 the CESU-8 pair was refused outright and
    // the `UTF8-MAC` one was built and then handed its bytes
    // through unconverted.
    run_tests(&[
        r#"Encoding::Converter.new("UTF-8", "CESU-8").convert("aあ\u{1F600}").bytes"#,
        r#"Encoding::Converter.new("CESU-8", "UTF-8").convert("aあ\u{1F600}".encode("CESU-8")).bytes"#,
        r#"Encoding::Converter.new("UTF-8", "UTF8-MAC").convert("が").bytes"#,
        r#"Encoding::Converter.new("CESU-8", "EUC-JP").convert("あ".encode("CESU-8")).bytes"#,
        r#"
              c = Encoding::Converter.new("UTF-8", "CESU-8")
              [c.convert("a").bytes, c.convert("\u{1F600}").bytes, c.finish.bytes]
            "#,
        r#"
              c = Encoding::Converter.new("UTF-8", "UTF8-MAC")
              [c.convert("a").bytes, c.convert("が").bytes, c.finish.bytes]
            "#,
        r#"Encoding::Converter.new("UTF-8", "CESU-8").convert("a").encoding.to_s"#,
    ]);
}

#[test]
fn a_utf8_mac_source_holds_its_trailing_cluster() {
    // The next chunk may open with a mark that composes onto the
    // character before it, so a streamed `UTF8-MAC` source keeps
    // the last one back until `#finish` says no more is coming.
    // That is why even `"abc"` comes out as `"ab"` and then `"c"`,
    // and why a mark split across two chunks still composes
    // (#1576).
    run_tests(&[
        r#"
              c = Encoding::Converter.new("UTF8-MAC", "UTF-8")
              [c.convert("abc".b.force_encoding("UTF8-MAC")).bytes, c.finish.bytes]
            "#,
        r#"
              c = Encoding::Converter.new("UTF8-MAC", "UTF-8")
              [c.convert("あか".b.force_encoding("UTF8-MAC")).bytes,
               c.convert("゙い".b.force_encoding("UTF8-MAC")).bytes,
               c.finish.bytes]
            "#,
        r#"
              c = Encoding::Converter.new("UTF8-MAC", "UTF-8")
              [c.convert("が".b.force_encoding("UTF8-MAC")).bytes, c.finish.bytes]
            "#,
        // Half a character at the end is held for a different
        // reason, and `#finish` is where it becomes an error.
        r#"
              c = Encoding::Converter.new("UTF8-MAC", "UTF-8")
              c.convert("a\xE3\x81".b.force_encoding("UTF8-MAC")).bytes
              begin; c.finish; rescue => e; [e.class.name, e.message]; end
            "#,
    ]);
}

#[test]
fn a_converter_writes_the_dummies_bom_once() {
    // `UTF-16` and `UTF-32` name no byte order of their own, so
    // CRuby's encoder writes a BOM and then the big-endian form.
    // A stream writes that BOM ahead of the first character it
    // emits and never again — so a call that emits nothing, and
    // a `#finish` with nothing held, write none at all (#1576).
    run_tests(&[
        r#"Encoding::Converter.new("UTF-8", "UTF-16").convert("aあ").bytes"#,
        r#"Encoding::Converter.new("UTF-8", "UTF-32").convert("aあ").bytes"#,
        r#"
              c = Encoding::Converter.new("UTF-8", "UTF-16")
              [c.convert("a").bytes, c.convert("あ").bytes, c.finish.bytes]
            "#,
        r#"
              c = Encoding::Converter.new("UTF-8", "UTF-32")
              [c.convert("").bytes, c.convert("a").bytes, c.finish.bytes]
            "#,
        r#"Encoding::Converter.new("UTF-8", "UTF-16").finish.bytes"#,
        r#"Encoding::Converter.new("UTF-8", "UTF-16").convert("a").encoding.to_s"#,
        r#"
              c = Encoding::Converter.new("UTF-8", "UTF-16")
              s = +"ab"
              d = +""
              [c.primitive_convert(s, d), d.bytes]
            "#,
    ]);
}

#[test]
fn a_converter_reads_the_dummies_bom_once() {
    // The other way round: the BOM opens the stream, names the
    // byte order, and is consumed — the chunks after it carry
    // none, so the converter has to remember what it said. A
    // stream that does not open with one at all is ill-formed
    // (#1576).
    run_tests(&[
        r#"Encoding::Converter.new("UTF-16", "UTF-8").convert("aあ".encode("UTF-16")).bytes"#,
        r#"Encoding::Converter.new("UTF-32", "UTF-8").convert("aあ".encode("UTF-32")).bytes"#,
        r#"
              c = Encoding::Converter.new("UTF-16", "UTF-8")
              [c.convert("\xFE".b.force_encoding("UTF-16")).bytes,
               c.convert("\xFF\x30\x42".b.force_encoding("UTF-16")).bytes,
               c.convert("\x30\x44".b.force_encoding("UTF-16")).bytes]
            "#,
        r#"
              c = Encoding::Converter.new("UTF-16", "UTF-8")
              [c.convert("\xFF\xFE\x42\x30".b.force_encoding("UTF-16")).bytes,
               c.convert("\x44\x30".b.force_encoding("UTF-16")).bytes]
            "#,
        r#"
              c = Encoding::Converter.new("UTF-16", "UTF-8")
              begin
                c.convert("\x30\x42\x30\x44".b.force_encoding("UTF-16"))
              rescue => e
                [e.class.name, e.message]
              end
            "#,
    ]);
}

#[test]
fn half_a_surrogate_pair_is_incomplete_not_malformed() {
    // A big-endian high surrogate followed by the first byte of
    // what could still be its partner is three quarters of a pair,
    // not a malformed unit — and a stream fed by the byte is
    // exactly how it arrives. The byte that *cannot* open a low
    // surrogate is still the malformed one, read again (#1576).
    run_tests(&[
        r#"
              c = Encoding::Converter.new("UTF-16BE", "UTF-8")
              s = "\u{1F600}".encode("UTF-16BE")
              [s.bytes.map { |b| c.convert(b.chr.force_encoding("UTF-16BE")).bytes }, c.finish.bytes]
            "#,
        r#"
              begin
                "\xD8\x3D\x00\x61".b.force_encoding("UTF-16BE").encode("UTF-8")
              rescue => e
                [e.class.name, e.message]
              end
            "#,
    ]);
}

#[test]
fn what_a_utf8_mac_source_holds_back_and_what_it_does_not() {
    // Only a character a mark can attach to is worth keeping: in
    // CRuby's table that is the Basic Multilingual Plane, so an
    // astral character at the end of a chunk goes out with the
    // rest of it. And a chunk that ends mid-character must not
    // settle the cluster in front of it either, or the
    // composition the next chunk was going to complete is lost
    // (#1576).
    run_tests(&[
        r#"
              c = Encoding::Converter.new("UTF8-MAC", "UTF-8")
              [c.convert("a\u{1F600}".b.force_encoding("UTF8-MAC")).bytes, c.finish.bytes]
            "#,
        r#"
              c = Encoding::Converter.new("UTF8-MAC", "UTF-8")
              [c.convert("a漢".b.force_encoding("UTF8-MAC")).bytes, c.finish.bytes]
            "#,
        r#"
              c = Encoding::Converter.new("UTF8-MAC", "UTF-8")
              s = "が".b.force_encoding("UTF8-MAC")
              [s.bytes.each_slice(2).map { |g| c.convert(g.pack("C*").force_encoding("UTF8-MAC")).bytes },
               c.finish.bytes]
            "#,
        r#"
              c = Encoding::Converter.new("UTF8-MAC", "EUC-JP")
              s = "が".b.force_encoding("UTF8-MAC")
              [s.bytes.each_slice(2).map { |g| c.convert(g.pack("C*").force_encoding("UTF8-MAC")).bytes },
               c.finish.bytes]
            "#,
    ]);
}

#[test]
fn a_streamed_error_names_the_hops_the_conversion_took() {
    // `UTF8-MAC` holds UTF-8's bytes, so `is_utf8_compatible`
    // called it the pivot and the message lost a hop; a dummy
    // resolved to the end its BOM named and the message reported
    // that instead of the encoding the converter was built with
    // (#1576).
    run_tests(&[
        r#"
              begin
                Encoding::Converter.new("UTF8-MAC", "US-ASCII").convert("あ".encode("UTF8-MAC"))
              rescue => e
                [e.class.name, e.message]
              end
            "#,
        r#"
              begin
                Encoding::Converter.new("UTF-16", "EUC-JP").convert("\u{1F600}".encode("UTF-16"))
              rescue => e
                [e.class.name, e.message]
              end
            "#,
        r#"
              begin
                Encoding::Converter.new("CESU-8", "US-ASCII").convert("あ".encode("CESU-8"))
              rescue => e
                [e.class.name, e.message]
              end
            "#,
    ]);
}

#[test]
fn a_capped_destination_stops_where_it_can_through_the_wrappers() {
    // The rewrite runs on whole units, so a cap that cuts one
    // fills the destination to the byte and holds the rest for the
    // next call — and the BOM is output like any other: a cap too
    // small for it writes what fits rather than nothing at all,
    // which is what a caller looping to `:finished` needs (#1576).
    run_tests(&[
        r#"
              [["UTF-8","CESU-8"],["CESU-8","UTF-8"],["UTF-8","UTF8-MAC"],["UTF8-MAC","UTF-8"]].map do |s, d|
                c = Encoding::Converter.new(s, d)
                src = "aあb".encode(s).dup
                dst = +""
                [c.primitive_convert(src, dst, nil, 3), dst.bytes, src.bytes]
              end
            "#,
        r#"
              c = Encoding::Converter.new("UTF-8", "UTF-32")
              src = +"aあb"
              dst = +""
              [c.primitive_convert(src, dst, nil, 3), dst.bytes, src.bytes]
            "#,
    ]);
}

#[test]
fn a_wrapper_source_reports_and_replaces_what_it_cannot_read() {
    // CESU-8's walk is its converter, so a lone surrogate half is
    // a malformed sequence there and `invalid: :replace` scrubs it
    // with the destination's replacement. A `UTF8-MAC` or dummy
    // source in replacement mode cannot take the single-shot path
    // the other encodings do — it has a BOM or a held cluster to
    // remember — so it streams, and still holds one back (#1576).
    run_tests(&[
        r#"
              begin
                Encoding::Converter.new("CESU-8", "UTF-8").convert("a\xED\xA0\x80z".b.force_encoding("CESU-8"))
              rescue => e
                [e.class.name, e.message]
              end
            "#,
        r#"
              Encoding::Converter.new("CESU-8", "UTF-8", invalid: :replace)
                .convert("a\xED\xA0\x80z".b.force_encoding("CESU-8")).bytes
            "#,
        r#"
              c = Encoding::Converter.new("UTF8-MAC", "EUC-JP", undef: :replace)
              [c.convert("a\u{1F600}b".encode("UTF8-MAC")).bytes, c.finish.bytes]
            "#,
        r#"
              c = Encoding::Converter.new("UTF-16", "EUC-JP", undef: :replace)
              [c.convert("a\u{1F600}b".encode("UTF-16")).bytes, c.finish.bytes]
            "#,
        r#"
              c = Encoding::Converter.new("UTF-8", "CESU-8", undef: :replace)
              [c.convert("a\u{1F600}b").bytes, c.finish.bytes]
            "#,
    ]);
}

#[test]
fn a_wrapper_conversion_is_observable_the_way_the_others_are() {
    // What `#finish` raises when the cluster it was holding turns
    // out to have no cell, and that a wrapper source reports its
    // error through `primitive_errinfo` / `putback` / `last_error`
    // as every other source does (#1576).
    run_tests(&[
        r#"
              c = Encoding::Converter.new("UTF8-MAC", "US-ASCII")
              a = c.convert("aあ".encode("UTF8-MAC")).bytes
              b = (begin; c.finish; rescue => e; [e.class.name, e.message]; end)
              [a, b]
            "#,
        r#"
              c = Encoding::Converter.new("CESU-8", "UTF-8")
              src = "a\xED\xA0\x80z".b.force_encoding("CESU-8")
              dst = +""
              c.primitive_convert(src.dup, dst)
              e = c.primitive_errinfo
              [dst.bytes, e[0], e[2], e[3], e[4], c.putback.bytes, c.last_error.class.name]
            "#,
        // A dummy source a chunk at a time through the other
        // entry point: the BOM arrives in the first and the
        // second is read in the byte order it named.
        r#"
              c = Encoding::Converter.new("UTF-16", "UTF-8")
              s = "aあ".encode("UTF-16")
              d1 = +""; d2 = +""
              c.primitive_convert(s.byteslice(0, 4).dup, d1, nil, nil, partial_input: true)
              c.primitive_convert(s.byteslice(4, 2).dup, d2, nil, nil, partial_input: true)
              [d1.bytes, d2.bytes]
            "#,
        // And that the pairs describe themselves like any other.
        r#"
              [["UTF-8","CESU-8"],["UTF-8","UTF-16"],["CESU-8","UTF-8"],["UTF8-MAC","UTF-8"]].map do |s, d|
                Encoding::Converter.new(s, d).convpath.map { |x| x.is_a?(Array) ? x.map(&:name) : x }
              end
            "#,
        r#"%w[CESU-8 UTF-16 UTF-32 UTF8-MAC].map { |e| Encoding::Converter.search_convpath("UTF-8", e).size }"#,
    ]);
}

#[test]
fn the_carrier_sets_are_their_bases_with_a_vendors_emoji() {
    // Storage, iteration and validity are the base's throughout —
    // `UTF8-DoCoMo` is UTF-8's bytes, `SJIS-DoCoMo` is
    // Windows-31J's cells — and only a conversion tells them
    // apart (#1573).
    run_tests(&[
        r#"
              %w[UTF8-DoCoMo UTF8-KDDI UTF8-SoftBank SJIS-DoCoMo SJIS-KDDI SJIS-SoftBank].map do |n|
                e = Encoding.find(n)
                [e.name, e.dummy?, e.ascii_compatible?, e.names,
                 "abc".dup.force_encoding(n).valid_encoding?]
              end
            "#,
        r#"
              %w[UTF8-DoCoMo UTF8-KDDI UTF8-SoftBank SJIS-DoCoMo SJIS-KDDI SJIS-SoftBank].map do |n|
                ["☀".encode(n).bytes, "☀".encode(n).encode("UTF-8").bytes]
              end
            "#,
        // The cells Windows-31J holds and a carrier does not.
        r#"
              c = [0xF8, 0xA0].pack("C*")
              [c.dup.force_encoding("Windows-31J").encode("UTF-8").unpack("U*"),
               c.dup.force_encoding("SJIS-DoCoMo").encode("UTF-8").unpack("U*")]
            "#,
        r#"Encoding.name_list.sort == Encoding.name_list.sort.uniq"#,
    ]);
}

#[test]
fn one_carriers_emoji_converts_to_another_without_a_unicode_meaning() {
    // A conversion with a carrier at each end is CRuby's own
    // transcoder, not a round trip through the pivot: DoCoMo's
    // emoji for `U+1F600` means nothing in Unicode — converting it
    // to UTF-8 raises — and still spells itself in KDDI's and
    // SoftBank's alphabets (#1573).
    run_tests(&[
        r#"
              d = "\u{1F600}".encode("UTF8-DoCoMo")
              [d.unpack("U*"),
               (begin; d.encode("UTF-8"); rescue => e; e.class.name; end),
               d.encode("UTF8-KDDI").unpack("U*"),
               d.encode("SJIS-SoftBank").bytes,
               d.encode("UTF-8", undef: :replace).bytes]
            "#,
        // And the same through a converter, for the pairs that
        // cross a base as well as a vendor.
        r#"
              [["SJIS-DoCoMo","UTF8-KDDI"],["SJIS-KDDI","SJIS-SoftBank"],["UTF8-SoftBank","SJIS-DoCoMo"]].map do |s, d|
                src = "a☀b".encode(s)
                [src.encode(d).bytes, Encoding::Converter.new(s, d).convert(src.dup).bytes]
              end
            "#,
        r#"
              c = Encoding::Converter.new("UTF-8", "UTF8-DoCoMo")
              [c.convert("a☀").bytes, c.convert("☁b").bytes, c.finish.bytes]
            "#,
        // `undef: :replace` stands in for an emoji the other
        // carrier has not got, as it does for any other character.
        r#"
              %w[UTF-8 Windows-31J EUC-JP US-ASCII].map do |d|
                "\u{1F600}".encode("UTF8-DoCoMo").encode(d, undef: :replace).bytes
              end
            "#,
    ]);
}

#[test]
fn converter_utf16_32_source_error_positions() {
    // Where a wide source first stops decoding: a UTF-32 group that
    // is a surrogate or out of range, a group the input ends in the
    // middle of, a lone low surrogate, an odd trailing byte — and,
    // for each, that a well-formed surrogate *pair* before it is
    // stepped over rather than mistaken for the error. Everything
    // decoded before the bad unit still reaches the destination.
    run_test_once(
        r#"
              def t(s, enc)
                c = Encoding::Converter.new(enc, "UTF-8")
                src = +s.b
                d = +""
                r = c.primitive_convert(src, d)
                e = c.primitive_errinfo
                [r, d.bytes, e[3]&.bytes, e[4]&.bytes]
              end
              [
                t("\x61\x00\x00\x00\x00\xd8\x00\x00", "UTF-32LE"),
                t("\x61\x00\x00\x00\x00\x00\x11\x00", "UTF-32LE"),
                t("\x61\x00\x00\x00\x62\x00", "UTF-32LE"),
                t("\x00\xd8\x00\xdc\x00\xdc\x61\x00", "UTF-16LE"),
                t("\x61\x00\x00\xdc", "UTF-16LE"),
                t("\x61\x00\x62", "UTF-16LE"),
                t("\x00\xd8\x00\xdc\x61\x00", "UTF-16LE"),
                t("\x00\x00\x00\x61\x00\x00\xd8\x00", "UTF-32BE"),
                t("\x00\x61\xdc\x00", "UTF-16BE"),
              ]
            "#,
    );
}

#[test]
fn converter_utf16_readagain_is_byte_order_dependent() {
    // A high surrogate that no low surrogate completes: how much of
    // the following unit CRuby re-reads is how much of it the byte
    // order made it read before it knew. Little-endian the second
    // byte decides, so the whole unit is put back — and a high
    // surrogate with a single byte after it is an *incomplete*
    // three-byte prefix, not a finished error. Big-endian the first
    // byte decides, so one byte suffices.
    run_tests(&[
        r#"
              c = Encoding::Converter.new("UTF-16LE", "ISO-8859-1")
              s = +"a\x00\x00\xd8\x62\x00".b
              d = +""
              r = c.primitive_convert(s, d)
              [r, d.bytes, c.primitive_errinfo[3].bytes, c.primitive_errinfo[4].bytes, c.putback.bytes]
            "#,
        r#"
              c = Encoding::Converter.new("UTF-16BE", "ISO-8859-1")
              s = +"\x00\x61\xd8\x00\x00\x62".b
              d = +""
              r = c.primitive_convert(s, d)
              [r, d.bytes, c.primitive_errinfo[3].bytes, c.primitive_errinfo[4].bytes, c.putback.bytes]
            "#,
        r#"
              begin
                "\x00\xd8\x61".b.force_encoding("UTF-16LE").encode("UTF-8")
              rescue Encoding::InvalidByteSequenceError => e
                [e.error_bytes.bytes, e.readagain_bytes&.bytes, e.incomplete_input?]
              end
            "#,
        r#"
              begin
                "\xd8\x00\x00".b.force_encoding("UTF-16BE").encode("UTF-8")
              rescue Encoding::InvalidByteSequenceError => e
                [e.error_bytes.bytes, e.readagain_bytes&.bytes, e.incomplete_input?]
              end
            "#,
        // A high surrogate with nothing at all after it is an
        // incomplete pair whichever way round the units are.
        r#"
              begin
                "\x00\xd8".b.force_encoding("UTF-16LE").encode("UTF-8")
              rescue Encoding::InvalidByteSequenceError => e
                [e.error_bytes.bytes, e.readagain_bytes&.bytes, e.incomplete_input?]
              end
            "#,
    ]);
}

#[test]
fn converter_group_2() {
    run_tests(&[
        // The 3rd arg (Integer flag mask) is tolerated; constructor
        // succeeds.
        r#"
              flags = Encoding::Converter::INVALID_REPLACE | Encoding::Converter::UNDEF_REPLACE
              Encoding::Converter.new("UTF-8", "Shift_JIS", flags).is_a?(Encoding::Converter)
            "#,
        // The Encoding::Converter::* flag constants exist as Integers
        // (the values themselves don't have to match CRuby — only
        // that they're defined and integer-typed so spec setup
        // like `INVALID_REPLACE | UNDEF_REPLACE` works).
        r#"Encoding::Converter::INVALID_REPLACE.is_a?(Integer)"#,
        r#"Encoding::Converter::UNDEF_REPLACE.is_a?(Integer)"#,
        r#"Encoding::Converter::UNDEF_HEX_CHARREF.is_a?(Integer)"#,
        r#"Encoding::Converter::PARTIAL_INPUT.is_a?(Integer)"#,
        r#"Encoding::Converter::AFTER_OUTPUT.is_a?(Integer)"#,
        r#"Encoding::Converter::UNIVERSAL_NEWLINE_DECORATOR.is_a?(Integer)"#,
        r#"Encoding::Converter::CRLF_NEWLINE_DECORATOR.is_a?(Integer)"#,
        r#"Encoding::Converter::CR_NEWLINE_DECORATOR.is_a?(Integer)"#,
        r#"Encoding::Converter::XML_TEXT_DECORATOR.is_a?(Integer)"#,
        r#"Encoding::Converter::XML_ATTR_CONTENT_DECORATOR.is_a?(Integer)"#,
        r#"Encoding::Converter::XML_ATTR_QUOTE_DECORATOR.is_a?(Integer)"#,
        r#"Encoding::Converter::INVALID_MASK.is_a?(Integer)"#,
        r#"Encoding::Converter::UNDEF_MASK.is_a?(Integer)"#,
        // UTF-16/32 → UTF-8, ISO-2022-JP → STATELESS_ISO_2022_JP,
        // ASCII-compatible inputs → nil. Accepts both Encoding
        // objects and string names.
        r#"Encoding::Converter.asciicompat_encoding(Encoding::UTF_16BE) == Encoding::UTF_8"#,
        r#"Encoding::Converter.asciicompat_encoding(Encoding::UTF_16LE) == Encoding::UTF_8"#,
        r#"Encoding::Converter.asciicompat_encoding("UTF-16LE") == Encoding::UTF_8"#,
        r#"Encoding::Converter.asciicompat_encoding(Encoding::UTF_8)"#,
        r#"Encoding::Converter.asciicompat_encoding("Shift_JIS")"#,
    ]);
}

#[test]
fn converter_search_convpath() {
    // Single-step path for any directly supported pair. The
    // returned array round-trips Encoding objects, which aren't
    // re-parseable Ruby literals — observe its shape via
    // accessors that yield comparable scalars.
    run_tests(&[
        r#"Encoding::Converter.search_convpath("UTF-8", "Shift_JIS").length"#,
        r#"Encoding::Converter.search_convpath("UTF-8", "Shift_JIS")[0].length"#,
        r#"Encoding::Converter.search_convpath("UTF-8", "Shift_JIS")[0][0] == Encoding::UTF_8"#,
        r#"Encoding::Converter.search_convpath("UTF-8", "Shift_JIS")[0][1] == Encoding::Shift_JIS"#,
    ]);
    // UTF-32 is now a supported direct pair (hand-rolled codec).
    run_tests(&[
        r#"Encoding::Converter.search_convpath("UTF-8", "UTF-32BE").length"#,
        r#"Encoding::Converter.search_convpath("UTF-8", "UTF-32BE")[0][1] == Encoding::UTF_32BE"#,
    ]);
}

#[test]
fn converter_streaming_stubs_callable() {
    // The streaming-API stubs (`primitive_errinfo`, `last_error`,
    // `putback`) exist and return non-erroring values so spec setup
    // that touches them doesn't NoMethodError. Their *exact* return
    // values diverge from CRuby (monoruby is single-shot, CRuby
    // tracks mid-stream state), so we only assert callability and
    // shape, not output equality.
    run_test_no_result_check(
        r#"
              ec = Encoding::Converter.new("UTF-8", "Shift_JIS")
              raise unless ec.last_error.nil?
              raise unless ec.putback.is_a?(String)
              info = ec.primitive_errinfo
              raise unless info.is_a?(Array)
              raise unless info.length == 5
              raise unless info[0] == :source_buffer_empty
            "#,
    );
}

#[test]
fn encoding_undefined_conversion_error_metadata() {
    // `Encoding::UndefinedConversionError` exposes parsed
    // source/destination encoding info on instances. monoruby
    // recovers these by pattern-matching its canonical error
    // message; the message text itself diverges from CRuby's, so
    // we assert structurally rather than via `run_test`.
    run_test_no_result_check(
        r#"
              begin
                "日本".encode("US-ASCII")
              rescue Encoding::UndefinedConversionError => e
                raise unless e.respond_to?(:source_encoding_name)
                raise unless e.respond_to?(:destination_encoding_name)
                raise unless e.respond_to?(:source_encoding)
                raise unless e.respond_to?(:destination_encoding)
                raise unless e.respond_to?(:error_char)
                raise unless e.source_encoding_name == "UTF-8"
                raise unless e.destination_encoding_name == "US-ASCII"
                raise unless e.source_encoding == Encoding::UTF_8
                raise unless e.destination_encoding == Encoding::US_ASCII
                raise unless e.error_char == "日"
              end
            "#,
    );
}

#[test]
fn encoding_invalid_byte_sequence_error_metadata() {
    // `Encoding::InvalidByteSequenceError` exposes the parsed
    // source/destination encoding pair and `incomplete_input?`
    // (always `false` in monoruby — the transcoder doesn't
    // distinguish partial-vs-invalid).
    run_test_no_result_check(
        r#"
              begin
                "\xff".force_encoding("UTF-8").encode("Shift_JIS")
              rescue Encoding::InvalidByteSequenceError => e
                raise unless e.respond_to?(:source_encoding_name)
                raise unless e.respond_to?(:destination_encoding_name)
                raise unless e.respond_to?(:source_encoding)
                raise unless e.respond_to?(:destination_encoding)
                raise unless e.respond_to?(:incomplete_input?)
                raise unless e.source_encoding == Encoding::UTF_8
                raise unless e.destination_encoding == Encoding::Shift_JIS
                raise unless e.incomplete_input? == false
              end
            "#,
    );
}

#[test]
fn encoding_compatible_empty_string_adopts_other_encoding() {
    // The PR routes the String/String case through the inner-aware
    // `compatible_encoding` so the empty-side rule for
    // ASCII-incompatible encodings is honoured. Pre-PR, the
    // legacy `Encoding::compatible(SevenBit, SevenBit, ...)` path
    // returned `nil` for any pair whose encodings weren't *both*
    // ASCII-compatible — these cases now agree with CRuby:
    // empty UTF-16LE + non-empty UTF-8 → UTF-8 (non-empty side
    // wins), and the symmetric arrangement.
    run_tests(&[
        r#"Encoding.compatible?("".force_encoding("UTF-16LE"), "abc") == Encoding::UTF_8"#,
        r#"Encoding.compatible?("abc", "".force_encoding("UTF-16LE")) == Encoding::UTF_8"#,
        // Both empty UTF-16LE → UTF-16LE (empty/empty rule).
        r#"Encoding.compatible?("".force_encoding("UTF-16LE"), "".force_encoding("UTF-16LE")) == Encoding::UTF_16LE"#,
        // Two non-empty UTF-16LE strings stay UTF-16LE.
        r#"Encoding.compatible?("abc".force_encoding("UTF-16LE"), "def".force_encoding("UTF-16LE")) == Encoding::UTF_16LE"#,
        // New constant aliases added by the PR — `Encoding::UTF8_MAC`,
        // `Encoding::UTF_8_MAC`, `Encoding::CESU_8` — exist as
        // Encoding instances.
        r#"Encoding::UTF8_MAC.is_a?(Encoding)"#,
        r#"Encoding::UTF_8_MAC.is_a?(Encoding)"#,
        r#"Encoding::CESU_8.is_a?(Encoding)"#,
    ]);
}

#[test]
fn encoding_locale_charmap() {
    // `Encoding.locale_charmap` follows the locale environment, so
    // assert only the properties that hold on every CI host: it is
    // a String, it names an encoding `Encoding.find` knows, and it
    // is the encoding `Encoding.find("locale")` answers with.
    run_test_no_result_check(
        r#"
              raise unless Encoding.locale_charmap.is_a?(String)
              raise unless Encoding.find(Encoding.locale_charmap) == Encoding.find("locale")
              raise unless Encoding.aliases["locale"] == Encoding.find("locale").name
            "#,
    );
}

#[test]
fn encode_replacement_options() {
    run_tests(&[
        // `replace:` alone implies `undef: :replace` ...
        r#""test\u0100".encode(Encoding::Windows_1252, replace: "?")"#,
        // ... but not when `invalid: :replace` was given explicitly.
        r#"begin
                 "test\u0100".encode(Encoding::Windows_1252, invalid: :replace, replace: "")
               rescue => e
                 e.class.to_s
               end"#,
        // ... and it never turns invalid bytes into replacements.
        r#"begin
                 "ab\xFFc".dup.force_encoding("utf-8").encode(Encoding::ISO_8859_1, replace: "!")
               rescue => e
                 e.class.to_s
               end"#,
        // An invalid byte is replaced with the *destination's*
        // replacement, not with U+FFFD (which would then be an
        // undefined conversion).
        r#""ab\xFFc".dup.force_encoding("utf-8").encode(Encoding::ISO_8859_1, invalid: :replace)"#,
        r#""ab\xFFc".dup.force_encoding("utf-8").encode(Encoding::ISO_8859_1, invalid: :replace, replace: "!")"#,
        // Same encoding in and out still scrubs.
        r#""ab\xFFc".dup.force_encoding("utf-8").encode("utf-8", invalid: :replace).bytes"#,
        r#""\u3042?\u3042".encode(Encoding::EUC_JP, undef: :replace).bytes"#,
    ]);
}

#[test]
fn encode_decorators_without_a_destination() {
    run_tests(&[
        // No destination encoding: the options still apply.
        r#"["\r\nfoo", "\rfoo", "\nfoo"].map { |s| s.encode(cr_newline: true) }"#,
        r#"["\r\nfoo", "\rfoo", "\nfoo"].map { |s| s.encode(crlf_newline: true) }"#,
        r#"["\r\nfoo", "\rfoo", "\nfoo"].map { |s| s.encode(universal_newline: true) }"#,
        // The xml decorator writes numeric character references for
        // characters the destination cannot hold, and tags the
        // result with the destination encoding.
        r#""\u00FCrst".encode(Encoding::US_ASCII, xml: :text)"#,
        r#""\u00FCrst".encode(Encoding::US_ASCII, xml: :attr)"#,
        r#""\u00FCrst".encode(Encoding::US_ASCII, xml: :text).encoding.to_s"#,
        r#""& < > \"".encode("UTF-8", xml: :attr)"#,
        r#""& < > \"".encode("UTF-8", xml: :text)"#,
    ]);
}

#[test]
fn encoding_alias_tables_are_consistent() {
    // `Encoding.aliases`, `Encoding.name_list` and `Encoding#names`
    // are all derived from one table, so ruby/spec's
    // self-consistency checks hold by construction.
    run_test_no_result_check(
        r##"
              list = Encoding.name_list
              Encoding.aliases.each do |a, canonical|
                raise "#{a} missing from name_list" unless list.include?(a)
                raise "#{a} does not resolve" unless Encoding.find(a) == Encoding.find(canonical)
                raise "#{a} missing from names" unless Encoding.find(a).names.include?(a)
              end
              raise unless Encoding::ASCII_8BIT.names.first == "ASCII-8BIT"
              raise unless Encoding::ASCII_8BIT.names.include?("BINARY")
              raise unless Encoding.find("LOCALE") == Encoding.find("locale")
              raise unless Encoding.find("EXTERNAL") == Encoding.find("external")
              raise unless Encoding.find("Internal") == Encoding.find("internal")
            "##,
    );
}

#[test]
fn encoding_constants_use_crubys_spellings() {
    // A display name is not a constant name: `Encoding::ISO-8859-1`
    // is unwritable. `set_encoding_const`'s rule turns every name
    // and alias into the constant(s) CRuby registers for it.
    run_test_no_result_check(
        r##"
              pairs = {
                "ISO8859_9" => "ISO-8859-9", "ISO_8859_9" => "ISO-8859-9",
                "ISO8859_1" => "ISO-8859-1",
                "EUCJP" => "EUC-JP", "EUC_JP" => "EUC-JP",
                "SJIS" => "Windows-31J", "SHIFT_JIS" => "Shift_JIS",
                "PCK" => "Windows-31J", "CP932" => "Windows-31J",
                "WINDOWS_1252" => "Windows-1252", "Windows_1252" => "Windows-1252",
                "CP1252" => "Windows-1252",
                "BIG5" => "Big5", "UCS_2BE" => "UTF-16BE", "UCS_4LE" => "UTF-32LE",
                "CP65000" => "UTF-7", "CP878" => "KOI8-R", "EUCCN" => "GB2312",
                "ANSI_X3_4_1968" => "US-ASCII", "ASCII" => "US-ASCII",
                "UTF_8" => "UTF-8", "CP65001" => "UTF-8",
                "EMACS_MULE" => "Emacs-Mule", "Emacs_Mule" => "Emacs-Mule",
              }
              pairs.each do |const, name|
                e = Encoding.const_get(const)
                raise "#{const} => #{e.name}, want #{name}" unless e.name == name
              end
              # No constant may carry a character Ruby cannot write.
              bad = Encoding.constants.map(&:to_s).grep(/[^A-Za-z0-9_]/)
              raise "unwritable constants: #{bad.inspect}" unless bad.empty?
              # A name starting with a digit contributes no constant.
              raise unless Encoding.constants.map(&:to_s).none? { |c| c =~ /\A[0-9]/ }
            "##,
    );
}

#[test]
fn converter_error_carries_its_attributes() {
    // The object a Converter raises is the one `#last_error`
    // returns, so every accessor is populated — including the
    // *stage* encodings of a multi-step conversion path.
    run_tests(&[
        r##"
              ec = Encoding::Converter.new("utf-8", "iso-8859-1")
              begin
                ec.convert("\xf1abcd")
              rescue Encoding::InvalidByteSequenceError => e
                [e.error_bytes, e.error_bytes.encoding.to_s,
                 e.readagain_bytes, e.readagain_bytes.encoding.to_s,
                 e.incomplete_input?,
                 e.source_encoding.to_s, e.destination_encoding.to_s,
                 e.source_encoding_name, e.destination_encoding_name]
              end
            "##,
        // EUC-JP → ISO-8859-1 goes through the UTF-8 pivot, so the
        // decode error reports EUC-JP → UTF-8, and the malformed
        // run splits into the pending lead byte and the byte that
        // disproved it.
        r##"
              ec = Encoding::Converter.new("EUC-JP", "ISO-8859-1")
              begin
                ec.convert("abc\xA1\xFFdef")
              rescue Encoding::InvalidByteSequenceError => e
                [e.error_bytes, e.readagain_bytes,
                 e.source_encoding.to_s, e.destination_encoding.to_s]
              end
            "##,
        r##"
              ec = Encoding::Converter.new("utf-8", "ascii")
              begin
                ec.convert("\u{8765}")
              rescue Encoding::UndefinedConversionError => e
                [e.error_char, e.error_char.encoding.to_s,
                 e.source_encoding.to_s, e.destination_encoding.to_s,
                 e.source_encoding_name, e.destination_encoding_name]
              end
            "##,
        r##"
              ec = Encoding::Converter.new("ISO-8859-1", "EUC-JP")
              begin
                ec.convert("\xA0")
              rescue Encoding::UndefinedConversionError => e
                [e.error_char.bytes, e.source_encoding.to_s, e.destination_encoding.to_s]
              end
            "##,
        // A converter left holding an incomplete tail raises at
        // `#finish`, with the same attributes.
        r##"
              ec = Encoding::Converter.new("utf-8", "iso-8859-1")
              ec.convert("ab\xE3")
              begin
                ec.finish
              rescue Encoding::InvalidByteSequenceError => e
                [e.error_bytes, e.readagain_bytes, e.incomplete_input?,
                 e.source_encoding.to_s]
              end
            "##,
    ]);
}

#[test]
fn a_slice_without_a_high_byte_is_ascii_only() {
    // The parent being Valid does not make an all-ASCII slice of
    // it non-ASCII: `"abc日本xyz"[1]` is `"b"`, and `"b"` is
    // compatible with anything.
    crate::tests::run_test_once(
        r##"
            s = "abc日本xyz"; t = "\xff abc".b; l = "caf\xE9 abc".force_encoding("ISO-8859-1")
            u16 = "a".encode("UTF-16LE")
            [s[1].ascii_only?, s[1,2].ascii_only?, s[-2..].ascii_only?, s.scan(/./).map(&:ascii_only?),
             s.partition("b").map(&:ascii_only?), s.byteslice(1,2).ascii_only?, s[3].ascii_only?, s[3..].ascii_only?,
             t[1..].ascii_only?, t[0].ascii_only?, l[4..].ascii_only?, l[0,4].ascii_only?,
             (s[1] + "\xff".b).encoding.to_s, s[1].encoding.to_s, s.split("日").map(&:ascii_only?),
             s.chars.map(&:ascii_only?), "abc".force_encoding("UTF-7")[1].ascii_only?, u16[0].ascii_only?]
            "##,
    );
}

#[test]
fn an_encoding_name_is_one_the_name_list_lists() {
    // Case does not count; separators and everything else do, so
    // "utf8" and "UTF_8" are unknown where "eucJP" and "utf-8" are
    // aliases — through `Encoding.find`, `force_encoding`,
    // `String.new`, `encode` and `Encoding::Converter` alike.
    crate::tests::run_test_once(
        r##"
            names = %w[utf8 UTF_8 utf-8 Utf-8 latin1 koi8r iso2022jp ASCII8BIT ascii-8bit shift-jis SHIFT_JIS
                       eucjp EUC_JP cp932 SJIS BINARY external ISO8859_1 ISO_8859_1 iso8859-1 646 UTF8-MAC
                       UTF-8-MAC UTF_8_MAC utf_16le UTF16LE euc-jp-ms EUCJP_MS macjapan sjis-docomo SJIS_DOCOMO
                       UTF.8 Big5-UAO gb12345]
            r = names.map { |n| (Encoding.find(n).name rescue [$!.class, $!.message]) }
            r << names.map { |n| ("x".dup.force_encoding(n).encoding.name rescue [$!.class, $!.message]) }
            r << (String.new(encoding: "utf8") rescue [$!.class, $!.message])
            r << ("x".encode("utf8") rescue [$!.class, $!.message])
            r << ("x".encode("utf-8", "utf8") rescue [$!.class, $!.message])
            r << ("x".encode("utf8", Encoding::EUC_JP) rescue [$!.class, $!.message])
            r << ("x".encode("") rescue [$!.class, $!.message])
            r << (Encoding::Converter.new("utf8", "UTF-8") rescue [$!.class, $!.message])
            r << (Encoding::Converter.new("UTF-8", "utf8") rescue [$!.class, $!.message])
            r << (Encoding::Converter.search_convpath("utf8", "UTF-8") rescue [$!.class, $!.message])
            r << (Encoding.default_internal = "utf8") rescue r << [$!.class, $!.message]
            r << (File.open("/dev/null", "r:utf8") { |f| f.external_encoding.name } rescue [$!.class, $!.message])
            r << (Encoding.find(" utf-8") rescue [$!.class, $!.message])
            r << (Encoding.find("") rescue [$!.class, $!.message])
            r << ("x".encode("a\0b") rescue [$!.class, $!.message])
            r << (Encoding::Converter.new("UTF-8", "a\0b") rescue [$!.class, $!.message])
            r << (String.new(encoding: "a\0b") rescue [$!.class, $!.message])
            r
            "##,
    );
}

#[test]
fn an_encoding_is_a_frozen_singleton() {
    crate::tests::run_test_once(
        r##"
            e = Encoding::UTF_8
            r = [e.frozen?, e.name.frozen?, e.to_s.frozen?, e.name.encoding.to_s, e.names.frozen?,
                 e.names.map(&:frozen?).uniq, e.names.map { |n| n.encoding.to_s }.uniq,
                 Encoding.name_list.frozen?, Encoding.name_list.map(&:frozen?).uniq,
                 Encoding.name_list.map { |n| n.encoding.to_s }.uniq,
                 Encoding.aliases.frozen?, Encoding.aliases.keys.map(&:frozen?).uniq,
                 Encoding.aliases.values.map(&:frozen?).uniq, Encoding.list.map(&:frozen?).uniq]
            r << (Encoding.new rescue [$!.class, $!.message])
            r << (Encoding.allocate rescue [$!.class, $!.message])
            r << (e.dup rescue [$!.class, $!.message])
            r << (e.clone rescue [$!.class, $!.message])
            r << (e.clone(freeze: false) rescue [$!.class, $!.message])
            r << (e.instance_variable_set(:@x, 1) rescue [$!.class, $!.message])
            r << e.instance_variables << e.instance_variable_get(:@name)
            r << Encoding.respond_to?(:new) << Encoding.respond_to?(:allocate)
            r << [Encoding::UNICODE_VERSION.size, Encoding::UNICODE_VERSION.frozen?, Encoding::UNICODE_VERSION.encoding.to_s]
            r << Encoding.instance_methods(false).sort << Encoding.singleton_methods.sort
            # A singleton class does not stop the object being an Encoding.
            r << e.singleton_class.class << Encoding.find("utf-8").equal?(e) << "x".force_encoding(e).encoding.equal?(e)
            r << Encoding.compatible?(e, Encoding::US_ASCII).equal?(e)
            r
            "##,
    );
}

#[test]
fn an_encoding_marshals_by_name() {
    crate::tests::run_test_once(
        r##"
            e = Encoding::UTF_8
            r = [e._dump(-1), e._dump(-1).encoding.to_s, e._dump(-1).frozen?, e._dump, Encoding._load("UTF-8"), Encoding._load(3)]
            r << (e._dump(1, 2) rescue [$!.class, $!.message])
            r << Marshal.dump(e).bytes
            r << Marshal.load(Marshal.dump(e)).equal?(e)
            r << Marshal.load(Marshal.dump([e, Encoding::BINARY, Encoding::ISO_2022_JP, Encoding::Windows_31J])).map(&:name)
            r << Marshal.load(Marshal.dump({e => "x"})).map { |k, v| [k.name, v] }
            r << (Marshal.load("\x04\x08Iu:\x0dEncoding\x09nope\x06:\x06EF") rescue [$!.class, $!.message])
            r << Marshal.load("\x04\x08u:\x0dEncoding\x0aUTF-8").name
            r << Marshal.load("\x04\x08Iu:\x0dEncoding\x0aeucjp\x06:\x06ET").name
            r
            "##,
    );
}

#[test]
fn two_encodings_are_compatible_the_way_enc_compatible_latter_says() {
    // With no strings to look into: both ASCII-compatible (no
    // dummy is), then US-ASCII on either side yields the other.
    crate::tests::run_test_once(
        r##"
            [[Encoding::US_ASCII, Encoding::BINARY], [Encoding::US_ASCII, Encoding::UTF_8],
             [Encoding::UTF_16LE, Encoding::US_ASCII], [Encoding::UTF_8, Encoding::US_ASCII],
             [Encoding::EUC_JP, Encoding::Shift_JIS], [Encoding::UTF_7, Encoding::UTF_7],
             [Encoding::UTF_7, Encoding::US_ASCII], [Encoding::ISO_2022_JP, Encoding::US_ASCII],
             [Encoding::BINARY, Encoding::US_ASCII], [Encoding::UTF_8, Encoding::UTF_16LE]].map { |a, b| Encoding.compatible?(a, b)&.to_s }
            "##,
    );
}

#[test]
fn encoding_compatible_regexp_string_is_asymmetric() {
    // CRuby's `enc_compatible_latter` swaps the two *values* but
    // leaves the encodings bound to the original operands, so the
    // answer depends on which side the Regexp is.
    run_tests(&[
        r#"
              r = Regexp.new("\xa4\xa2".dup.force_encoding("euc-jp"))
              Encoding.compatible?(r, "hello".dup.force_encoding("utf-8")).name
            "#,
        r#"
              r = Regexp.new("\xa4\xa2".dup.force_encoding("euc-jp"))
              Encoding.compatible?("hello".dup.force_encoding("utf-8"), r).name
            "#,
        r#"
              r = Regexp.new("\xa4\xa2".dup.force_encoding("euc-jp"))
              Encoding.compatible?(r, "hello".dup.force_encoding("euc-jp")).name
            "#,
        r#"Encoding.compatible?(/abc/, "abc".dup.force_encoding("us-ascii")).name"#,
    ]);
}

#[test]
fn primitive_convert_group_1() {
    run_tests(&[
        // ASCII round-trip through the all-ASCII fast path: returns
        // `:finished`, clears `src`, writes the converted bytes to `dst`,
        // and tags `dst` with the destination encoding.
        r#"
              ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
              src = "hello"
              dst = ""
              [ec.primitive_convert(src, dst), src, dst, dst.encoding == Encoding::ISO_8859_1]
            "#,
        // `primitive_convert(nil, "")` is a no-op that returns `:finished`.
        r#"
              ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
              ec.primitive_convert(nil, "")
            "#,
        r#"
              ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
              ec.primitive_convert("", "")
            "#,
    ]);
}

#[test]
fn primitive_convert_frozen_dst_raises() {
    run_test_error(
        r#"
              ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
              ec.primitive_convert("", "".freeze)
            "#,
    );
}

#[test]
fn primitive_convert_dst_offset_group() {
    run_tests(&[
        // Default `dst_offset` (omitted or nil) is "end of dst" so the
        // converter appends rather than overwrites.
        r#"
              ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
              dst = "aa"
              ec.primitive_convert("bc", dst)
              dst
            "#,
        r#"
              ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
              dst = "aa"
              ec.primitive_convert("bc", dst, nil)
              dst
            "#,
        // An explicit `dst_offset` truncates `dst` to that prefix and
        // appends the converted bytes there.
        r#"
              ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
              dst = "abc"
              ec.primitive_convert("XY", dst, 1)
              dst
            "#,
        r#"
              ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
              dst = "abc"
              ec.primitive_convert("XY", dst, 0)
              dst
            "#,
        // Non-Integer `dst_offset` is coerced via `to_int`.
        r#"
              klass = Class.new do
                def initialize(n); @n = n; end
                def to_int; @n; end
              end
              ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
              dst = "   "
              result = ec.primitive_convert("abc", dst, klass.new(2))
              [result, dst]
            "#,
    ]);
}

#[test]
fn primitive_convert_dst_offset_out_of_range_raises() {
    // `dst_offset > dst.bytesize` raises ArgumentError.
    run_test_error(
        r#"
              ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
              ec.primitive_convert("", "am", 3)
            "#,
    );
    // Offsets within range (0..bytesize) succeed.
    run_test(
        r#"
              ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
              ec.primitive_convert("", "am", 0)
              ec.primitive_convert("", "am", 1)
              ec.primitive_convert("", "am", 2)
            "#,
    );
}

#[test]
fn primitive_convert_group_2() {
    run_tests(&[
        // `dst_bytesize` caps how many bytes can be written and yields
        // `:destination_buffer_full` when the source needs more room.
        r#"
              ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
              dst = ""
              result = ec.primitive_convert("glark", dst, nil, 1)
              [result, dst.bytesize, dst]
            "#,
        // Non-Integer `dst_bytesize` is coerced via `to_int`.
        r#"
              klass = Class.new do
                def initialize(n); @n = n; end
                def to_int; @n; end
              end
              ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
              dst = "   "
              result = ec.primitive_convert("abc", dst, 0, klass.new(2))
              [result, dst]
            "#,
        // Nil `dst_bytesize` means unlimited; the full source is written.
        r#"
              ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
              dst = ""
              ec.primitive_convert("glark", dst, nil, nil)
              dst.bytesize
            "#,
        // The cross-call pending buffer carries unwritten source bytes
        // forward when `dst_bytesize` caps output. The progression
        // matches the spec's "uses the destination byte offset" test:
        // dst stays "aa", then becomes "aab", then "aabbb".
        r#"
              ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
              dest = "aa"
              s1 = ec.primitive_convert("b", dest, nil, 0); after1 = dest.dup
              s2 = ec.primitive_convert("b", dest, nil, 1); after2 = dest.dup
              s3 = ec.primitive_convert("b", dest, nil, 2); after3 = dest.dup
              [s1, after1, s2, after2, s3, after3]
            "#,
        // A character unrepresentable in the destination yields
        // `:undefined_conversion` and bytes after the offending
        // codepoint stay in `src`.
        r#"
              ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
              s = "\u{9878}abcd"
              dst = ""
              result = ec.primitive_convert(s, dst)
              [result, s]
            "#,
        // Even when the call returns `:undefined_conversion`, dst is
        // re-tagged with the destination encoding (CRuby contract).
        r#"
              ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
              dst = "".force_encoding("UTF-8")
              ec.primitive_convert("\u{9878}", dst)
              dst.encoding == Encoding::ISO_8859_1
            "#,
        // Stray UTF-8 continuation bytes trigger
        // `:invalid_byte_sequence` and the bytes after the malformed
        // run stay in `src`.
        r#"
              ec = Encoding::Converter.new(Encoding::UTF_8, Encoding::UTF_8_MAC)
              s = "\xC3\xA1\x80\x80\xC3\xA1".force_encoding("UTF-8")
              dest = "".force_encoding("UTF-8")
              result = ec.primitive_convert(s, dest)
              [result, s.bytes]
            "#,
        // Repeated calls peel one malformed byte off the front each
        // call until `src` is empty.
        r#"
              ec = Encoding::Converter.new(Encoding::UTF_8, Encoding::UTF_8_MAC)
              s = "\x80\x80\x80"
              dest = "".force_encoding(Encoding::UTF_8_MAC)
              ec.primitive_convert(s, dest); a = s.bytes
              ec.primitive_convert(s, dest); b = s.bytes
              ec.primitive_convert(s, dest); c = s.bytes
              [a, b, c]
            "#,
        // EUC-JP `\xa4` is an incomplete lead byte; with
        // `partial_input: true` the call returns `:source_buffer_empty`
        // (the decoder is willing to wait for more input).
        r#"
              ec = Encoding::Converter.new("EUC-JP", "ISO-8859-1")
              s = "\xa4"
              result = ec.primitive_convert(s, "", nil, nil, partial_input: true)
              [result, s]
            "#,
        // Same lead byte without `partial_input` yields
        // `:incomplete_input` (the decoder was told this is the
        // final input).
        r#"
              ec = Encoding::Converter.new("EUC-JP", "ISO-8859-1")
              s = "\xa4"
              result = ec.primitive_convert(s, "", nil, nil, partial_input: false)
              [result, s]
            "#,
        // `after_output:` is recognised (read off the opts hash) and
        // does not raise even though monoruby doesn't suspend on it.
        r#"
              ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
              ec.primitive_convert("", "", nil, nil, after_output: true)
            "#,
        // `:destination_buffer_full` clears `src` (the leftover goes
        // into the converter's pending buffer, not the user's `src`).
        r#"
              ec = Encoding::Converter.new("UTF-8", "ISO-2022-JP")
              s = "\u{9999}"
              destination_bytesize = s.bytesize - 1
              result = ec.primitive_convert(s, "", 0, destination_bytesize)
              [result, s]
            "#,
    ]);
}

#[test]
fn primitive_errinfo_reflects_last_primitive_convert() {
    // CRuby's `primitive_errinfo` for a non-error result
    // (`:source_buffer_empty` / `:finished` /
    // `:destination_buffer_full`) is `[state, nil, nil, nil,
    // nil]` — only the state symbol; the four trailing fields
    // are nil. (Verified byte-exact vs `LANG=C.UTF-8 ruby`.)
    run_test_no_result_check(
        r#"
              ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
              ec.primitive_convert("hello", "")
              info = ec.primitive_errinfo
              raise unless info == [:finished, nil, nil, nil, nil]
            "#,
    );
}

/// The converter's buffers across calls (#1424): the caller's
/// source keeps its own tag when what is left of it is written
/// back; the read-again bytes of an `:invalid_byte_sequence` are
/// the head of the next call's input (unless `#putback` took
/// them); a non-partial `:incomplete_input` has reported its bytes
/// and holds nothing for the next `#convert`; and `#finish`
/// records `:finished` rather than the error a previous call
/// already consumed.
#[test]
fn converter_buffers_across_calls() {
    run_test_once(
        r##"
            t = ->(&b) { begin; b.call; rescue => e; [e.class, e.message]; end }
            res = []
            ec = Encoding::Converter.new(Encoding::UTF_8, Encoding::UTF_8_MAC)
            s = "\x80\x80\x80".b
            dest = "".b.force_encoding(Encoding::UTF_8_MAC)
            res << ec.primitive_convert(s, dest) << s.encoding.to_s << s.bytes << (s == "\x80\x80".b)
            res << ec.primitive_convert(s, dest) << s.bytes
            res << ec.primitive_convert(s, dest) << s.bytes << dest.bytes
            ec = Encoding::Converter.new("utf-8", "iso-8859-1")
            s = "\xf1abcd".b
            d = "".b
            res << ec.primitive_convert(s, d) << s.encoding.to_s << s << ec.primitive_errinfo
            res << ec.primitive_convert(s, d) << s << d
            ec = Encoding::Converter.new("utf-8", "iso-8859-1")
            res << t.() { ec.convert("\xf1abcd") } << ec.putback << t.() { ec.convert("") } << t.() { ec.finish }
            ec = Encoding::Converter.new("utf-8", "iso-8859-1")
            res << t.() { ec.convert("\xf1abcd") } << t.() { ec.finish }
            ec = Encoding::Converter.new("EUC-JP", "ISO-8859-1")
            res << ec.primitive_convert(+"\xA1", +'') << ec.primitive_errinfo
            res << t.() { ec.convert("\xA1") } << ec.primitive_errinfo
            res << t.() { ec.finish } << ec.primitive_errinfo
            ec = Encoding::Converter.new("EUC-JP", "ISO-8859-1")
            res << t.() { ec.convert("\xA1") } << t.() { ec.convert("\xA1") } << t.() { ec.finish } << ec.primitive_errinfo
            ec = Encoding::Converter.new("EUC-JP", "ISO-8859-1")
            res << t.() { ec.primitive_convert(+"\xA1\xA1", +'') } << t.() { ec.finish } << ec.primitive_errinfo
            ec = Encoding::Converter.new("EUC-JP", "UTF-8")
            res << ec.primitive_convert(+"\xA1", +'', nil, nil, partial_input: true) << ec.primitive_convert(+"\xA1", +'') << t.() { ec.finish }
            res
            "##,
    );
}

// ----- E1: Encoding.compatible? matrix -----

#[test]
fn compatible_group_1() {
    run_tests(&[
        // Two strings same encoding → that encoding.
        r#"Encoding.compatible?("abc", "def").to_s"#,
        // ASCII-only UTF-8 vs ASCII-only US-ASCII → US-ASCII (right's
        // when right has US-ASCII, both 7-bit).
        r#"
              a = "abc".encode("us-ascii")
              b = "def".encode("us-ascii")
              Encoding.compatible?(a, b).to_s
            "#,
        // UTF-8 7-bit + Shift_JIS 7-bit → first wins (UTF-8).
        r#"
              a = "abc".dup.force_encoding("UTF-8")
              b = "def".dup.force_encoding("Shift_JIS")
              Encoding.compatible?(a, b).to_s
            "#,
        // Both empty: left wins unconditionally.
        r#"
              a = "".dup.force_encoding("UTF-8")
              b = "".dup.force_encoding("US-ASCII")
              Encoding.compatible?(a, b).to_s
            "#,
        r#"
              a = "".dup.force_encoding("UTF-16BE")
              b = "".dup.force_encoding("US-ASCII")
              Encoding.compatible?(a, b).to_s
            "#,
        // One empty, other 7-bit ASCII: left wins.
        r#"
              a = "".dup.force_encoding("UTF-8")
              b = "abc".dup.force_encoding("US-ASCII")
              Encoding.compatible?(a, b).to_s
            "#,
        // Empty + non-ASCII content: non-empty side's encoding wins.
        r#"
              a = "".dup.force_encoding("UTF-8")
              b = "café"
              Encoding.compatible?(a, b).to_s
            "#,
        // Encoding × Encoding pair: same encoding round-trips.
        r#"Encoding.compatible?(Encoding::UTF_8, Encoding::UTF_8).to_s"#,
        // Encoding × Encoding: second is US-ASCII → first wins.
        r#"Encoding.compatible?(Encoding::UTF_8, Encoding::US_ASCII).to_s"#,
        // Encoding × Encoding: two distinct non-US-ASCII → nil.
        r#"Encoding.compatible?(Encoding::UTF_8, Encoding::EUC_JP).inspect"#,
        // Non-encoding-aware values yield nil per spec.
        r#"Encoding.compatible?(Object.new, "abc").inspect"#,
        r#"Encoding.compatible?(nil, nil).inspect"#,
        r#"Encoding.compatible?("abc", Object.new).inspect"#,
        r#"Encoding.compatible?(:sym, Object.new).inspect"#,
        // Symbol pairs work like Strings of the symbol's name.
        r#"Encoding.compatible?(:abc, :def).to_s"#,
        // Regexp pairs use the declared encoding of the source.
        r#"Encoding.compatible?(/abc/, /def/).to_s"#,
        r#"Encoding.compatible?("abc", /def/).to_s"#,
    ]);
}

#[test]
fn other_dummy_encodings_name_preserved() {
    // UTF-7 / CP50220 / CP50221: name-preserved, ASCII-
    // incompatible — `#inspect` escapes every byte, symbols are
    // quoted, and the encoding round-trips through force_encoding.
    run_tests(&[
        r#""abcd".dup.force_encoding("UTF-7").encoding.name"#,
        r#""abcd".dup.force_encoding("UTF-7").inspect"#,
        r#""abcd".dup.force_encoding("CP50220").inspect"#,
        r#""abcd".dup.force_encoding("CP50221").encoding.name"#,
        r#""a\"b".dup.force_encoding("UTF-7").inspect"#,
        r#"Encoding.find("UTF-7").name"#,
        r#"Encoding.find("CP50220").name"#,
        r#""abc".dup.force_encoding("UTF-7").to_sym.inspect"#,
        r#""abc".dup.force_encoding("UTF-7").to_sym.encoding.name"#,
        // ascii_compatible? false => Encoding.compatible? rules
        r#"Encoding.compatible?(Encoding::UTF_7, Encoding::UTF_7) == Encoding::UTF_7"#,
        r#"Encoding.compatible?("x".dup.force_encoding("UTF-7"), "y").inspect"#,
        // Emacs-Mule / CESU-8 stay ASCII-compatible (unchanged)
        r#""abcd".dup.force_encoding("Emacs-Mule").inspect"#,
        r#""abcd".dup.force_encoding("CESU-8").inspect"#,
    ]);
}

#[test]
fn dummy_encoding_classification() {
    run_tests(&[
        // CRuby dummy set: dummy => not ASCII-compatible; the
        // ASCII-only-content `to_sym` is byte-escaped + quoted.
        r#"Encoding.list.select(&:dummy?).all? { |e| !e.ascii_compatible? }"#,
        r#"Encoding.list.select(&:dummy?).map { |e|
                 "abcd".dup.force_encoding(e).to_sym.inspect
               }.uniq"#,
        // Emacs-Mule / CESU-8 / stateless-ISO-2022-JP are NOT dummy
        // and ARE ASCII-compatible (CRuby).
        r#"[Encoding::CESU_8.dummy?, Encoding::Emacs_Mule.dummy?,
                Encoding::STATELESS_ISO_2022_JP.dummy?]"#,
        r#"[Encoding::CESU_8.ascii_compatible?,
                Encoding::Emacs_Mule.ascii_compatible?,
                Encoding::STATELESS_ISO_2022_JP.ascii_compatible?]"#,
        r#""abcd".dup.force_encoding("Emacs-Mule").to_sym.inspect"#,
        r#""abcd".dup.force_encoding("CESU-8").to_sym.inspect"#,
        // bare UTF-16/UTF-32 are dummy (distinct from the LE codecs)
        r#"[Encoding::UTF_16.dummy?, Encoding::UTF_16LE.dummy?]"#,
        r#""abcd".dup.force_encoding("UTF-16").to_sym.inspect"#,
        r#""abcd".dup.force_encoding("UTF-32").to_sym.inspect"#,
        r#"Encoding.find("UTF-16").name"#,
        r#""x".encode("UTF-16LE").bytes.size"#,
    ]);
}

#[test]
fn windows31j_user_defined_area_round_trips() {
    // Rows `F0`..`F9` are Windows-31J's user-defined area, mapped
    // to the Unicode private-use area. `encoding_rs` decodes them
    // and refuses to encode them back, so all 1880 cells were a
    // one-way trip; the mapping is arithmetic, and this walks
    // every cell of it (#1462).
    run_test_once(
        r#"
              cells = []
              (0xF0..0xF9).each do |hi|
                ((0x40..0x7E).to_a + (0x80..0xFC).to_a).each { |lo| cells << [hi, lo] }
              end
              bad = cells.reject do |hi, lo|
                b = [hi, lo].pack("C*").dup.force_encoding("Windows-31J")
                b.encode("UTF-8").encode("Windows-31J").bytes == [hi, lo]
              end
              [
                [cells.size, bad.size,
                 cells.map { |hi, lo| [hi, lo].pack("C*").dup.force_encoding("Windows-31J").encode("UTF-8").ord }.minmax],
                # The edges of the area, and the character just past it.
                [0xE000, 0xE757, 0xE758, 0xDFFF].map { |cp|
                  ([cp].pack("U").encode("Windows-31J").bytes rescue $!.class.name.sub("Encoding::", "")) },
                # Plain Shift_JIS has nothing in those rows, either way.
                [0xE000, 0xE757].map { |cp|
                  ([cp].pack("U").encode("Shift_JIS").bytes rescue $!.class.name.sub("Encoding::", "")) },
                # A mixed string takes the per-character walk; an
                # ordinary one still takes the whole-buffer fast path.
                ["あ\u{E000}い\u{E757}う".encode("Windows-31J").bytes,
                 "あ\u{E000}い".encode("Windows-31J").encode("UTF-8") == "あ\u{E000}い",
                 "あいう".encode("Windows-31J").bytes],
                # Rows `FA`..`FC` are the NEC-selected IBM extensions,
                # not this area, and were already written.
                [0x2170, 0x9ED1].map { |cp| [cp].pack("U").encode("Windows-31J").bytes },
              ]
            "#,
    );
}

#[test]
fn mac_family_tables_match_cruby() {
    // The eight Mac OS script encodings CRuby ships a converter
    // for, pinned cell by cell: each table was read off CRuby byte
    // by byte, and this digest changes if any one of the 128 cells
    // moves (#1471).
    run_test_once(
        r#"
              digest = lambda do |cps|
                cps.each_with_index.reduce(0) { |a, (c, i)| (a * 131 + (c + 2) * (i + 1)) % 1_000_000_007 }
              end
              %w[macRoman macCyrillic macCroatian macGreek macIceland macRomania macTurkish macUkraine].map do |n|
                cps = (0x80..0xff).map { |b| ([b].pack("C").force_encoding(n).encode("UTF-8").ord rescue -1) }
                [n, digest.call(cps)]
              end
            "#,
    );
    // The readable half of the same pin: é and ß are in every one
    // of them, Ω only in macGreek, and the Apple-logo cell
    // (`0xF0`, `0xD8` in macCroatian) is assigned no character at
    // all — an undefined conversion, not an invalid byte.
    run_test_once(
        r#"
              [
                %w[é Ω ß].map { |c| %w[macRoman macGreek macTurkish macCroatian].map { |n| (c.encode(n).bytes rescue $!.class.name.sub("Encoding::", "")) } },
                %w[macRoman macGreek macTurkish macCroatian macIceland macRomania].map { |n| (["\xf0".b.force_encoding(n).encode("UTF-8").bytes] rescue $!.class.name.sub("Encoding::", "")) },
                (["\xd8".b.force_encoding("macCroatian").encode("UTF-8").bytes] rescue $!.class.name.sub("Encoding::", "")),
              ]
            "#,
    );
}

#[test]
fn mac_family_and_cp949_keep_their_own_names() {
    // Each of these used to answer some other encoding's name:
    // `CP949` was stored as `EUC-KR`, `MacJapanese` as
    // `Windows-31J`, and the rest of the Mac family as
    // `ASCII-8BIT`. CRuby spells the family with a lowercase
    // `mac`, `MacJapanese` excepted (#1471).
    run_test_once(
        r#"
              names = %w[macRoman macCyrillic macCentEuro macCroatian macGreek macIceland
                         macRomania macThai macTurkish macUkraine MacJapanese CP949]
              [
                names.map { |n| e = Encoding.find(n); [e.name, e.names, e.dummy?, e.ascii_compatible?] },
                names.map { |n| "ab".encode(n).encoding.name },
                [Encoding::MacRoman.name, Encoding::MacCentEuro.name, Encoding::MacJapanese.name],
                [Encoding::CP949 == Encoding::EUC_KR, Encoding::CP949.name, Encoding::EUC_KR.name],
                (begin; "ab".dup.force_encoding("UHC"); rescue => e; e.class.name; end),
              ]
            "#,
    );
}

#[test]
fn encodings_with_no_converter_refuse_to_convert() {
    // CRuby ships no converter for `macCentEuro`, `macThai` or
    // `MacJapanese`, so they carry 7-bit text and nothing else —
    // and none at all for UTF-7, which refuses even `"ab"` where
    // every other dummy encoding copies it through (#1471).
    run_test_once(
        r#"
              names = %w[macCentEuro macThai MacJapanese UTF-7]
              [
                names.map { |n| ("ab".encode(n).bytes rescue $!.class.name.sub("Encoding::", "")) },
                names.map { |n| ("あ".encode(n).bytes rescue $!.class.name.sub("Encoding::", "")) },
                names.map { |n| (Encoding::Converter.new("UTF-8", n) && "ok" rescue $!.class.name.sub("Encoding::", "")) },
                ("ab".dup.force_encoding("UTF-7").encode("UTF-8") rescue $!.class.name.sub("Encoding::", "")),
              ]
            "#,
    );
}

#[test]
fn code_pages_answer_to_both_their_names() {
    // CRuby names each DOS code page twice, `IBMnnn` and `CPnnn`,
    // and monoruby had only the constant spellings — the names
    // were missing from `Encoding.aliases`, `#names` and
    // `name_list`, and `Encoding.find("CP437")` did not resolve.
    // Code page 850 is the one the family names the other way
    // round: `CP850` is canonical there, `IBM850` the alias
    // (#1520).
    run_test_once(
        r#"
              names = %w[CP437 CP737 CP775 CP850 IBM850 CP857 CP860 CP861 CP862 CP863
                         CP864 CP865 CP866 CP869 Big5-HKSCS:2008 UTF-8-MAC UTF-8-HFS]
              [
                names.map { |n| [n, Encoding.find(n).name] },
                names.map { |n| "ab".dup.force_encoding(n).encoding.name },
                [Encoding::CP850.name, Encoding::IBM850.name,
                 Encoding::CP850.equal?(Encoding::IBM850),
                 Encoding::CP437.equal?(Encoding::IBM437)],
                [Encoding::IBM437.names, Encoding::CP850.names,
                 Encoding.find("Big5-HKSCS").names, Encoding.find("UTF8-MAC").names],
                # `eucJP-ms` has two names, not three.
                Encoding.find("eucJP-ms").names,
              ]
            "#,
    );
}

#[test]
fn internal_names_an_encoding_only_once_it_is_set() {
    // `"internal"` follows `Encoding.default_internal`, which is
    // unset by default — so unlike `locale` / `external` /
    // `filesystem` it usually names no encoding at all, and is in
    // `name_list` without being in any encoding's `#names`
    // (#1520).
    run_test_once(
        r#"
              before = [Encoding.name_list.include?("internal"),
                        Encoding.find("internal"),
                        Encoding::UTF_8.names.include?("internal")]
              Encoding.default_internal = Encoding::EUC_JP
              after = [Encoding.find("internal").name,
                       Encoding.find("EUC-JP").names.include?("internal"),
                       Encoding::UTF_8.names.include?("internal")]
              Encoding.default_internal = nil
              [before, after, Encoding.find("internal")]
            "#,
    );
}

#[test]
fn encoding_list_completeness() {
    run_tests(&[
        // `Encoding.list` is a non-trivial Array of Encoding
        // instances, each listed once.
        r#"Encoding.list.class.name"#,
        r#"Encoding.list.all? { |e| e.is_a?(Encoding) }"#,
        r#"Encoding.list.map(&:name) == Encoding.list.map(&:name).uniq"#,
        r#"Encoding.list.include?(Encoding::UTF_8)"#,
        r#"Encoding.list.include?(Encoding::CESU_8)"#,
        r#"Encoding.list.include?(Encoding.default_external)"#,
        // Dummy / non-ASCII-compatible selections are non-empty.
        r#"Encoding.list.any?(&:dummy?)"#,
        r#"Encoding.list.reject(&:ascii_compatible?).any?"#,
        // `Encoding.find(e.name)` round-trips for every encoding.
        r#"Encoding.list.all? { |e| Encoding.find(e.name).equal?(e) }"#,
        r#"Encoding.find("Big5-HKSCS").name"#,
        r#"Encoding.find("UTF-8-MAC").equal?(Encoding::UTF8_MAC)"#,
        r#"Encoding::UTF_8_MAC.equal?(Encoding::UTF8_MAC)"#,
        // `name_list` is a superset of every listed encoding name.
        r#"Encoding.list.all? { |e| Encoding.name_list.include?(e.name) }"#,
    ]);
}

/// Emacs-Mule has no codec, but it does have a shape, and CRuby
/// reports a byte that does not fit it as broken — which is what
/// gives `#scrub` and `#encode(invalid: :replace)` something to
/// replace (#1424).
#[test]
fn emacs_mule_validity() {
    let mut v: Vec<String> = vec![];
    for seq in [
        // The lead byte fixes the width and the range its second
        // byte must fall in.
        "0x80",                   // leads nothing
        "0x81, 0xA0",             // 2 bytes
        "0x81, 0x20",             // …with a second byte that is not one
        "0x81",                   // …truncated
        "0x90, 0xA0, 0xA0",       // 3 bytes
        "0x90, 0xA0",             // …truncated: one subpart, not two
        "0x90, 0xA0, 0x20, 0xA0", // …and the 0x20 survives
        "0x9A, 0xE0, 0xA0",       // a private charset
        "0x9A, 0xA0, 0xA0",       // …whose id is out of range
        "0x9C, 0xF0, 0xA0, 0xA0", // 4 bytes
        "0x9C, 0xFF, 0xA0, 0xA0",
        "0x9D, 0xF5, 0xA0, 0xA0",
        "0x9D, 0xF0, 0xA0, 0xA0", // 0x9C's range, not 0x9D's
        "0x9E, 0xA0",             // leads nothing either
        "0x61, 0xFF, 0x62",
        "0x61, 0x90, 0xA0, 0xA0, 0x62",
    ] {
        let build = format!(r#"s = [{seq}].pack("C*").force_encoding("Emacs-Mule")"#);
        for read in [
            // A newline decorator is the whole conversion when the
            // encodings match: no transcoder runs, so `invalid:`
            // has nothing to act in and the bytes pass through.
            "s.encode(invalid: :replace, universal_newline: true).bytes",
            "s.encode(invalid: :replace, crlf_newline: true).bytes",
            "s.valid_encoding?",
            "s.length",
            "s.chars.map(&:bytes)",
            "s.scrub.bytes",
            r#"s.scrub("!").bytes"#,
            "s.encode(invalid: :replace).bytes",
            r#"s.encode(invalid: :replace, replace: "!").bytes"#,
            "s.reverse.bytes",
        ] {
            v.push(format!("{build}; {read}"));
        }
    }
    let refs: Vec<&str> = v.iter().map(|s| s.as_str()).collect();
    run_tests(&refs);
}

/// The duplicate mappings and the extension rows (#1445).
///
/// `encoding_rs`'s EUC-JP and Shift_JIS are WHATWG's, which
/// disagree with CRuby's on seven cells each — the same glyph with
/// two Unicode homes — and carry NEC/IBM extension rows CRuby's
/// tables do not have. `Windows-31J` is the encoding that really
/// has both, and must not move.
#[test]
fn jp_duplicate_mappings_and_extension_rows() {
    run_test_once(
        r#"
            res = []
            dec = ->(enc, bs) {
              bs.pack("C*").force_encoding(enc).encode("UTF-8").codepoints.map { |c| "U+%04X" % c } rescue $!.class.to_s.split("::").last
            }
            enc = ->(e, h) {
              [h.to_i(16)].pack("U").encode(e).bytes.map { |b| "%02X" % b }.join rescue $!.class.to_s.split("::").last
            }
            pairs = %w[2014 2015 301C FF5E 2016 2225 2212 FF0D 00A2 FFE0 00A3 FFE1 00AC FFE2]
            # EUC-JP reads CRuby's half of each pair …
            res << [[0xA1,0xBD],[0xA1,0xC1],[0xA1,0xC2],[0xA1,0xDD],
                    [0xA1,0xF1],[0xA1,0xF2],[0xA2,0xCC],[0x8F,0xA2,0xB7]].map { |bs| dec.("EUC-JP", bs) }
            # … and writes many-to-one, refusing the other half.
            res << pairs.map { |h| enc.("EUC-JP", h) }
            # Shift_JIS has the same pairs in its own cells.
            res << [[0x81,0x5C],[0x81,0x60],[0x81,0x61],[0x81,0x7C],
                    [0x81,0x91],[0x81,0x92],[0x81,0xCA]].map { |bs| dec.("Shift_JIS", bs) }
            res << pairs.map { |h| enc.("Shift_JIS", h) }
            # Windows-31J keeps the fullwidth readings and the rows.
            res << [[0x81,0x5C],[0x81,0x60],[0x87,0x40],[0xED,0x40],[0xFA,0x40]].map { |bs| dec.("Windows-31J", bs) }
            res << %w[2014 2015 FF5E 2212 FF0D].map { |h| enc.("Windows-31J", h) }
            # An extension row is well-formed bytes with no character:
            # an undefined conversion, which `invalid: :replace` does
            # not cover and `undef: :replace` does.
            s = [0xF9, 0xA1].pack("C*").force_encoding("EUC-JP")
            res << s.valid_encoding?
            res << (begin; s.encode("UTF-8"); rescue => e; [e.class.to_s.split("::").last, e.message]; end)
            res << s.encode("UTF-8", undef: :replace).codepoints.map { |c| "U+%04X" % c }
            res << s.encode("UTF-8", undef: :replace, replace: "?")
            res << (begin; s.encode("UTF-8", invalid: :replace); rescue => e; e.class.to_s.split("::").last; end)
            t = [0x87, 0x40].pack("C*").force_encoding("Shift_JIS")
            res << t.valid_encoding?
            res << (begin; t.encode("UTF-8"); rescue => e; e.class.to_s.split("::").last; end)
            res << t.encode("UTF-8", undef: :replace, replace: "?")
            # JIS X 0212 is still reachable (#1424 is unchanged).
            res << "\u00FC".encode("EUC-JP").bytes
            # A corrected cell with ordinary text on either side: the
            # runs around it still go through `encoding_rs`, which is
            # the whole point of correcting it rather than replacing
            # the codec.
            res << [0x41, 0xA1, 0xBD, 0x42].pack("C*").force_encoding("EUC-JP")
                     .encode("UTF-8").codepoints.map { |c| "U+%04X" % c }
            res << [0xA6, 0xD0, 0xA1, 0xC1, 0xA6, 0xD0].pack("C*").force_encoding("EUC-JP")
                     .encode("UTF-8").codepoints.map { |c| "U+%04X" % c }
            res << [0x82, 0xA0, 0x81, 0x5C, 0x82, 0xA2].pack("C*").force_encoding("Shift_JIS")
                     .encode("UTF-8").codepoints.map { |c| "U+%04X" % c }
            res << "日本語—テスト".encode("EUC-JP").encode("UTF-8")
            res << "日本語—テスト".encode("Shift_JIS").encode("UTF-8")
            # …and with an ill-formed byte in the same string, which
            # `encoding_rs` still gets to group its own way.
            res << [0x41, 0x80, 0xA1, 0xBD].pack("C*").force_encoding("EUC-JP")
                     .encode("UTF-8", invalid: :replace).codepoints.map { |c| "U+%04X" % c }
            res << [0xA1, 0xBD, 0x80, 0x41].pack("C*").force_encoding("EUC-JP")
                     .encode("UTF-8", invalid: :replace).codepoints.map { |c| "U+%04X" % c }
            # The undefined-conversion message names the pivot when the
            # destination is not UTF-8, and BINARY takes its own path.
            u = [0xF9, 0xA1].pack("C*").force_encoding("EUC-JP")
            res << %w[ISO-8859-1 UTF-16LE US-ASCII IBM437].map { |d|
              begin; u.encode(d); rescue => e; [e.class.to_s.split("::").last, e.message]; end
            }
            res << (begin; u.encode("ASCII-8BIT"); rescue => e; e.class.to_s.split("::").last; end)
            res
            "#,
    );
}

/// EUC-JP's second plane (#1424). `encoding_rs`'s encoder is
/// WHATWG's — JIS X 0208 only, plus NEC/IBM extension rows CRuby's
/// EUC-JP does not have — so characters that live in JIS X 0212
/// had no EUC-JP form at all.
#[test]
fn eucjp_jisx0212_plane() {
    run_tests(&[
        // The issue's own case: π is in 0208, ü and é are in 0212.
        r#""ü".encode("EUC-JP").bytes"#,
        r#""é".encode("EUC-JP").bytes"#,
        r#""π".encode("EUC-JP").bytes"#,
        r#""あ".encode("euc-jp", "ibm437").bytes"#,
        r#""aπüé漢".encode("EUC-JP").bytes"#,
        // …and the round trip.
        r#""ü".encode("EUC-JP").encode("UTF-8")"#,
        r#"[0x8F, 0xAB, 0xE4].pack("C*").force_encoding("EUC-JP").encode("UTF-8")"#,
        // A character CRuby's EUC-JP does not have is still
        // undefined, and the error names *it* rather than the
        // first non-ASCII character in the string.
        r#"begin; "aπ€".encode("EUC-JP"); rescue => e; [e.class.to_s, e.message]; end"#,
        r#""aπ€".encode("EUC-JP", undef: :replace).bytes"#,
        // U+FF02 is only in the NEC/IBM rows `encoding_rs` carries
        // and CRuby's EUC-JP does not, so it has no form here
        // either; U+4E28 is in those rows *and* in 0212, and takes
        // the 0212 form.
        r#"begin; "＂".encode("EUC-JP"); rescue => e; e.class.to_s; end"#,
        r#""丨".encode("EUC-JP").bytes"#,
        r#""纊".encode("EUC-JP").bytes"#,
    ]);
}

/// The strings CRuby *names* things with are built out of US-ASCII
/// when their content is ASCII, which nearly all of them are. The
/// text is identical either way — the tag only shows when the name
/// meets another string, and then it decides: a US-ASCII name
/// yields, where a UTF-8 one wins over a US-ASCII receiver (#1476).
#[test]
fn a_name_is_us_ascii_when_its_bytes_are() {
    run_test_once(
        r##"
            def e(x) = [x, x.encoding.name]
            [
              e(Encoding::UTF_8.name), e(Encoding::UTF_8.to_s), e(Encoding::UTF_8.inspect),
              e(Encoding::UTF_8.names.first), e(Encoding::ASCII_8BIT.name),
              e(Encoding::ASCII_8BIT.inspect), e(Encoding::EUC_JP.name),
              e(String.to_s), e(String.name), e(String.inspect), e(Comparable.to_s),
              e(String.singleton_class.to_s), e(Encoding::UTF_8.class.name),
              e(Rational(1, 2).to_s), e(Rational(1, 2).inspect),
              e(Complex(1, 2).to_s), e(Complex(1, 2).inspect),
              e(true.to_s), e(false.to_s), e(nil.to_s),
              e(true.inspect), e(false.inspect), e(nil.inspect),
              e((1..2).to_s), e(/ab/.to_s), e(/ab/.source),
              e(Exception.new.message), e(Exception.new.to_s), e(ArgumentError.new.message),
              e(Encoding::CompatibilityError.new.message),
              ("x".encode("EUC-JP") + String.name).encoding.name,
              (String.name + "x".encode("EUC-JP")).encoding.name,
              ("".b << Encoding::UTF_8.name).encoding.name,
              # …and a name that is not ASCII keeps its own encoding.
              (class Aあ; end
               [Aあ.name, Aあ.name.encoding.name,
                Aあ.to_s.encoding.name, Aあ.inspect.encoding.name]),
            ]
            "##,
    );
}

#[test]
fn converter_destination_buffer_full_leaves_the_rest_in_src() {
    // A capped destination consumes only what it converted. CRuby
    // reads one character further than it writes and buffers that
    // character's output, so `src` keeps everything from the
    // character after the one that did not fit — and the next
    // call still produces the whole conversion (#1511).
    crate::tests::run_test_once(
        r##"
            [0, 2, 5].map do |cap|
              ec = Encoding::Converter.new("UTF-8", "EUC-JP")
              s = "あabcd".dup
              d = "".dup
              first = ec.primitive_convert(s, d, nil, cap)
              mid = [s.dup, d.bytes]
              second = ec.primitive_convert(s, d, nil, 100)
              [first, mid, second, s, d.bytes]
            end
            "##,
    );
}

#[test]
fn converter_destination_that_fits_exactly_is_finished() {
    // The encoder stopping with room still free is not a full
    // destination: a cap that the conversion fits into exactly
    // finishes in one call (#1511).
    crate::tests::run_test_once(
        r##"
            [["UTF-8", "EUC-JP", "あいu", 5],
             ["UTF-8", "EUC-JP", "あ", 2],
             ["UTF-8", "UTF-16BE", "ab", 4]].map do |src, dst, text, cap|
              ec = Encoding::Converter.new(src, dst)
              s = text.encode(src).dup
              d = "".dup
              [ec.primitive_convert(s, d, nil, cap), s.bytes, d.bytes]
            end
            "##,
    );
}

#[test]
fn converter_undefined_conversion_in_the_decode_half() {
    // A source byte with no Unicode meaning fails on the way *in*:
    // the stage pair is [source, "UTF-8"], the error bytes are raw
    // source bytes, and the message quotes them rather than naming
    // a codepoint (#1511).
    crate::tests::run_test_once(
        r##"
            [["ISO-8859-11", "UTF-8"], ["ISO-8859-11", "EUC-JP"],
             ["ISO-8859-11", "ISO-8859-1"]].map do |src, dst|
              ec = Encoding::Converter.new(src, dst)
              s = "a\xDBb".dup.force_encoding(src)
              d = "".dup
              r = ec.primitive_convert(s, d)
              [r, s.bytes, d.bytes,
               ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x },
               ec.last_error.message]
            end
            "##,
    );
}

#[test]
fn converter_applies_the_japanese_table_corrections() {
    // `String#encode` has gone through CRuby's own tables since
    // #1445; `Encoding::Converter` had the raw WHATWG codec, so
    // the same bytes converted two ways depending on the API
    // (#1461). The three shapes that differ: a duplicate-mapping
    // cell, an extension row CRuby has no character for, and a
    // cell its *walk* accepts that the codec cannot read.
    crate::tests::run_test_once(
        r##"
            [["EUC-JP", "\xA1\xBD"], ["EUC-JP", "\xF9\xA1"], ["EUC-JP", "\x8F\xA1\xA1"],
             ["Shift_JIS", "\x81\x5C"], ["Shift_JIS", "\x87\x40"], ["Shift_JIS", "\x81\xAD"],
             ["Windows-31J", "\x81\x5C"], ["Windows-31J", "\x87\x40"],
             ["Windows-31J", "\x81\xAD"]].map do |enc, bytes|
              s = bytes.dup.force_encoding(enc)
              one = (s.encode("UTF-8").codepoints rescue $!.class.to_s)
              cv = (Encoding::Converter.new(enc, "UTF-8").convert(bytes.dup).codepoints rescue $!.class.to_s)
              [one, cv, one == cv]
            end
            "##,
    );
    // The same on the way out: the duplicate characters, EUC-JP's
    // JIS X 0212 plane, Windows-31J's user-defined area, and the
    // three ASCII-position characters WHATWG writes and CRuby has
    // no cell for.
    crate::tests::run_test_once(
        r##"
            [["EUC-JP", 0x2014], ["EUC-JP", 0x2015], ["EUC-JP", 0x9299],
             ["Shift_JIS", 0x2212], ["Shift_JIS", 0xFF0D],
             ["Windows-31J", 0xE000], ["Windows-31J", 0xE757],
             ["EUC-JP", 0xA5], ["Shift_JIS", 0x203E], ["Windows-31J", 0x80]].map do |enc, cp|
              s = [cp].pack("U")
              one = (s.encode(enc).bytes rescue $!.class.to_s)
              cv = (Encoding::Converter.new("UTF-8", enc).convert(s.dup).bytes rescue $!.class.to_s)
              [one, cv, one == cv]
            end
            "##,
    );
}

#[test]
fn converter_japanese_cells_across_calls() {
    // A cell split between two `primitive_convert`s has to stay
    // pending rather than be consumed as a malformed run (#1461).
    crate::tests::run_test_once(
        r##"
            ["\xA1\xBD\xA1\xC1", "\x8F\xA1\xA1"].flat_map do |bytes|
              (1...bytes.bytesize).map do |cut|
                ec = Encoding::Converter.new("EUC-JP", "UTF-8")
                d = "".dup
                s1 = bytes[0, cut].dup.force_encoding("EUC-JP")
                r1 = ec.primitive_convert(s1, d, nil, nil, partial_input: true)
                s2 = bytes[cut..].dup.force_encoding("EUC-JP")
                r2 = ec.primitive_convert(s2, d)
                [r1, r2, s1.bytes, s2.bytes, d.bytes]
              end
            end
            "##,
    );
    // An undefined cell reached after a well-formed one, with the
    // errinfo that names it against the *source* encoding — the
    // decode half is what gave up.
    crate::tests::run_test_once(
        r##"
            ["\x82\xA0\x81\xAD", "\x87\x40\x81\xAD", "A\x81\xAD", "\x81\xAD\x82\xA0"].map do |b|
              ec = Encoding::Converter.new("Windows-31J", "UTF-8")
              s = b.dup.force_encoding("Windows-31J")
              d = "".dup
              [ec.primitive_convert(s, d), s.bytes, d.bytes,
               ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }]
            end
            "##,
    );
    // A malformed run is consumed together with the bytes read to
    // disprove it (they are held for `#putback`); an incomplete
    // tail is not.
    crate::tests::run_test_once(
        r##"
            ec = Encoding::Converter.new("EUC-JP", "US-ASCII")
            s = "ab\xFF\xFEcd".dup.force_encoding("EUC-JP")
            d = "".dup
            r = [ec.primitive_convert(s, d), s.bytes, d.bytes]
            ec2 = Encoding::Converter.new("EUC-JP", "ISO-8859-1")
            s2 = "abc\xa1def".dup
            d2 = "".dup
            r << ec2.primitive_convert(s2, d2, nil, 10) << [s2, d2] << ec2.putback
            "##,
    );
}

#[test]
fn the_converter_reads_the_same_cells_the_one_shot_path_does() {
    // `encoding_rs`'s `euc-kr` is Windows-949 and its `gb2312` is
    // GBK, so the converter's decode half read cells those
    // encodings do not have — characters `String#encode` refused
    // (#1558).
    crate::tests::run_test_once(
        r##"
            [["EUC-KR", 0x81, 0x41], ["EUC-KR", 0xA1, 0x41], ["EUC-KR", 0xB0, 0xA1],
             ["GB2312", 0xA1, 0x40], ["GB2312", 0xB0, 0xA1],
             ["CP949", 0x81, 0x41], ["Shift_JIS", 0x82, 0xA0]].map do |enc, b1, b2|
              s = [b1, b2].pack("C*").force_encoding(enc)
              one = (s.encode("UTF-8").codepoints rescue $!.class.to_s)
              cv = (Encoding::Converter.new(enc, "UTF-8").convert(s.dup).codepoints rescue $!.class.to_s)
              [one, cv, one == cv, s.valid_encoding?]
            end
            "##,
    );
    // Through `primitive_convert`, where the cell decides how much
    // of `src` is taken and what the errinfo names.
    crate::tests::run_test_once(
        r##"
            [["EUC-KR", 0x81], ["EUC-KR", 0xA1], ["GB2312", 0xA1]].map do |enc, b|
              ec = Encoding::Converter.new(enc, "UTF-8")
              s = ([b, 0x41, 0x42].pack("C*")).force_encoding(enc)
              d = "".dup
              [ec.primitive_convert(s, d), s.bytes, d.bytes,
               ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }]
            end
            "##,
    );
    // `invalid: :replace` substitutes the cell rather than
    // decoding it, through both APIs.
    crate::tests::run_test_once(
        r##"
            ["EUC-KR", "GB2312"].map do |enc|
              s = ([0x81, 0x41, 0x42].pack("C*")).force_encoding(enc)
              [s.encode("UTF-8", invalid: :replace).bytes,
               Encoding::Converter.new(enc, "UTF-8", invalid: :replace).convert(s.dup).bytes]
            end
            "##,
    );
}

#[test]
fn a_malformed_run_stops_where_the_encoding_says_it_does() {
    // CRuby reports the run as the longest prefix that is still a
    // *pending* sequence, with the byte that disproved it read
    // again rather than swallowed. A byte that can never begin a
    // sequence has no pending prefix, so the run is that byte
    // alone — monoruby took the next byte along with it (#1546).
    crate::tests::run_test_once(
        r##"
            [["Shift_JIS", 0x80], ["Windows-31J", 0x80], ["GB18030", 0x80],
             ["EUC-KR", 0x81], ["EUC-KR", 0xA0], ["EUC-JP", 0xA1],
             ["EUC-KR", 0xA1], ["Shift_JIS", 0x81]].flat_map do |enc, b|
              [[], [0x41], [0xA1], [0xFF]].map do |tail|
                s = ([b] + tail).pack("C*").force_encoding(enc)
                begin
                  s.encode("UTF-8")
                  "ok"
                rescue Encoding::InvalidByteSequenceError => e
                  [e.error_bytes.bytes, (e.readagain_bytes || "").bytes,
                   e.incomplete_input?, e.message]
                rescue => e
                  e.class.to_s
                end
              end
            end
            "##,
    );
    // The same through the converter, where the run decides how
    // much of `src` is consumed. (EUC-KR is left out: its
    // converter still *decodes* cells the encoding does not have,
    // which is a separate leak on the other side of the same
    // codec.)
    crate::tests::run_test_once(
        r##"
            [["Shift_JIS", 0x80], ["Windows-31J", 0x80], ["EUC-JP", 0xA1]].map do |enc, b|
              ec = Encoding::Converter.new(enc, "UTF-8")
              s = ([b, 0x41, 0x42].pack("C*")).force_encoding(enc)
              d = "".dup
              [ec.primitive_convert(s, d), s.bytes, d.bytes,
               ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }]
            end
            "##,
    );
    // `invalid: :replace` substitutes the run and re-reads the
    // byte that disproved it, so a swallowed byte would go
    // missing from the output.
    crate::tests::run_test_once(
        r##"
            [["Shift_JIS", 0x80], ["EUC-KR", 0x81], ["EUC-KR", 0xA1],
             ["EUC-JP", 0xA1], ["GB18030", 0x80]].map do |enc, b|
              ([b, 0x41, 0x42].pack("C*")).force_encoding(enc)
                .encode("UTF-8", invalid: :replace).bytes
            end
            "##,
    );
    // Big5 and CP949 keep the codec's answer: CRuby's transcoder
    // there reads leads its own encoding object does not, so the
    // walk is not the authority. These are the runs it gets right
    // and the walk would not — the cells where the two disagree
    // outright are #1500's, not this.
    crate::tests::run_test_once(
        r##"
            [["Big5", 0x8A], ["Big5-HKSCS", 0x86], ["CP949", 0x80]].map do |enc, b|
              s = ([b, 0x8F, 0xA1].pack("C*")).force_encoding(enc)
              [s.valid_encoding?,
               begin
                 s.encode("UTF-8"); "ok"
               rescue Encoding::InvalidByteSequenceError => e
                 [e.error_bytes.bytes, (e.readagain_bytes || "").bytes]
               rescue => e
                 e.class.to_s
               end]
            end
            "##,
    );
}

#[test]
fn a_quoted_byte_run_is_spelled_the_way_inspect_spells_it() {
    // Every conversion error quotes the offending bytes, and CRuby
    // renders that run the way `String#inspect` renders a byte:
    // printable ASCII literally, eight control characters as their
    // mnemonics, everything else as `\xNN`. There were two
    // renderers here and neither matched — one escaped `"`, `\`
    // and the control characters, the other escaped *everything*
    // (#1607).
    crate::tests::run_test_once(
        r##"
            # The readagain byte is one byte, so this isolates the
            # per-byte rule over the whole range.
            (0x00..0xFF).map do |b|
              s = [0xA1, b].pack("C*").force_encoding("EUC-JP")
              m = begin; s.encode("UTF-8"); nil; rescue; $!.message; end
              m && m[/followed by "((?:[^"\\]|\\.)*)"/, 1]
            end.compact
            "##,
    );
    // The other builder is the one-shot `UndefinedConversionError`
    // for a well-formed cell with no character, where the trail
    // byte reaches into the printable range.
    crate::tests::run_test_once(
        r##"
            [[0xC9, 0x41], [0xC9, 0x22], [0xC9, 0x5C], [0xC9, 0x7E], [0xC9, 0x20],
             [0xFE, 0x41], [0xA2, 0xE8]].map do |l, t|
              s = [l, t].pack("C*").force_encoding("CP949")
              begin
                s.encode("UTF-8"); "ok"
              rescue
                [$!.class.to_s, $!.message]
              end
            end
            "##,
    );
    // A multi-byte run keeps the same rule, and an incomplete one
    // is quoted whole.
    crate::tests::run_test_once(
        r##"
            r = []
            [[0xE3, 0x81], [0xE3, 0x81, 0x41], [0xF0, 0x9F, 0x98], [0xC2]].each do |bytes|
              s = bytes.pack("C*").force_encoding("UTF-8")
              r << begin; s.encode("EUC-JP"); "ok"; rescue; $!.message; end
            end
            [[0xA1, 0x07], [0xA1, 0x1B], [0xA1, 0x7F], [0xA1, 0x00], [0xA1, 0x20]].each do |bytes|
              s = bytes.pack("C*").force_encoding("EUC-JP")
              r << begin
                Encoding::Converter.new("EUC-JP", "UTF-8").convert(s.dup); "ok"
              rescue
                $!.message
              end
            end
            r
            "##,
    );
}

#[test]
fn a_cp949_cell_with_no_character_is_an_undefined_conversion_in_both_apis() {
    // `encoding_rs`'s `euc-kr` reads cells CRuby's CP949
    // transcoder has no character for. The one-shot path takes
    // them one at a time and calls that an undefined conversion;
    // the converter kept the codec's whole-buffer answer, where
    // the unreadable cell is U+FFFD and so a malformed sequence.
    // 5,380 cells of the grid disagreed that way (#1565).
    //
    // The messages are compared by class only: `String#encode`
    // still spells the cell's printable trail byte as `\xNN`
    // where CRuby prints it (#1607).
    crate::tests::run_test_once(
        r##"
            [[0xA2, 0xE8], [0xC9, 0x41], [0xFE, 0x41], [0xA5, 0x41], [0xAF, 0xFE]].map do |l, t|
              s = [l, t].pack("C*").force_encoding("CP949")
              one = begin; s.dup.encode("UTF-8"); "ok"; rescue; $!.class.to_s; end
              cv = begin
                Encoding::Converter.new("CP949", "UTF-8").convert(s.dup); "ok"
              rescue
                $!.class.to_s
              end
              ["%02X%02X" % [l, t], one, cv, one == cv]
            end
            "##,
    );
    // The cells that do have a character still read, and the two
    // bytes CP949 treats specially keep their own answers: `0x80`
    // is `valid_encoding?`-valid and still a malformed sequence to
    // convert, and a lead with no trail is an incomplete run.
    crate::tests::run_test_once(
        r##"
            r = []
            r << [0xB0, 0xA1].pack("C*").force_encoding("CP949").encode("UTF-8").codepoints
            r << Encoding::Converter.new("CP949", "UTF-8")
                   .convert([0xB0, 0xA1].pack("C*").force_encoding("CP949")).codepoints
            [[0x80], [0x80, 0x41], [0xA2], [0xA2, 0xE8, 0x41]].each do |bytes|
              s = bytes.pack("C*").force_encoding("CP949")
              one = begin; s.dup.encode("UTF-8"); "ok"; rescue; $!.class.to_s; end
              cv = begin
                Encoding::Converter.new("CP949", "UTF-8").convert(s.dup); "ok"
              rescue
                $!.class.to_s
              end
              r << [bytes.map { |b| "%02X" % b }.join, s.valid_encoding?, one, cv]
            end
            r
            "##,
    );
    // What converted before the cell still comes out, the cell is
    // the whole run, and `#primitive_errinfo` names it.
    crate::tests::run_test_once(
        r##"
            ["UTF-8", "EUC-KR", "UTF-16BE"].map do |d|
              ec = Encoding::Converter.new("CP949", d)
              dst = +""
              s = ([0x41, 0xA2, 0xE8, 0x42].pack("C*")).force_encoding("CP949")
              res = ec.primitive_convert(s, dst)
              [d, res, dst.bytes, s.bytes,
               ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }]
            end
            "##,
    );
    // `undef: :replace` covers it and `invalid: :replace` does
    // not — which is the whole point of the distinction, and was
    // the other way round through the converter.
    crate::tests::run_test_once(
        r##"
            s = ([0x41, 0xA2, 0xE8, 0x42].pack("C*")).force_encoding("CP949")
            [begin; s.dup.encode("UTF-8", undef: :replace).bytes; rescue; $!.class.to_s; end,
             begin; s.dup.encode("UTF-8", invalid: :replace).bytes; rescue; $!.class.to_s; end,
             begin
               Encoding::Converter.new("CP949", "UTF-8", undef: :replace).convert(s.dup).bytes
             rescue
               $!.class.to_s
             end,
             begin
               Encoding::Converter.new("CP949", "UTF-8", invalid: :replace).convert(s.dup).bytes
             rescue
               $!.class.to_s
             end]
            "##,
    );
}

#[test]
fn a_replacement_the_destination_cannot_spell_is_refused() {
    // CRuby converts the `replace:` string into the destination
    // when it opens the converter, and a failure there is a
    // converter that does not exist rather than a character with
    // no cell. Dropping it instead turned a substitution into
    // silence — the character went missing and so did the thing
    // meant to stand for it (#1566).
    crate::tests::run_test_once(
        r##"
            bad = [0x1D11E].pack("U")
            r = []
            r << ("\u{1F600}".encode("Big5", undef: :replace, replace: bad) rescue [$!.class.to_s, $!.message])
            r << ("\u{4E00}".encode("Big5", undef: :replace, replace: bad) rescue [$!.class.to_s, $!.message])
            r << ("\u{4E00}".encode("Big5", invalid: :replace, replace: bad) rescue [$!.class.to_s, $!.message])
            r << (Encoding::Converter.new("UTF-8", "Big5", undef: :replace, replace: bad) rescue [$!.class.to_s, $!.message])
            r << (Encoding::Converter.new("UTF-8", "Big5", replace: bad) rescue [$!.class.to_s, $!.message])
            r
            "##,
    );
    // Where CRuby opens no converter it never looks at the
    // replacement: the same string and the same options go
    // through when the source needs no conversion.
    crate::tests::run_test_once(
        r##"
            bad = [0x1D11E].pack("U")
            r = []
            r << ("abc".encode("Big5", undef: :replace, replace: bad) rescue $!.class.to_s)
            r << ("abc".encode("Big5", invalid: :replace, replace: bad) rescue $!.class.to_s)
            r << ("".encode("Big5", undef: :replace, replace: bad) rescue $!.class.to_s)
            r << ("\u{1F600}".encode("UTF-8", undef: :replace, replace: bad) rescue $!.class.to_s)
            r << ("abc".dup.force_encoding("Big5").encode("Big5", undef: :replace,
                    replace: bad, universal_newline: true) rescue $!.class.to_s)
            r
            "##,
    );
    // A decorator is work of its own, so it opens a converter for
    // text that would otherwise pass straight through — and the
    // error names the decorators after the pair.
    crate::tests::run_test_once(
        r##"
            bad = [0x1D11E].pack("U")
            [[{ undef: :replace, universal_newline: true }, "a\nb"],
             [{ undef: :replace, crlf_newline: true }, "a\nb"],
             [{ undef: :replace, cr_newline: true }, "a\nb"],
             [{ xml: :text }, "abc"],
             [{ xml: :attr }, "abc"]].map do |o, s|
              (s.encode("Big5", **o, replace: bad) rescue [$!.class.to_s, $!.message])
            end
            "##,
    );
    // The same question asked after the fact, where CRuby names
    // neither the character nor the pair. The destinations whose
    // repertoire is narrower than their codec's are included, so
    // the check is the pipeline's and not `encoding_rs`'s (#1544).
    crate::tests::run_test_once(
        r##"
            [["Big5", 0x1D11E], ["US-ASCII", 0x4E00], ["GB2312", 0x20AC],
             ["Big5", 0x4E00], ["GB2312", 0x4E00]].map do |enc, cp|
              c = Encoding::Converter.new("UTF-8", enc)
              (c.replacement = [cp].pack("U")) rescue [$!.class.to_s, $!.message]
            end
            "##,
    );
}

#[test]
fn the_replacement_is_kept_as_the_destination_spells_it() {
    // It was kept as UTF-8 text with the destination's name
    // stuck on it, so what `#replacement` handed back was a
    // string its own tag called impossible (#1583).
    crate::tests::run_test_once(
        r##"
            ["Big5", "EUC-JP", "ISO-8859-1", "UTF-16BE", "US-ASCII"].map do |d|
              c = Encoding::Converter.new("UTF-8", d)
              begin
                c.replacement = [0x4E00].pack("U")
                [d, c.replacement.bytes, c.replacement.encoding.name,
                 c.replacement.valid_encoding?]
              rescue
                [d, $!.class.to_s]
              end
            end
            "##,
    );
    // And a replacement written in some other encoding was
    // dropped on the way in — `is_str` answers only for valid
    // UTF-8 — so the default took its place, or the setter
    // refused a String outright.
    crate::tests::run_test_once(
        r##"
            r = []
            euc = [0x4E00].pack("U").encode("EUC-JP")
            big5 = [0x4E00].pack("U").encode("Big5")
            r << ([0x1F600].pack("U").encode("Big5", undef: :replace, replace: euc).bytes)
            r << (Encoding::Converter.new("UTF-8", "Big5", undef: :replace, replace: euc)
                    .convert([0x1F600].pack("U")).bytes)
            r << (begin
                    c = Encoding::Converter.new("UTF-8", "Big5"); c.replacement = euc
                    c.replacement.bytes
                  rescue; [$!.class.to_s] end)
            r << (begin
                    c = Encoding::Converter.new("UTF-8", "Big5"); c.replacement = big5
                    c.replacement.bytes
                  rescue; [$!.class.to_s] end)
            # one the destination cannot spell, whatever it is written in
            r << ([0x1F600].pack("U").encode("Big5", undef: :replace,
                    replace: [0x3042].pack("U").encode("EUC-JP")) rescue [$!.class.to_s, $!.message])
            r
            "##,
    );
    // The default is untouched, and the wide destinations keep
    // theirs in UTF-8 — CRuby inserts substituted output in the
    // input of the conversion's last step, not the destination.
    crate::tests::run_test_once(
        r##"
            ["Big5", "UTF-16BE", "UTF-16LE", "UTF-32BE", "ISO-8859-1"].map do |d|
              c = Encoding::Converter.new("UTF-8", d)
              [d, c.replacement.bytes, c.replacement.encoding.name]
            end
            "##,
    );
}

#[test]
fn a_scrubbed_string_takes_a_replacement_its_own_encoding_admits() {
    // A same-encoding `invalid: :replace` is `String#scrub`, and
    // scrub's replacement has to suit the *receiver* — the same
    // encoding, or nothing above 0x7F — which is `rb_enc_check`'s
    // rule and not the converter's (#1599). What goes into the
    // string is the replacement's own bytes.
    crate::tests::run_test_once(
        r##"
            b5 = [0x81].pack("C").force_encoding("Big5")
            r = []
            [[0x1D11E, "UTF-8"], [0x4E00, "UTF-8"], [0x4E00, "Big5"],
             [0x3F, "UTF-8"], [0x3F, "ASCII-8BIT"], [0x3F, "EUC-JP"]].each do |cp, e|
              repl = [cp].pack("U").encode(e)
              enc = (b5.encode("Big5", invalid: :replace, replace: repl).bytes rescue [$!.class.to_s, $!.message])
              scr = (b5.scrub(repl).bytes rescue [$!.class.to_s, $!.message])
              r << [e, cp, enc, scr, enc == scr]
            end
            r << (b5.scrub("\xFF".b).bytes rescue [$!.class.to_s, $!.message])
            r << (b5.scrub.bytes)
            r
            "##,
    );
    // Only a receiver with something to scrub consults it, so one
    // with nothing to scrub takes a replacement it would
    // otherwise refuse — and BINARY, where no byte is ever
    // ill-formed, never asks at all.
    crate::tests::run_test_once(
        r##"
            bad = [0x1D11E].pack("U")
            r = []
            ok = "ok".dup.force_encoding("Big5")
            r << (ok.scrub(bad).bytes rescue [$!.class.to_s])
            r << (ok.encode("Big5", invalid: :replace, replace: bad).bytes rescue [$!.class.to_s])
            r << ("\x80".b.scrub([0x3042].pack("U")).bytes rescue [$!.class.to_s])
            r << ("\x80".b.scrub("?").bytes rescue [$!.class.to_s])
            r
            "##,
    );
    // Every encoding monoruby scrubs, through all three of the
    // methods that do it.
    crate::tests::run_test_once(
        r##"
            bad = { "UTF-8" => [0x80], "Big5" => [0x81], "EUC-JP" => [0xA1, 0xFF],
                    "Shift_JIS" => [0x80], "EUC-KR" => [0xFF], "US-ASCII" => [0x80] }
            bad.map do |e, bytes|
              s = ("ok" + bytes.pack("C*") + "z").dup.force_encoding(e)
              repl = [0x4E00].pack("U")
              a = (s.scrub(repl).bytes rescue [$!.class.to_s, $!.message])
              b = (s.encode(e, invalid: :replace, replace: repl).bytes rescue [$!.class.to_s, $!.message])
              c = (begin; t = s.dup; t.scrub!(repl); t.bytes; rescue; [$!.class.to_s, $!.message] end)
              [e, a, a == b, a == c, s.scrub.bytes]
            end
            "##,
    );
    // Not a String at all is the same question asked earlier: a
    // valid receiver takes it without a glance, an ill-formed one
    // refuses it the way any String argument is refused.
    crate::tests::run_test_once(
        r##"
            good = "abc"
            bad  = "a\x80b".dup.force_encoding("UTF-8")
            [123, :sym, nil, [], 1.5].map do |a|
              [a.class.to_s,
               (good.dup.scrub(a).bytes rescue [$!.class.to_s, $!.message]),
               (bad.dup.scrub(a).bytes rescue [$!.class.to_s, $!.message]),
               (begin; t = bad.dup; t.scrub!(a); t.bytes; rescue; [$!.class.to_s, $!.message] end)]
            end
            "##,
    );
}

#[test]
fn a_byte_no_source_encoding_has_a_character_for_is_reported() {
    // A byte of 0x80 or above is not US-ASCII at all, so it is a
    // malformed sequence. `String#encode` said so; the converter
    // handed the byte through instead, tagging the result with a
    // destination whose own rules it breaks (#1596).
    crate::tests::run_test_once(
        r##"
            s = [0x80].pack("C").force_encoding("US-ASCII")
            ["UTF-8", "Big5", "ASCII-8BIT", "UTF-16BE"].map do |d|
              one = (s.encode(d).bytes rescue [$!.class.to_s, $!.message])
              cv = (Encoding::Converter.new("US-ASCII", d).convert(s.dup).bytes rescue [$!.class.to_s, $!.message])
              [d, one, cv, one == cv]
            end
            "##,
    );
    // What converted before it still comes out, the byte itself
    // is the whole run, and nothing is read again after it.
    crate::tests::run_test_once(
        r##"
            r = []
            ec = Encoding::Converter.new("US-ASCII", "UTF-8")
            d = +""
            s = "a\x80bc".dup.force_encoding("US-ASCII")
            r << [ec.primitive_convert(s, d), d.bytes,
                  ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }]
            r << ("a\x80b".dup.force_encoding("US-ASCII").encode("UTF-8", invalid: :replace).codepoints)
            r << ([0x80].pack("C").force_encoding("US-ASCII").encode("US-ASCII").bytes)
            r
            "##,
    );
    // The run is *consumed*: only what follows it stays in `src`,
    // since the bytes come back out of `#primitive_errinfo`. And
    // US-ASCII is not itself the pivot — CRuby puts a US-ASCII →
    // UTF-8 step in front of every other hop, so UTF-8 is the
    // destination it reports whatever the real one is.
    crate::tests::run_test_once(
        r##"
            ["UTF-8", "UTF-16BE", "Big5", "EUC-JP", "ISO-8859-1", "ASCII-8BIT"].map do |d|
              ec = Encoding::Converter.new("US-ASCII", d)
              dst = +""
              s = "abc\x80z".dup.force_encoding("US-ASCII")
              res = ec.primitive_convert(s, dst)
              [d, res, dst.bytes, s.bytes,
               ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }]
            end
            "##,
    );
    // A destination cap that fills before the offending byte is
    // reached is the ordinary `:destination_buffer_full`, and the
    // byte is still there for the next call to trip over.
    crate::tests::run_test_once(
        r##"
            r = []
            ["UTF-8", "UTF-16BE"].each do |d|
              (1..4).each do |cap|
                ec = Encoding::Converter.new("US-ASCII", d)
                dst = +""
                s = "abc\x80z".dup.force_encoding("US-ASCII")
                res = ec.primitive_convert(s, dst, nil, cap)
                r << [d, cap, res, dst.bytes, s.bytes,
                      ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }]
              end
            end
            r
            "##,
    );
    // BINARY is the other source with no character for a high
    // byte, and there it is an undefined conversion rather than a
    // malformed one. `undef: :replace` went unhonoured, and the
    // error named U+0000 where CRuby quotes the byte and spells
    // the pivot it failed at.
    crate::tests::run_test_once(
        r##"
            b = "a\x80b".b
            r = []
            ["UTF-8", "Big5", "EUC-JP", "UTF-16BE"].each do |d|
              one = (b.dup.encode(d).bytes rescue [$!.class.to_s, $!.message])
              cv = (Encoding::Converter.new("ASCII-8BIT", d).convert(b.dup).bytes rescue [$!.class.to_s, $!.message])
              r << [d, one, cv, one == cv]
              r << [d, b.dup.encode(d, undef: :replace).bytes,
                    Encoding::Converter.new("ASCII-8BIT", d, undef: :replace).convert(b.dup).bytes]
            end
            ec = Encoding::Converter.new("ASCII-8BIT", "Big5")
            dd = +""
            r << [ec.primitive_convert(b.dup, dd), dd.bytes,
                  ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }]
            r << ("\x80".b.encode("ASCII-8BIT").bytes)
            r
            "##,
    );
}

#[test]
fn the_three_thai_encodings_differ_only_in_the_c1_row() {
    // TIS-620 borrowed `encoding_rs`'s `windows-874`, which is
    // Microsoft's extension of it: ten of the cells TIS-620
    // assigns nothing to are filled in there, and CRuby disagreed
    // with monoruby in all 33 of `0x80..=0xA0` (#1580).
    crate::tests::run_test_once(
        r##"
            ["TIS-620", "ISO-8859-11", "Windows-874"].map do |e|
              row = [0x80, 0x85, 0x91, 0x9F, 0xA0, 0xA1, 0xDA, 0xDB, 0xFB, 0xFF].map do |b|
                s = [b].pack("C").force_encoding(e)
                one = (s.encode("UTF-8").codepoints rescue $!.class.to_s)
                cv = (Encoding::Converter.new(e, "UTF-8").convert(s.dup).codepoints rescue $!.class.to_s)
                [one, one == cv]
              end
              [e, row]
            end
            "##,
    );
    // And the way out, including the characters Microsoft's
    // extension has and the standard does not.
    crate::tests::run_test_once(
        r##"
            ["TIS-620", "ISO-8859-11", "Windows-874"].map do |e|
              n = (0x20..0x3100).count { |cp| ([cp].pack("U").encode(e) rescue nil) }
              row = [0x20AC, 0x2018, 0x00A0, 0x0E01, 0x0E5B, 0x0085].map do |cp|
                ([cp].pack("U").encode(e).bytes rescue $!.class.to_s)
              end
              [e, n, row]
            end
            "##,
    );
}

#[test]
fn the_encodings_that_had_no_converter_have_one() {
    // #1563 gave these `Encoding` objects; CRuby transcodes them
    // and monoruby answered `ConverterNotFoundError` in both
    // directions (#1567). The three DOS code pages and
    // Windows-874 have no `encoding_rs` codec — its `windows-874`
    // is WHATWG's, which differs from CRuby's in 23 cells — so
    // they read from in-tree tables.
    crate::tests::run_test_once(
        r##"
            [["IBM720", 0x82], ["IBM720", 0x80], ["Windows-874", 0xA1],
             ["Windows-874", 0x80], ["Windows-874", 0x81], ["Windows-874", 0xDB],
             ["CP852", 0x80], ["IBM852", 0xB5], ["CP855", 0x80], ["IBM855", 0xFD],
             ["CP874", 0x91], ["CP720", 0x91]].map do |enc, b|
              s = [b].pack("C").force_encoding(enc)
              one = (s.encode("UTF-8").codepoints rescue $!.class.to_s)
              cv = (Encoding::Converter.new(enc, "UTF-8").convert(s.dup).codepoints rescue $!.class.to_s)
              [enc, one, cv, one == cv]
            end
            "##,
    );
    // The way out, and the characters these code pages have no
    // cell for.
    crate::tests::run_test_once(
        r##"
            [["IBM720", 0x644], ["IBM720", 0x4E00], ["Windows-874", 0xE01],
             ["Windows-874", 0x20AC], ["Windows-874", 0x4E00], ["CP852", 0x104],
             ["CP855", 0x426], ["IBM852", 0x4E00]].map do |enc, cp|
              s = [cp].pack("U")
              one = (s.encode(enc).bytes rescue $!.class.to_s)
              cv = (Encoding::Converter.new("UTF-8", enc).convert(s.dup).bytes rescue $!.class.to_s)
              [enc, one, cv, one == cv]
            end
            "##,
    );
    // CP950 and CP951 are Microsoft's Big5, not CRuby's: they
    // fill thousands of cells Big5 leaves empty — with private
    // use characters — and their encoders carry best-fit
    // mappings, which are the single-byte cells here.
    crate::tests::run_test_once(
        r##"
            r = []
            r << [[0xA4, 0x40], [0xC6, 0xA1], [0xF9, 0xD6]].map do |b1, b2|
              [b1, b2].pack("C*").force_encoding("CP950").encode("UTF-8").codepoints
            end
            r << [0x4E00, 0xA1, 0xFF0C, 0x2550].map do |cp|
              [cp].pack("U").encode("CP950").bytes
            end
            r << [0x4E00, 0xA1, 0x2550].map do |cp|
              [cp].pack("U").encode("CP951").bytes
            end
            # what each of the three reaches, counted
            r << ["Big5", "CP950", "CP951"].map do |e|
              n = (0x80..0x9FFF).count { |cp| ([cp].pack("U").encode(e) rescue nil) }
              [e, n]
            end
            r
            "##,
    );
}

#[test]
fn the_cjk_encodings_use_crubys_tables() {
    // `encoding_rs` carries WHATWG's tables: its `gb2312` is GBK,
    // and its `big5` reaches rows CRuby has nothing in. So cells
    // the encoding does not have read as characters, and
    // characters it cannot spell were written (#1544).
    crate::tests::run_test_once(
        r##"
            [["GB2312", 0xA2, 0xA1], ["GB2312", 0xA4, 0xA1], ["GB2312", 0xD7, 0xFA],
             ["GB2312", 0xF8, 0xA1], ["GBK", 0xA1, 0xA1], ["GBK", 0xA2, 0xA1],
             ["GBK", 0xD7, 0xFA], ["GBK", 0xFE, 0x50], ["Big5", 0xA3, 0xC0],
             ["Big5", 0xC6, 0xA1], ["Big5", 0xC7, 0x40], ["Big5", 0xFA, 0x40],
             ["Big5", 0xF9, 0xD6]].map do |enc, b1, b2|
              s = [b1, b2].pack("C*").force_encoding(enc)
              one = (s.encode("UTF-8").codepoints rescue $!.class.to_s)
              cv = (Encoding::Converter.new(enc, "UTF-8").convert(s.dup).codepoints rescue $!.class.to_s)
              [one, cv, one == cv]
            end
            "##,
    );
    // The way out, including the characters whose cell CRuby has
    // and the codec spells differently.
    crate::tests::run_test_once(
        r##"
            [["GB2312", 0x4E00], ["GB2312", 0x554A], ["GB2312", 0x20AC], ["GB2312", 0x0251],
             ["GBK", 0x4E00], ["GBK", 0x20AC], ["GBK", 0x0251], ["GBK", 0xE7C7],
             ["Big5", 0x4E00], ["Big5", 0xF6B1], ["Big5", 0x00A8], ["Big5", 0x2554],
             ["GB18030", 0xFE17], ["GB18030", 0x4E00], ["GB18030", 0x1D11E]].map do |enc, cp|
              s = [cp].pack("U")
              one = (s.encode(enc).bytes rescue $!.class.to_s)
              cv = (Encoding::Converter.new("UTF-8", enc).convert(s.dup).bytes rescue $!.class.to_s)
              [one, cv, one == cv]
            end
            "##,
    );
    // A character the codec itself cannot spell, which is a
    // different refusal from a cell CRuby's table lacks: both are
    // an undefined conversion, and `undef: :replace` substitutes
    // for either.
    crate::tests::run_test_once(
        r##"
            r = []
            [["GB2312", 0x1D11E], ["GBK", 0x1D11E], ["Big5", 0x1F600],
             ["GB18030", 0x1D11E]].each do |enc, cp|
              s = [cp].pack("U")
              one = (s.encode(enc).bytes rescue $!.class.to_s)
              cv = (Encoding::Converter.new("UTF-8", enc).convert(s.dup).bytes rescue $!.class.to_s)
              r << [enc, one, cv, one == cv]
            end
            r << ("A\u{1F600}B".encode("Big5", undef: :replace).bytes)
            r << ("A\u{1D11E}B".encode("GB2312", undef: :replace).bytes)
            r << (Encoding::Converter.new("UTF-8", "GB2312", undef: :replace)
                    .convert("A\u{1D11E}B".dup).bytes)
            r
            "##,
    );
    // GB18030 restricts no cell — it has one for everything — but
    // it still reads a handful differently: CRuby keeps them in the
    // private use area where `encoding_rs` gives the character.
    crate::tests::run_test_once(
        r##"
            [[0xA3, 0xA0], [0xA6, 0xD9], [0xA6, 0xEC], [0xA8, 0xBC], [0xFE, 0x59],
             [0xA1, 0xA1], [0xD2, 0xBB]].map do |b1, b2|
              s = [b1, b2].pack("C*").force_encoding("GB18030")
              one = (s.encode("UTF-8").codepoints rescue $!.class.to_s)
              cv = (Encoding::Converter.new("GB18030", "UTF-8").convert(s.dup).codepoints rescue $!.class.to_s)
              [one, cv, one == cv]
            end
            "##,
    );
    // What the tables reach, counted: the codec's repertoire is
    // wider than the encoding's in every one of these.
    crate::tests::run_test_once(
        r##"
            ["GB2312", "GBK", "Big5", "EUC-KR", "CP949"].map do |e|
              n = (0x80..0x9FFF).count { |cp| ([cp].pack("U").encode(e) rescue nil) }
              m = (0xA1..0xFE).sum do |b1|
                (0xA1..0xFE).count do |b2|
                  ([b1, b2].pack("C*").force_encoding(e).encode("UTF-8") rescue nil)
                end
              end
              [e, n, m]
            end
            "##,
    );
    // A cell the table does not have is an undefined conversion,
    // and `undef: :replace` substitutes for a character it cannot
    // spell — through both APIs, capped and not.
    crate::tests::run_test_once(
        r##"
            r = []
            r << ([0xA2, 0xA1].pack("C*").force_encoding("GB2312")
                    .encode("UTF-8", undef: :replace).bytes)
            r << ("一ɑ啊".encode("GB2312", undef: :replace).bytes)
            r << (Encoding::Converter.new("UTF-8", "GB2312", undef: :replace)
                    .convert("一ɑ啊".dup).bytes)
            ec = Encoding::Converter.new("UTF-8", "Big5")
            s = "一¨丁".dup
            d = "".dup
            r << [ec.primitive_convert(s, d), s.bytes, d.bytes]
            e2 = Encoding::Converter.new("UTF-8", "GBK")
            s2 = "一丁".dup
            d2 = "".dup
            r << [e2.primitive_convert(s2, d2, nil, 3), d2.bytes, s2.bytes]
            "##,
    );
}

#[test]
fn an_encoder_never_writes_what_the_encoding_calls_invalid() {
    // `encoding_rs`'s `euc-kr` is Windows-949 and its `gb2312` is
    // GBK, so the codec wrote cells the destination itself calls
    // invalid — bytes monoruby would then refuse to read back.
    // CRuby never writes what it cannot read, in any encoding
    // (#1544).
    crate::tests::run_test_once(
        r##"
            ["EUC-KR", "GB2312", "CP949", "GBK", "Big5", "EUC-JP", "Shift_JIS"].map do |e|
              bad = 0
              (0x20..0x2FFF).each do |cp|
                s = [cp].pack("U")
                b = (s.encode(e) rescue next)
                bad += 1 unless b.dup.force_encoding(e).valid_encoding?
              end
              [e, bad]
            end
            "##,
    );
    // The round trip that used to break: written, then refused.
    crate::tests::run_test_once(
        r##"
            [["EUC-KR", 0xC12A], ["EUC-KR", 0xAC02], ["GB2312", 0x02CA],
             ["CP949", 0xC12A], ["CP949", 0xAC02]].map do |enc, cp|
              s = [cp].pack("U")
              out = (s.encode(enc).bytes rescue $!.class.to_s)
              back = if out.is_a?(Array)
                (out.pack("C*").force_encoding(enc).encode("UTF-8").codepoints rescue $!.class.to_s)
              end
              [out, back]
            end
            "##,
    );
    // `#encode` and `Encoding::Converter` agree on all of it, and
    // `undef: :replace` substitutes rather than writing the cell.
    crate::tests::run_test_once(
        r##"
            ["EUC-KR", "GB2312"].flat_map do |e|
              [0xC12A, 0xAC02, 0x02CA, 0xAC00].map do |cp|
                s = [cp].pack("U")
                one = (s.encode(e).bytes rescue $!.class.to_s)
                cv = (Encoding::Converter.new("UTF-8", e).convert(s.dup).bytes rescue $!.class.to_s)
                repl = s.encode(e, undef: :replace).bytes
                [one, cv, one == cv, repl]
              end
            end
            "##,
    );
    // A capped destination asks a second path what a character
    // writes, and it has to refuse the unholdable cell too — the
    // first byte of one leaked into the destination otherwise,
    // and the call answered `:destination_buffer_full` where the
    // character had no cell at all.
    crate::tests::run_test_once(
        r##"
            u = [0xC12A].pack("U")
            r = []
            r << Encoding::Converter.new("UTF-8", "EUC-KR", undef: :replace)
                   .convert("\u{AC00}#{u}\u{AC01}".dup).bytes
            r << "\u{AC00}#{u}\u{AC01}".encode("EUC-KR", undef: :replace).bytes
            ec = Encoding::Converter.new("UTF-8", "EUC-KR", undef: :replace)
            s = "\u{AC00}#{u}\u{AC01}".dup
            d = "".dup
            steps = []
            6.times do
              x = ec.primitive_convert(s, d, nil, 3)
              steps << [x, d.bytes.dup]
              break if x == :finished
            end
            r << steps
            e2 = Encoding::Converter.new("UTF-8", "EUC-KR")
            s2 = "\u{AC00}#{u}\u{AC01}".dup
            d2 = "".dup
            r << [e2.primitive_convert(s2, d2, nil, 3), d2.bytes, s2.bytes]
            "##,
    );
    // The streaming path writes the cell before it can be asked
    // about, so an output carrying one is redone character by
    // character. Uncapped it substitutes and finishes; capped so
    // that the redone output runs out of room, it fills to the
    // byte and holds the rest like any other destination.
    crate::tests::run_test_once(
        r##"
            u = [0xC12A].pack("U")
            ec = Encoding::Converter.new("UTF-8", "EUC-KR", undef: :replace)
            s = "\u{AC00}#{u}\u{AC01}".dup
            d = "".dup
            r = [ec.primitive_convert(s, d), s.bytes, d.bytes]
            [[4, "\u{AC00}#{u}\u{AC01}"], [6, "#{u}#{u}\u{AC01}"]].each do |cap, text|
              e2 = Encoding::Converter.new("UTF-8", "EUC-KR", undef: :replace)
              s2 = text.dup
              d2 = "".dup
              steps = []
              8.times do
                x = e2.primitive_convert(s2, d2, nil, cap)
                steps << [x, d2.bytes.dup]
                break if x == :finished
              end
              r << [cap, steps]
            end
            r
            "##,
    );
    // Through the streaming API too, with a capped destination.
    crate::tests::run_test_once(
        r##"
            ec = Encoding::Converter.new("UTF-8", "EUC-KR")
            s = ("\u{AC00}" + [0xC12A].pack("U") + "\u{AC01}").dup
            d = "".dup
            r = [ec.primitive_convert(s, d), s.bytes, d.bytes,
                 ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }]
            e2 = Encoding::Converter.new("UTF-8", "EUC-KR")
            s2 = "\u{AC00}\u{AC01}".dup
            d2 = "".dup
            r << e2.primitive_convert(s2, d2, nil, 3) << d2.bytes << s2.bytes
            "##,
    );
}

#[test]
fn euc_jp_and_shift_jis_convert_without_a_pivot() {
    // The two spell the same JIS X 0208 plane, so CRuby maps them
    // cell to cell and never asks which Unicode character is
    // involved — which reaches the cells its own tables have no
    // Unicode home for (#1460).
    crate::tests::run_test_once(
        r##"
            [[0xA2, 0xAF], [0xF6, 0xAF], [0xAD, 0xA1], [0xA1, 0xA1], [0xF4, 0xA6],
             [0xA4, 0xA2], [0xFE, 0xFE]].map do |b1, b2|
              s = [b1, b2].pack("C*").force_encoding("EUC-JP")
              one = (s.encode("Shift_JIS").bytes rescue $!.class.to_s)
              cv = (Encoding::Converter.new("EUC-JP", "Shift_JIS").convert(s.dup).bytes rescue $!.class.to_s)
              [one, cv, one == cv]
            end
            "##,
    );
    crate::tests::run_test_once(
        r##"
            [[0x81, 0xAD], [0x87, 0x40], [0xEB, 0xAD], [0x81, 0x40], [0xF0, 0x40],
             [0xFA, 0x40], [0xED, 0x40]].map do |b1, b2|
              s = [b1, b2].pack("C*").force_encoding("Shift_JIS")
              one = (s.encode("EUC-JP").bytes rescue $!.class.to_s)
              cv = (Encoding::Converter.new("Shift_JIS", "EUC-JP").convert(s.dup).bytes rescue $!.class.to_s)
              [one, cv, one == cv]
            end
            "##,
    );
    // Half-width katakana changes shape, the JIS X 0212 plane has
    // nowhere to go, and ASCII rides through.
    crate::tests::run_test_once(
        r##"
            r = []
            r << ("x" + [0x8E, 0xB1].pack("C*")).force_encoding("EUC-JP").encode("Shift_JIS").bytes
            r << ("x" + [0xB1].pack("C*")).force_encoding("Shift_JIS").encode("EUC-JP").bytes
            r << ([0x8F, 0xA1, 0xA1].pack("C*").force_encoding("EUC-JP").encode("Shift_JIS") rescue
                  [$!.class.to_s, $!.message])
            r << ([0x8F, 0xA1, 0xA1].pack("C*").force_encoding("EUC-JP")
                    .encode("Shift_JIS", undef: :replace).bytes)
            r << ([0xF0, 0x40].pack("C*").force_encoding("Shift_JIS").encode("EUC-JP") rescue
                  [$!.class.to_s, $!.message])
            r << ([0xA1, 0x41].pack("C*").force_encoding("EUC-JP")
                    .encode("Shift_JIS", invalid: :replace).bytes)
            "##,
    );
    // Errors name the two encodings themselves: this conversion
    // has no UTF-8 hop to blame, and `convpath` says so.
    crate::tests::run_test_once(
        r##"
            ec = Encoding::Converter.new("EUC-JP", "Shift_JIS")
            d = "".dup
            s = [0x8F, 0xA1, 0xA1].pack("C*").force_encoding("EUC-JP")
            r = [ec.primitive_convert(s, d),
                 ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }]
            r << Encoding::Converter.new("EUC-JP", "Shift_JIS").convpath.map { |x| x.map(&:name) }
            r << Encoding::Converter.new("EUC-JP", "Windows-31J").convpath.map { |x| x.map(&:name) }
            "##,
    );
    // Windows-31J is not in it — CRuby pivots that pair, so the
    // row-13 cell that Shift_JIS reaches is undefined there.
    crate::tests::run_test_once(
        r##"
            [["EUC-JP", "Windows-31J"], ["Windows-31J", "EUC-JP"],
             ["Shift_JIS", "Windows-31J"]].flat_map do |a, b|
              [[0xA1, 0xA1], [0xAD, 0xA1], [0xF6, 0xAF]].map do |b1, b2|
                s = [b1, b2].pack("C*").force_encoding(a)
                (s.encode(b).bytes rescue $!.class.to_s)
              end
            end
            "##,
    );
    // Malformed input on the direct path: which bytes the run
    // covers, and which are read again rather than swallowed with
    // it. `\x80` and `\xFD` are left out — those never begin a
    // Shift_JIS sequence, and the run they report is #1546, which
    // the pivoted paths get wrong in the same way.
    crate::tests::run_test_once(
        r##"
            [[0xA1, 0x41], [0xA1, 0x20], [0xA1, 0xFF], [0x8E, 0x41], [0x8E, 0xFF],
             [0x8F, 0xA1], [0x8F, 0x41], [0xA1]].map do |b|
              s = b.pack("C*").force_encoding("EUC-JP")
              [(s.encode("Shift_JIS") rescue [$!.class.to_s, $!.message]),
               s.encode("Shift_JIS", invalid: :replace, undef: :replace).bytes]
            end
            "##,
    );
    crate::tests::run_test_once(
        r##"
            [[0x81, 0x20], [0x81, 0x7F], [0x81, 0xFD], [0x81]].map do |b|
              s = b.pack("C*").force_encoding("Shift_JIS")
              [(s.encode("EUC-JP") rescue [$!.class.to_s, $!.message]),
               s.encode("EUC-JP", invalid: :replace, undef: :replace).bytes]
            end
            "##,
    );
    // The same through the converter, where an incomplete tail is
    // the next call's to finish rather than an error.
    crate::tests::run_test_once(
        r##"
            [[0xA1, 0x41], [0x8F, 0xA1], [0xA1]].map do |b|
              ec = Encoding::Converter.new("EUC-JP", "Shift_JIS")
              s = b.pack("C*").force_encoding("EUC-JP")
              d = "".dup
              r = [ec.primitive_convert(s, d, nil, nil, partial_input: true), s.bytes, d.bytes]
              ec2 = Encoding::Converter.new("EUC-JP", "Shift_JIS")
              s2 = b.pack("C*").force_encoding("EUC-JP")
              d2 = "".dup
              r << ec2.primitive_convert(s2, d2) << s2.bytes << d2.bytes
              r << ec2.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }
            end
            "##,
    );
    // A capped destination and a split call behave as everywhere
    // else.
    crate::tests::run_test_once(
        r##"
            r = []
            [0, 1, 2, 3].each do |cap|
              ec = Encoding::Converter.new("EUC-JP", "Shift_JIS")
              s = [0xF6, 0xAF].pack("C*").force_encoding("EUC-JP")
              d = "".dup
              steps = []
              8.times do
                x = ec.primitive_convert(s, d, nil, cap)
                steps << [x, d.bytes.dup]
                break if x == :finished
              end
              r << [cap, steps]
            end
            ec2 = Encoding::Converter.new("EUC-JP", "Shift_JIS")
            d2 = "".dup
            a = ec2.primitive_convert([0xF6].pack("C*").force_encoding("EUC-JP"), d2,
                                      nil, nil, partial_input: true)
            b = ec2.primitive_convert([0xAF].pack("C*").force_encoding("EUC-JP"), d2)
            r << [a, b, d2.bytes]
            "##,
    );
}

#[test]
fn converter_fills_a_capped_destination_to_the_byte() {
    // CRuby fills the destination byte by byte and holds the rest
    // of that character's output for the next call, so a cap of 1
    // takes a two-byte character apart (#1532).
    crate::tests::run_test_once(
        r##"
            ["EUC-JP", "UTF-16BE", "UTF-32BE", "GBK"].flat_map do |dst|
              [1, 2, 3].map do |cap|
                ec = Encoding::Converter.new("UTF-8", dst)
                s = "あい".dup
                d = "".dup
                steps = []
                12.times do
                  r = ec.primitive_convert(s, d, nil, cap)
                  steps << [r, d.bytes.dup, s.bytesize]
                  break if r == :finished
                end
                [dst, cap, steps]
              end
            end
            "##,
    );
    // The character the cap stopped at is converted once: its
    // output is held, not its source re-read. A destination whose
    // encoder will not write into a buffer that tight made no
    // progress at all before this, so a caller looping to
    // `:finished` never got there.
    crate::tests::run_test_once(
        r##"
            ["GBK", "EUC-KR", "Shift_JIS", "EUC-JP"].map do |dst|
              ec = Encoding::Converter.new("UTF-8", dst)
              s = "éé".dup
              d = "".dup
              steps = []
              12.times do
                r = (ec.primitive_convert(s, d, nil, 2) rescue break steps << $!.class.to_s)
                steps << [r, d.bytesize, s.bytesize]
                break if r == :finished
              end
              [dst, steps, d.bytes]
            end
            "##,
    );
    // A cap that is not actually binding is an ordinary finish,
    // whatever the codec says about headroom.
    crate::tests::run_test_once(
        r##"
            ["GBK", "EUC-JP", "UTF-16BE"].flat_map do |dst|
              [4, 5, 8].map do |cap|
                ec = Encoding::Converter.new("UTF-8", dst)
                s = "éé".dup
                d = "".dup
                [dst, cap, ec.primitive_convert(s, d, nil, cap), d.bytesize, s.bytesize]
              end
            end
            "##,
    );
    // The held output goes out before anything new is converted,
    // and counts against the next call's cap — including when the
    // caller changes it.
    crate::tests::run_test_once(
        r##"
            ec = Encoding::Converter.new("UTF-8", "UTF-32BE")
            s = "ab".dup
            d = "".dup
            r = []
            r << ec.primitive_convert(s, d, nil, 3) << d.bytes.dup
            r << ec.primitive_convert(s, d, nil, 1) << d.bytes.dup
            r << ec.primitive_convert(s, d, nil, 100) << d.bytes.dup
            r << s.bytesize
            "##,
    );
}

#[test]
fn converter_undef_replace_through_the_codec_pair() {
    // The branches that map the pivot themselves substitute
    // character by character; the codec pair returned the
    // undefined conversion instead, so `#primitive_convert`
    // raised where `#convert` replaced (#1542).
    crate::tests::run_test_once(
        r##"
            ["EUC-KR", "Big5"].flat_map do |dst|
              ["aéb", "éé", "\u{1F600}x"].map do |t|
                ec = Encoding::Converter.new("UTF-8", dst, undef: :replace)
                s = t.dup
                d = "".dup
                [ec.primitive_convert(s, d), s.bytes, d.bytes]
              end
            end
            "##,
    );
    // A replacement of the caller's choosing, and one that has to
    // fit where the character it stands for did not.
    crate::tests::run_test_once(
        r##"
            ec = Encoding::Converter.new("UTF-8", "EUC-KR", undef: :replace)
            ec.replacement = "!"
            s = "aéb".dup
            d = "".dup
            r = [ec.primitive_convert(s, d), s.bytes, d.bytes]
            r << (0..4).map do |cap|
              e2 = Encoding::Converter.new("UTF-8", "EUC-KR", undef: :replace)
              ss = "aéb".dup
              dd = "".dup
              [cap, e2.primitive_convert(ss, dd, nil, cap), ss.bytes, dd.bytes]
            end
            "##,
    );
}

#[test]
fn converter_reports_an_unconvertible_character_over_a_full_destination() {
    // A full destination is not why the encoder stopped if the
    // character it stopped at has no cell there at all — CRuby
    // reports that undefined conversion in the same call (#1533).
    // EUC-KR and Big5 reach it through the codec pair, where the
    // cap hides the answer; the branches that map the pivot
    // themselves already decided it in this order.
    crate::tests::run_test_once(
        r##"
            [["EUC-KR", "aéb"], ["Big5", "aéb"],
             ["Shift_JIS", "aéb"], ["US-ASCII", "aあb"],
             ["ISO-8859-1", "aあb"]].flat_map do |dst, text|
              [0, 1, 2].map do |cap|
                ec = Encoding::Converter.new("UTF-8", dst)
                s = text.dup
                d = "".dup
                [cap, ec.primitive_convert(s, d, nil, cap), s.bytes, d.bytes,
                 ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }]
              end
            end
            "##,
    );
    // With a replacement the character does have a cell, so the
    // cap is the answer again. Shift_JIS stands in for EUC-KR
    // here: the codec-pair path drops `undef: :replace` entirely,
    // which is #1542, not this.
    crate::tests::run_test_once(
        r##"
            [0, 1, 2, 3].map do |cap|
              ec = Encoding::Converter.new("UTF-8", "Shift_JIS", undef: :replace)
              s = "aéb".dup
              d = "".dup
              first = ec.primitive_convert(s, d, nil, cap)
              [first, s.bytes, d.bytes, ec.primitive_convert(s, d, nil, 100), d.bytes]
            end
            "##,
    );
}

#[test]
fn converter_destination_cap_through_a_pivot_encoding() {
    // A UTF-16 / UTF-32 source is decoded to a UTF-8 pivot before
    // anything is converted, so the destination cap is felt in
    // pivot bytes and has to be mapped back to source units —
    // two per UTF-16 code unit, four per UTF-32 character (#1511).
    crate::tests::run_test_once(
        r##"
            [["UTF-16BE", 3], ["UTF-16BE", 5], ["UTF-32LE", 2], ["UTF-32LE", 6]].map do |src, cap|
              ec = Encoding::Converter.new(src, "EUC-JP")
              s = "あabc".encode(src).dup
              d = "".dup
              first = ec.primitive_convert(s, d, nil, cap)
              mid = [s.bytes, d.bytes]
              [first, mid, ec.primitive_convert(s, d, nil, 200), s.bytes, d.bytes]
            end
            "##,
    );
    // A UTF-16 / UTF-32 *destination* is built here rather than by
    // a codec, and counts its cap in destination bytes. CRuby
    // fills the last bytes of the buffer with the front of the
    // character that did not fit (#1532), so only the drained end
    // state is compared.
    crate::tests::run_test_once(
        r##"
            [["UTF-16LE", 3], ["UTF-32BE", 6]].map do |dst, cap|
              ec = Encoding::Converter.new("UTF-8", dst)
              s = "あabc".dup
              d = "".dup
              first = ec.primitive_convert(s, d, nil, cap)
              [first, ec.primitive_convert(s, d, nil, 200), s.bytes, d.bytes]
            end
            "##,
    );
}

#[test]
fn converter_single_byte_source_cap() {
    // A single-byte-table *source* builds the pivot itself and
    // hands it to the ordinary path, so a cap comes back measured
    // in pivot characters and has to be counted back to the one
    // source byte each of them came from (#1511).
    //
    // Cap 2 is left out: it falls inside `à`'s two UTF-8 bytes,
    // where CRuby writes the first of them and we stop on the
    // character boundary (#1532).
    crate::tests::run_test_once(
        r##"
            [1, 3, 4].map do |cap|
              ec = Encoding::Converter.new("ISO-8859-1", "UTF-8")
              s = "aàbéc".encode("ISO-8859-1").dup
              d = "".dup
              first = ec.primitive_convert(s, d, nil, cap)
              mid = [s.bytes, d.bytes]
              [first, mid, ec.primitive_convert(s, d, nil, 200), s.bytes, d.bytes]
            end
            "##,
    );
}

#[test]
fn converter_capped_destination_with_no_source_buffers_everything() {
    // A `nil` source has nowhere to leave what the cap held back,
    // so all of it goes to the converter's pending buffer instead
    // of being dropped (#1511).
    crate::tests::run_test_once(
        r##"
            ec = Encoding::Converter.new("UTF-8", "EUC-JP")
            s = "あいう".dup
            d = "".dup
            first = ec.primitive_convert(s, d, nil, 2)
            second = ec.primitive_convert(nil, d, nil, 3)
            [first, second, s.bytes, d.bytes]
            "##,
    );
}

#[test]
fn converter_single_byte_destination_cap() {
    // A single-byte-table destination maps the pivot itself, one
    // byte per character, and has to report the cap in *source*
    // bytes — which a non-ASCII source does not count the same way
    // (#1511).
    crate::tests::run_test_once(
        r##"
            [1, 2, 3].map do |cap|
              ec = Encoding::Converter.new("UTF-8", "ISO-8859-1")
              s = "àéü".dup
              d = "".dup
              first = ec.primitive_convert(s, d, nil, cap)
              mid = [s.bytes, d.bytes]
              [first, mid, ec.primitive_convert(s, d, nil, 200), s.bytes, d.bytes]
            end
            "##,
    );
}

#[test]
fn converter_ascii_destination_with_a_wide_source() {
    // The US-ASCII / BINARY destination walks characters itself,
    // so both the cap and an unconvertible character have to be
    // translated back through the pivot to source bytes — which a
    // multi-byte source does not count one-for-one (#1511).
    crate::tests::run_test_once(
        r##"
            [["EUC-JP", "US-ASCII", 1, "abあc"],
             ["EUC-JP", "US-ASCII", nil, "abあc"],
             ["Shift_JIS", "BINARY", 1, "abあc"],
             ["ISO-8859-1", "US-ASCII", 1, "aébc"],
             ["ISO-8859-1", "US-ASCII", nil, "aébc"]].map do |src, dst, cap, text|
              ec = Encoding::Converter.new(src, dst)
              s = text.encode(src).dup
              d = "".dup
              first = ec.primitive_convert(s, d, nil, cap)
              [first, s.bytes, d.bytes,
               ec.primitive_errinfo.map { |x| x.is_a?(String) ? x.bytes : x }]
            end
            "##,
    );
}

#[test]
fn converter_stream_ends_on_an_empty_source() {
    // A `primitive_convert` that brings no source of its own says
    // the input has ended — `nil` and `""` alike. Every later call
    // answers `:finished` having converted nothing, and leaves
    // `src` alone (#1537).
    crate::tests::run_test_once(
        r##"
            [nil, ""].map do |empty|
              ec = Encoding::Converter.new("UTF-8", "EUC-JP")
              d = "".dup
              a = ec.primitive_convert(empty && empty.dup, d)
              s = "ab".dup
              b = ec.primitive_convert(s, d)
              [a, b, s.bytes, d.bytes,
               ec.primitive_errinfo, ec.last_error,
               (ec.convert("cd".dup) rescue [$!.class.to_s, $!.message])]
            end
            "##,
    );
    // `partial_input:` says more is merely not here yet: the
    // stream stays open, and the answer is `:source_buffer_empty`.
    crate::tests::run_test_once(
        r##"
            [nil, ""].map do |empty|
              ec = Encoding::Converter.new("UTF-8", "EUC-JP")
              d = "".dup
              a = ec.primitive_convert(empty && empty.dup, d, nil, nil, partial_input: true)
              b = ec.primitive_convert(empty && empty.dup, d, nil, nil, partial_input: true)
              s = "ab".dup
              c = ec.primitive_convert(s, d)
              [a, b, c, s.bytes, d.bytes]
            end
            "##,
    );
    // Whatever an earlier destination cap held back is still
    // converted by the call that ends the stream — it is the
    // *caller's* source that is empty, not the converter.
    crate::tests::run_test_once(
        r##"
            r = []
            [false, true].each do |partial|
              ec = Encoding::Converter.new("UTF-8", "EUC-JP")
              d = "".dup
              a = ec.primitive_convert("あab".dup, d, nil, 2)
              b = ec.primitive_convert("".dup, d, nil, 100, partial_input: partial)
              s = "zz".dup
              c = ec.primitive_convert(s, d, nil, 100)
              r << [a, b, c, s.bytes, d.bytes]
            end
            r
            "##,
    );
    // `#finish` ends it the same way, and the destination is still
    // truncated to `dst_offset` and re-tagged by a call that comes
    // after the end.
    crate::tests::run_test_once(
        r##"
            ec = Encoding::Converter.new("UTF-8", "EUC-JP")
            r = [ec.finish.bytes, ec.finish.bytes]
            s = "ab".dup
            r << ec.primitive_convert(s, "".dup) << s.bytes
            ec2 = Encoding::Converter.new("UTF-8", "EUC-JP")
            ec2.primitive_convert(nil, "".dup)
            d = "xyz".dup.force_encoding("UTF-8")
            r << ec2.primitive_convert("ab".dup, d, 1) << d.bytes << d.encoding.name
            r << (ec2.convert("ab".dup) rescue [$!.class.to_s, $!.message])
            "##,
    );
}

#[test]
fn converter_argument_errors_name_the_class() {
    // CRuby's `TypeError` names the class it could not convert;
    // ours said "expected String", and the destination's said
    // "nil" whatever was passed (#1537, found alongside).
    crate::tests::run_test_once(
        r##"
            ec = Encoding::Converter.new("UTF-8", "EUC-JP")
            [42, :ab, [1], nil].map do |bad|
              [(ec.primitive_convert(bad, "".dup) rescue [$!.class.to_s, $!.message]),
               (ec.primitive_convert("a".dup, bad) rescue [$!.class.to_s, $!.message]),
               (ec.convert(bad) rescue [$!.class.to_s, $!.message])]
            end
            "##,
    );
}

#[test]
fn converter_ascii_destination_leaves_the_rest_in_src() {
    // The US-ASCII / BINARY destination has no codec of its own,
    // and used to report the whole source as consumed however far
    // it actually got — losing everything after an error or a
    // destination cap (#1511).
    crate::tests::run_test_once(
        r##"
            r = []
            ["US-ASCII", "BINARY"].each do |dst|
              ec = Encoding::Converter.new("UTF-8", dst)
              s = "aéb".dup
              d = "".dup
              r << [ec.primitive_convert(s, d), s.bytes, d.bytes]
              ec = Encoding::Converter.new("UTF-8", dst)
              s = "ab\xFF\xFEcd".dup
              d = "".dup
              r << [ec.primitive_convert(s, d), s.bytes, d.bytes]
              ec = Encoding::Converter.new("UTF-8", dst)
              s = "glark".dup
              d = "".dup
              r << [ec.primitive_convert(s, d, nil, 1), s.dup, d.dup]
              r << [ec.primitive_convert(s, d, nil, 100), s.dup, d.dup]
            end
            r
            "##,
    );
}

#[test]
fn utf8_mac_converts_rather_than_renames() {
    // `UTF8-MAC` used to be an alias of UTF-8, so a conversion
    // into it handed back the composed bytes it was given. It is
    // now Apple's HFS+ form: canonically decomposed, minus the
    // codepoints the table keeps (#1562).
    crate::tests::run_test_once(
        r##"
            r = []
            r << "が".encode("UTF8-MAC").bytes
            r << "が".encode("UTF8-MAC").encoding.name
            r << "が".dup.force_encoding("UTF8-MAC").encode("UTF-8").bytes
            # The singletons the table keeps composed, where NFC/NFD
            # would move them.
            r << ["Å", "Ω", "豈"].map { |c| c.encode("UTF8-MAC").bytes }
            # Two marks on one base come back in canonical order.
            r << "ṩ".encode("UTF8-MAC").codepoints
            # Through a third encoding: the pivot is UTF-8 both ways.
            r << "が".encode("UTF8-MAC").encode("EUC-JP").bytes
            r << "が".encode("EUC-JP").encode("UTF8-MAC").bytes
            r
            "##,
    );
}

#[test]
fn utf8_mac_is_its_own_encoding_not_an_alias_of_utf8() {
    // Its bytes are UTF-8's, so every read path treats it alike —
    // but CRuby calls the two incompatible encodings, and mixing
    // them raises wherever it would for any other pair (#1562).
    crate::tests::run_test_once(
        r##"
            m = "abcé".dup.force_encoding("UTF8-MAC")
            u = "é"
            r = [m.length, m.chars.size, m.valid_encoding?, m.ascii_only?,
                 m.upcase, m.upcase.encoding.name, m.succ, m[3].encoding.name,
                 m.dup.concat(0x1E69).bytes, Marshal.dump(m).bytes,
                 Marshal.load(Marshal.dump(m)).encoding.name]
            # `sub` / `gsub` with a replacement of the other variant
            # is left out: their `&str` path settles the encoding per
            # piece and does not yet tell the two apart (#1562).
            [lambda { m =~ /#{u}/ }, lambda { m.match(/#{u}/) },
             lambda { m.match?(/#{u}/) }, lambda { m.split(/#{u}/) },
             lambda { m.sub(u, "z") }, lambda { m.gsub(u, "z") },
             lambda { m.end_with?(u) }, lambda { m.index(u) },
             lambda { m + u }, lambda { m.unicode_normalize(:nfc) },
             lambda { [m, u].join }, lambda { m.center(8, u) },
             # ...while an ASCII-only argument stays compatible.
             lambda { m.end_with?("cé".dup.force_encoding("UTF8-MAC")) },
             lambda { m.sub("a", "z") }].each do |f|
              r << (begin; f.call; rescue => e; e.class.to_s; end)
            end
            r
            "##,
    );
}

#[test]
fn a_bom_dummy_source_reads_the_bom_it_was_written_with() {
    // `UTF-16` and `UTF-32` worked as a destination and not as a
    // source, so a round trip through either raised
    // `ConverterNotFoundError` — `dummy_wide_target` had no
    // matching source half (#1585).
    crate::tests::run_test_once(
        r##"
            s = "aあb"
            %w[UTF-16 UTF-32].map do |e|
              enc = s.encode(e)
              wide = e.sub("UTF", "UTF")
              le = (e == "UTF-16" ? [0xFF,0xFE] : [0xFF,0xFE,0,0]).pack("C*") +
                   s.encode(wide + "LE").b
              le.force_encoding(e)
              nb = s.encode(e + "BE").b.dup.force_encoding(e)
              [enc.b.bytes,
               # the BOM picks the endianness and is consumed...
               (begin; enc.encode("UTF-8").codepoints; rescue => x; [x.class.to_s, x.message]; end),
               (begin; le.encode("UTF-8").codepoints; rescue => x; [x.class.to_s, x.message]; end),
               # ...and without one the source is ill-formed, named by
               # its first code unit as the dummy encoding's own.
               (begin; nb.encode("UTF-8").codepoints; rescue => x; [x.class.to_s, x.message]; end),
               # a truncated first unit is incomplete rather than invalid
               (begin
                  enc.b.bytes.first(1).pack("C*").dup.force_encoding(e).encode("UTF-8")
                rescue => x
                  [x.class.to_s, x.message, x.incomplete_input?]
                end),
               # and it still converts onward past the pivot
               (begin; enc.encode("EUC-JP").bytes; rescue => x; x.class.to_s; end)]
            end
            "##,
    );
}

#[test]
fn invalid_replace_is_honoured_for_a_us_ascii_source() {
    // US-ASCII has no `encoding_rs` codec, no single-byte table and
    // no `mbc_walker`, so none of the three paths that honour
    // `invalid:` covered it: it raised whatever the caller asked
    // for, and the destinations with no codec of their own copied
    // the offending byte through (#1570).
    crate::tests::run_test_once(
        r##"
            s = "a\x80b".dup.force_encoding("US-ASCII")
            r = [s.valid_encoding?, s.scrub("?")]
            ["UTF-8", "EUC-JP", "US-ASCII", "ASCII-8BIT", "UTF-16BE"].each do |d|
              r << (begin; s.encode(d, invalid: :replace).bytes; rescue => e; e.class.to_s; end)
            end
            r << s.encode("UTF-8", invalid: :replace, replace: "!").bytes
            # ...while a source that is merely ill-formed still raises
            # without the option, with the message it already had.
            r << (begin; s.encode("UTF-8"); rescue => e; [e.class.to_s, e.message]; end)
            r
            "##,
    );
}

#[test]
fn the_replacement_follows_the_encoding_it_is_inserted_in() {
    // `U+FFFD` or `"?"` is decided by a table of encoding *names*,
    // asked about the encoding the last transcoder inserts into.
    // Resolving it against the UTF-8 pivot rather than the
    // destination gave `UTF8-MAC` the `U+FFFD` that only UTF-8 and
    // the wide forms take, and the endianness-less dummies took
    // `"?"` where their big-endian form takes `U+FFFD` (#1571).
    crate::tests::run_test_once(
        r##"
            s = "a\xffb".dup.force_encoding("UTF-8")
            dsts = %w[UTF-8 UTF8-MAC CESU-8 EUC-JP Shift_JIS US-ASCII ASCII-8BIT
                      UTF-16BE UTF-16LE UTF-32BE UTF-32LE UTF-16 UTF-32
                      UCS-2BE UCS-4BE ISO-8859-1 Windows-31J]
            r = dsts.map do |d|
              [d, (begin; s.encode(d, invalid: :replace).b.bytes; rescue => e; e.class.to_s; end)]
            end
            # `Converter#replacement` keeps the same string, and CRuby
            # holds it in the encoding it is inserted in rather than in
            # the destination — UTF-8 even for a UTF-16BE destination.
            # CESU-8 and the two BOM dummies are left out:
            # `Encoding::Converter` does not take them as destinations
            # yet although `String#encode` does, which is its own gap.
            r << (dsts - %w[CESU-8 UTF-16 UTF-32]).map do |d|
              [d, (begin
                     ec = Encoding::Converter.new("UTF-8", d)
                     [ec.replacement.b.bytes, ec.replacement.encoding.name]
                   rescue => e
                     e.class.to_s
                   end)]
            end
            # The same-encoding scrub asks the source's own name, so
            # CESU-8 takes "?" although a conversion *into* it does not.
            r << "\xf0".dup.force_encoding("CESU-8").encode("CESU-8", invalid: :replace).b.bytes
            r << "\xff".dup.force_encoding("UTF-8").encode("UTF-8", invalid: :replace).b.bytes
            r
            "##,
    );
}

#[test]
fn a_conversion_past_the_pivot_names_the_destination_it_was_given() {
    // `UTF8-MAC` and CESU-8 convert through UTF-8, so a source
    // that cannot reach the pivot fails on the first of two hops —
    // which CRuby spells out, naming the destination the caller
    // asked for. A source that *is* UTF-8 reaches the pivot by
    // doing nothing, so only this notices that its bytes are
    // broken (#1562).
    //
    // `#destination_encoding_name` is the failing hop's, which is
    // the pivot: reading the whole tail of the message answered
    // "UTF-8 to UTF8-MAC" — a pre-existing misparse, wrong the
    // same way for `"\xC3\xA9".b.encode("UTF-16BE")`.
    crate::tests::run_test_once(
        r##"
            [["\xff".b, "ASCII-8BIT"], ["\xff".dup.force_encoding("UTF-8"), "UTF-8"],
             ["\x80\x40".dup.force_encoding("EUC-JP"), "EUC-JP"]].map do |s, n|
              ["UTF8-MAC", "CESU-8", "UTF-8", "UTF-16BE"].map do |d|
                begin
                  [n, d, s.encode(d).bytes]
                rescue => e
                  [n, d, e.class.to_s, e.message,
                   e.destination_encoding_name, e.source_encoding_name]
                end
              end
            end
            "##,
    );
}

#[test]
fn cesu8_spells_the_astral_planes_as_surrogate_pairs() {
    // UTF-8's own four-byte sequence is invalid here and a pair of
    // three-byte surrogate halves is one character, so CESU-8 needs
    // a byte walk and a codec of its own rather than UTF-8's
    // (#1562).
    crate::tests::run_test_once(
        r##"
            r = []
            r << "\u{1F600}".encode("CESU-8").bytes
            r << ["\u{1F600}".encode("CESU-8").length,
                  "\u{1F600}".encode("CESU-8").bytesize,
                  "\u{1F600}".encode("CESU-8").encoding.name]
            r << "\u{1F600}".encode("CESU-8").encode("UTF-8").bytes
            # Below U+10000 the bytes are UTF-8's, unchanged.
            r << "abcéあ".encode("CESU-8").bytes
            # Through a third encoding.
            r << "あ".encode("CESU-8").encode("EUC-JP").bytes
            r << "あ".encode("EUC-JP").encode("CESU-8").bytes
            r << (begin; "\u{1F600}".encode("CESU-8").encode("EUC-JP"); rescue => e; e.class.to_s; end)
            r
            "##,
    );
}

#[test]
fn cesu8_reports_its_own_ill_formed_runs() {
    // The run a message quotes is the well-formed prefix, and the
    // byte after it is handed back to be read again — except when
    // the lead byte started nothing at all (#1562).
    crate::tests::run_test_once(
        r##"
            [[0x41,0xF0,0x9F,0x98,0x80,0x42],
             [0x41,0xED,0xA0,0xBD,0x42],
             [0x41,0xED,0xA0,0xBD],
             [0x41,0xED,0xA0],
             [0x41,0xED,0xB0,0x80,0x42],
             [0x41,0x80,0x42],
             [0x41,0xE3,0x81],
             [0x41,0xE3,0x81,0x42],
             [0x41,0xC2],
             [0x41,0xED,0xA0,0xBD,0xED,0x9F,0xBF,0x42]].map do |b|
              s = b.pack("C*").dup.force_encoding("CESU-8")
              begin
                [s.valid_encoding?, s.scrub("?"), s.encode("UTF-8").bytes]
              rescue Encoding::InvalidByteSequenceError => e
                [s.valid_encoding?, s.scrub("?"), e.message,
                 e.error_bytes.bytes, e.readagain_bytes&.bytes, e.incomplete_input?]
              end
            end
            "##,
    );
}

#[test]
fn the_names_that_stand_for_a_setting_name_what_it_holds() {
    // `"locale"`, `"external"` and `"filesystem"` are references to
    // an encoding, not encodings: CRuby keeps them in its encoding
    // table as aliases it re-points whenever the setting behind
    // them moves. monoruby had them in a table that answered UTF-8
    // outright, so every resolver but `Encoding.find` and
    // `force_encoding` disagreed with the interpreter's own
    // setting. Asserted against `Encoding.find` rather than against
    // a name, so the answer does not depend on the locale the test
    // runs under (#1575).
    run_test_once(
        r#"
              names = %w[locale external filesystem LOCALE External]
              [
                names.map { |n| "abc".encode(n).encoding == Encoding.find(n) },
                names.map { |n| "abc".encode("UTF-8", n).encoding.name },
                names.map { |n| Encoding::Converter.new("UTF-16BE", n).destination_encoding == Encoding.find(n) },
                names.map { |n| "abc".dup.force_encoding(n).encoding == Encoding.find(n) },
                (require "stringio"
                 io = StringIO.new
                 io.set_encoding("locale")
                 io.external_encoding == Encoding.find("locale")),
                # The names resolve through `#to_str` coercion too,
                # which reaches the resolver by a different route than
                # a String argument does.
                (o = Object.new
                 def o.to_str = "locale"
                 ["abc".dup.force_encoding(o).encoding == Encoding.find("locale"),
                  String.new("abc", encoding: o).encoding == Encoding.find("locale")]),
                # `"internal"` is the one of the four that can name
                # nothing at all: with no `default_internal` CRuby never
                # registered the alias, so the converters call the name
                # unknown where `rb_to_encoding` still falls back to
                # BINARY.
                [Encoding.find("internal"),
                 ("abc".encode("internal") rescue $!.class.name),
                 (Encoding::Converter.new("UTF-8", "internal") rescue $!.class.name),
                 "abc".dup.force_encoding("internal").encoding.name],
              ]
            "#,
    );
}

#[test]
fn a_conversion_to_the_default_external_encoding_can_fail() {
    // The row that bites in #1575: under a US-ASCII default
    // external, `"\u00e9".encode("locale")` is a conversion CRuby
    // refuses because the target cannot hold the character, and it
    // silently succeeded — returning the string labelled UTF-8.
    // The settings are assigned here rather than read, so this
    // holds whatever locale the test runs under.
    run_test_once(
        r#"
              Encoding.default_external = Encoding::US_ASCII
              a = [
                %w[external filesystem].map { |n| "abc".encode(n).encoding.name },
                %w[external filesystem].map { |n| ("\u00e9".encode(n) rescue $!.message) },
                %w[external filesystem].map { |n| "abc".dup.force_encoding(n).encoding.name },
              ]
              Encoding.default_external = Encoding::EUC_JP
              b = [
                %w[external filesystem].map { |n| "\u3042".encode(n).bytes },
                Encoding::Converter.new("UTF-8", "external").destination_encoding.name,
              ]
              # `"internal"` resolves once there is a `default_internal`
              # for it to name — CRuby registers the alias on the
              # assignment.
              Encoding.default_internal = Encoding::EUC_JP
              c = [
                "abc".encode("internal").encoding.name,
                Encoding::Converter.new("UTF-8", "internal").destination_encoding.name,
                Encoding.find("internal").name,
              ]
              Encoding.default_internal = nil
              [a, b, c]
            "#,
    );
}

#[test]
fn a_broken_utf8_mac_source_replaces_where_its_decoder_is() {
    // `from_UTF8_MAC` keeps the cluster it is composing to itself
    // until the next starter arrives, so a bad byte reaches the
    // output before it — which is why every destination past the
    // pivot sees the replacement one character early, and the
    // pivot itself, the one destination that conversion reaches in
    // a single transcoder, does not. The character follows the
    // same rule from the other side: that single hop inserts into
    // `UTF8-MAC`, which CRuby does not spell `U+FFFD` for, so it
    // is `"?"` where the two-hop conversions answer for their own
    // destination (#1577).
    run_test_once(
        r#"
              def mac(s) = s.dup.force_encoding("UTF8-MAC")
              [
                %w[UTF-8 CESU-8 EUC-JP Shift_JIS US-ASCII ISO-8859-1 UTF-16BE ASCII-8BIT].map { |d|
                  mac("a\xffb").encode(d, invalid: :replace).bytes },
                # One character back, not to the front of the string.
                ["abc\xffd", "ab\xffcd", "\xffab", "ab\xff", "a\xff\xffb", "a\xc3"].map { |b|
                  [mac(b).encode("EUC-JP", invalid: :replace).bytes,
                   mac(b).encode("UTF-8", invalid: :replace).bytes] },
                # The held cluster is still open, so a mark after the
                # bad byte joins it where a second transcoder follows,
                # and does not where the pivot is the destination.
                ["a\u0301\xffb", "a\xff\u0301b", "a\u0301b\xff"].map { |b|
                  [mac(b).encode("EUC-JP", invalid: :replace).bytes,
                   mac(b).encode("UTF-8", invalid: :replace).bytes] },
                # `undef:` is the other half of the conversion, and is
                # reported where it happens.
                [mac("a\u00e9b").encode("US-ASCII", undef: :replace).bytes,
                 mac("a\xff\u00e9b").encode("US-ASCII", invalid: :replace, undef: :replace).bytes,
                 mac("a\xffb").encode("EUC-JP", invalid: :replace, replace: "!").bytes],
                # Nothing is held after a character no mark can attach
                # to — CRuby's table is the Basic Multilingual Plane —
                # so a bad byte after an astral character comes out
                # behind it.
                ["\u{1F600}\xffb", "a\u{1F600}\xffb", "\u{1F600}\u0301\xffb"].map { |b|
                  [mac(b).encode("UTF-16BE", invalid: :replace).bytes,
                   mac(b).encode("UTF-8", invalid: :replace).bytes] },
                # An empty replacement drops the bad byte and nothing
                # else, at either end of the rule.
                [mac("a\xffb").encode("EUC-JP", invalid: :replace, replace: "").bytes,
                 mac("a\xffb").encode("UTF-8", invalid: :replace, replace: "").bytes,
                 mac("\xff\xff\xff").encode("EUC-JP", invalid: :replace).bytes,
                 mac("").encode("EUC-JP", invalid: :replace).bytes],
              ]
            "#,
    );
}

#[test]
fn a_converter_inserts_in_the_encoding_its_last_step_writes() {
    // `Encoding::Converter#replacement` asks
    // `rb_econv_encoding_to_insert_output`, which answers with the
    // last transcoder's *source* encoding when that transcoder is
    // an `asciicompat_encoder` — `from_UTF8_MAC` is the only one
    // monoruby converts through. CESU-8 is the other half of the
    // same question from the destination side: a converter
    // inserting into it writes `U+FFFD`, although scrubbing a
    // CESU-8 string writes `"?"` (#1571, #1577).
    run_test_once(
        r#"
              [
                [["UTF8-MAC", "UTF-8"], ["UTF8-MAC", "EUC-JP"], ["UTF8-MAC", "UTF-16BE"],
                 ["UTF8-MAC", "CESU-8"], ["UTF-8", "CESU-8"], ["EUC-JP", "CESU-8"],
                 ["UTF-8", "UTF8-MAC"], ["UTF-8", "UTF-16BE"]].map { |a, b|
                  r = Encoding::Converter.new(a, b).replacement
                  [r.bytes, r.encoding.name] },
                # Scrubbing answers for the string's own encoding, and
                # CESU-8's own replacement is still "?".
                ["\xf0".dup.force_encoding("CESU-8").encode("CESU-8", invalid: :replace).bytes,
                 "\xf0".dup.force_encoding("CESU-8").scrub.bytes],
              ]
            "#,
    );
}

#[test]
fn a_streamed_broken_utf8_mac_source_adds_up_to_the_one_shot_one() {
    // The converter used to refuse the input outright — `invalid:
    // :replace` never reached a `UTF8-MAC` source at all. It
    // replaces now, and what it holds back between calls is
    // source rather than CRuby's converted output, so a chunk
    // boundary can fall in a different place; the bytes either
    // side of it are the same conversion (#1577).
    run_test_once(
        r#"
              def mac(s) = s.dup.force_encoding("UTF8-MAC")
              # In bytes, so that an empty chunk's answer cannot bring
              # an encoding of its own to the join.
              def drive(dst, *chunks)
                c = Encoding::Converter.new("UTF8-MAC", dst, invalid: :replace)
                chunks.flat_map { |b| c.convert(mac(b)).bytes } + c.finish.bytes
              end
              [
                [drive("EUC-JP", "a\xffb"), drive("EUC-JP", "a\xff", "b"),
                 drive("EUC-JP", "a", "\xffb"), drive("EUC-JP", "a", "\xff", "b"),
                 mac("a\xffb").encode("EUC-JP", invalid: :replace).bytes],
                [drive("UTF-8", "ab\xffcd"), drive("UTF-8", "ab", "\xff", "cd"),
                 mac("ab\xffcd").encode("UTF-8", invalid: :replace).bytes],
                [drive("UTF-16BE", "a\xffb"),
                 mac("a\xffb").encode("UTF-16BE", invalid: :replace).bytes],
                # A mark in the next chunk still joins the cluster the
                # bad byte interrupted.
                [drive("EUC-JP", "a\xff", "\u0301b"),
                 mac("a\xff\u0301b").encode("EUC-JP", invalid: :replace).bytes],
                [drive("UTF-16BE", "\u{1F600}\xffb"), drive("UTF-16BE", "\u{1F600}", "\xffb"),
                 mac("\u{1F600}\xffb").encode("UTF-16BE", invalid: :replace).bytes],
                # A truncated character at a chunk end waits for the
                # rest of itself; at the end of the stream it is
                # ill-formed like any other.
                [drive("EUC-JP", "ab\xc3"), drive("EUC-JP", "ab\xc3", "\x81"),
                 mac("ab\xc3").encode("EUC-JP", invalid: :replace).bytes],
              ]
            "#,
    );
}

#[test]
fn a_capped_destination_keeps_what_a_utf8_mac_source_held_back() {
    // The cluster a `UTF8-MAC` source holds for a composition is
    // read ahead without being converted, so it has to be
    // buffered; it was being skipped along with the character
    // whose output the cap had already taken, and `"abcd"` came
    // back through a two-byte destination as `"abd"` (#1577).
    run_test_once(
        r#"
              def drain(src_enc, bytes, dst_enc, cap, rounds = 8)
                c = Encoding::Converter.new(src_enc, dst_enc, invalid: :replace)
                src = bytes.dup.force_encoding(src_enc)
                dst = String.new(encoding: dst_enc)
                out = []
                rounds.times { c.primitive_convert(src, dst, 0, cap); out << dst.bytes.dup; dst.clear }
                out.flatten
              end
              # A cap can stop inside a composed cluster, whose source
              # cannot be cut there — one cluster is one piece of the
              # pivot. `"a\u0301b\u0302c"` through a one-byte
              # destination used to hold the `b`'s output and convert
              # it again next call, and never got past it.
              nfd = "a\u0301b\u0302c".encode("UTF8-MAC")
              [
                [drain("UTF8-MAC", "abcd", "UTF-16BE", 2),
                 "abcd".encode("UTF-16BE").bytes],
                (1..4).map { |cap|
                  [drain("UTF8-MAC", nfd, "UTF-8", cap, 14),
                   drain("UTF8-MAC", nfd, "UTF-16BE", cap, 14)] },
                [nfd.encode("UTF-8").bytes, nfd.encode("UTF-16BE").bytes],
                [drain("UTF8-MAC", "ab\xffcd", "UTF-16BE", 2),
                 "ab\xffcd".dup.force_encoding("UTF8-MAC").encode("UTF-16BE", invalid: :replace).bytes],
                [drain("UTF-8", "abcd", "UTF-16BE", 3),
                 "abcd".encode("UTF-16BE").bytes],
              ]
            "#,
    );
}

#[test]
fn encoding_find_non_ascii_compatible_name() {
    run_test_once(
        r#"
            [(Encoding.find("utf-8".encode("utf-16be")) rescue $!.message),
             ("x".force_encoding("utf-8".encode("utf-32le")) rescue $!.message)]
            "#,
    );
}

/// `Encoding::Converter.new` with `xml:` / newline decorators: the
/// decorators are steps of the conversion, in `#inspect`, `#convpath`
/// and the output of `#convert` + `#finish` (#2682).
#[test]
fn converter_decorators_convert() {
    run_test_once(
        r#"
            conv = Encoding::Converter
            pairs = [%w[UTF-8 ISO-8859-1], %w[UTF-8 UTF-16LE], %w[UTF-8 ISO-2022-JP], %w[EUC-JP Shift_JIS], %w[UTF-16BE UTF-8], %w[UTF-8 IBM037]]
            opts = [{ xml: :text }, { xml: :attr }, { crlf_newline: true }, { cr_newline: true }, { lf_newline: true },
                    { universal_newline: true }, { xml: :attr, universal_newline: true }, { xml: :text, crlf_newline: true }]
            texts = ["a<\nb", "a\r\nb\rc\n", "<&>\"'", "a\r", "", "\r\r\n\n\r", "x\u3042\n<"]
            pairs.map { |s, d|
              opts.map { |o|
                c = conv.new(s, d, **o)
                [c.inspect, c.convpath.map { |x| x.is_a?(Array) ? x.map(&:to_s) : x }] +
                  texts.map { |t|
                    c = conv.new(s, d, **o)
                    begin
                      (c.convert(t.encode(s)) + c.finish).unpack1("H*")
                    rescue => e
                      e.class.to_s
                    end
                  }
              }
            }
            "#,
    );
}

/// The decorators keep their state across chunks: a CR waits for the
/// byte after it, the opening quote is written once (#2682).
#[test]
fn converter_decorators_chunked_input() {
    run_test_once(
        r#"
            conv = Encoding::Converter
            feed = ->(s, d, o, t) {
              c = conv.new(s, d, **o)
              t.encode(s).b.each_char.map { |ch| c.convert(ch.force_encoding(s)).unpack1("H*") }.push(c.finish.unpack1("H*")).join("|")
            }
            [
              feed.("UTF-8", "ISO-8859-1", { universal_newline: true }, "a\r\nb\rc\r"),
              feed.("UTF-8", "ISO-8859-1", { lf_newline: true }, "\r\r\n\r"),
              feed.("UTF-8", "ISO-8859-1", { crlf_newline: true }, "a\nb\r\n"),
              feed.("UTF-8", "ISO-8859-1", { xml: :attr }, "a<\"'&>b"),
              feed.("UTF-8", "ISO-8859-1", { xml: :attr, universal_newline: true }, "a\rb\r"),
              feed.("UTF-8", "ISO-2022-JP", { xml: :text, crlf_newline: true }, "a\u3042\n<\u3044"),
              feed.("UTF-8", "ISO-2022-JP", { xml: :attr }, "\u3042"),
              feed.("EUC-JP", "Shift_JIS", { xml: :text, cr_newline: true }, "\u3042\n&"),
              feed.("UTF-16LE", "UTF-8", { universal_newline: true, xml: :text }, "a\r\n<\r"),
              feed.("UTF-8", "UTF-16BE", { lf_newline: true }, "a\r\nb\r"),
              feed.("UTF-8", "IBM037", { xml: :text, crlf_newline: true }, "a<\n"),
            ]
            "#,
    );
}

/// `primitive_convert` on a decorated converter: `dst_bytesize`, errors
/// behind held output, `partial_input:`, integer flags (#2682).
#[test]
fn converter_decorators_primitive_convert() {
    run_test_once(
        r#"
            conv = Encoding::Converter
            drain = ->(s, d, o, t, cap, **kw) {
              c = o.is_a?(Hash) ? conv.new(s, d, **o) : conv.new(s, d, o)
              src = t.dup.force_encoding(s); dst = +""; rs = []
              60.times {
                r = c.primitive_convert(src, dst, nil, cap, **kw)
                rs << r
                break if r == :finished || r == :source_buffer_empty
              }
              [rs.chunk { |x| x }.map { |k, v| [k, v.size] }, dst.unpack1("H*"), c.primitive_errinfo[0]]
            }
            [
              drain.("UTF-8", "ISO-8859-1", { xml: :text }, "a<b", 1),
              drain.("UTF-8", "ISO-8859-1", { xml: :attr }, "a<b", 3),
              drain.("UTF-8", "ISO-8859-1", { universal_newline: true }, "a\r", 1),
              drain.("UTF-8", "ISO-8859-1", { universal_newline: true }, "ab", 1),
              drain.("UTF-8", "ISO-8859-1", { lf_newline: true }, "a\r\nb", 2),
              drain.("UTF-8", "ISO-8859-1", { crlf_newline: true }, "a\nb\n", 3),
              drain.("UTF-8", "US-ASCII", { xml: :attr, universal_newline: true }, "a<\nb", 1),
              drain.("UTF-8", "ISO-2022-JP", { xml: :text }, "\u3042\u3044", 1),
              drain.("UTF-8", "ISO-2022-JP", { xml: :text }, "a\r", 1),
              drain.("UTF-8", "ISO-2022-JP", { xml: :attr }, "", 1),
              drain.("UTF-8", "ISO-2022-JP", { xml: :attr }, "\u3042", 3),
              drain.("UTF-8", "UTF-16LE", { lf_newline: true }, "\u3042\u3044", 4),
              drain.("UTF-8", "IBM037", { universal_newline: true }, "a<\nb", 4),
              drain.("UTF-8", "ISO-8859-1", { xml: :text }, "a<\u3042>b", 2),
              drain.("UTF-8", "ISO-8859-1", { crlf_newline: true }, "a\n\xFFb\n", 1),
              drain.("UTF-8", "ISO-8859-1", { xml: :text }, "a<b", nil, partial_input: true),
              drain.("UTF-8", "ISO-8859-1", { xml: :attr, invalid: :replace }, "a\xFFb", 2),
              drain.("Big5", "UTF-8", { xml: :attr }, "\xA4\xFF", nil),
              drain.("UTF-8", "ISO-8859-1", conv::XML_ATTR_QUOTE_DECORATOR, "ab", 1),
              drain.("UTF-8", "ISO-8859-1", conv::CRLF_NEWLINE_DECORATOR | conv::INVALID_REPLACE | conv::UNDEF_REPLACE, "\n\u3042\xFF", 2),
            ]
            "#,
    );
}

/// Replacement text and `&#xHEX;` go in behind the decorators, and
/// `xml: :attr` escapes the apostrophe (#2682, #2911).
#[test]
fn converter_decorators_replacement() {
    run_test_once(
        r#"
            conv = Encoding::Converter
            run = ->(s, d, o, t) {
              c = o.is_a?(Hash) ? conv.new(s, d, **o) : conv.new(s, d, o)
              begin
                (c.convert(t.dup.force_encoding(s)) + c.finish).unpack1("H*")
              rescue => e
                [e.class.to_s, e.message]
              end
            }
            [
              run.("UTF-8", "ISO-8859-1", { xml: :text }, "a\u3042<\u{1F600}"),
              run.("UTF-8", "ISO-8859-1", { xml: :text, undef: :replace }, "a\u3042<"),
              run.("UTF-8", "ISO-8859-1", conv::XML_TEXT_DECORATOR, "a<"),
              run.("UTF-8", "ISO-8859-1", conv::XML_TEXT_DECORATOR | conv::UNDEF_REPLACE, "a\u3042<"),
              run.("UTF-8", "ISO-8859-1", conv::UNDEF_HEX_CHARREF, "a\u3042<"),
              run.("UTF-8", "ISO-8859-1", { xml: :text, invalid: :replace, replace: "<\n>" }, "a\xFF<"),
              run.("UTF-8", "ISO-8859-1", { crlf_newline: true, invalid: :replace, undef: :replace, replace: "\n" }, "a\xFF\n\u3042"),
              run.("UTF-8", "ISO-2022-JP", { xml: :text }, "\u3042\u00e9\u3044<"),
              run.("UTF-8", "ISO-2022-JP", { crlf_newline: true, undef: :replace, replace: "\u3044" }, "\u3042\u00e9\n"),
              run.("EUC-JP", "Shift_JIS", { xml: :text }, "\x8F\xB0\xA1<".b),
              run.("UTF-8", "UTF-16BE", { xml: :text, invalid: :replace }, "a\xFF<"),
              run.("UTF-8", "IBM037", { xml: :text }, "a\u3042<"),
              run.("UTF-8", "ISO-8859-1", { xml: :attr }, "a\xFF"),
              "<'\">&".encode("UTF-8", xml: :attr),
              "'".encode("UTF-16LE", xml: :attr).unpack1("H*"),
              "'".encode("ISO-8859-1", xml: :text),
            ]
            "#,
    );
}

/// A dummy `UTF-16` / `UTF-32` source that does not open with a BOM:
/// one refused code unit per call, replaced under `invalid: :replace`
/// (it used to be read for ever, or to panic: #2909).
#[test]
fn converter_dummy_wide_source_without_bom() {
    run_test_once(
        r#"
            conv = Encoding::Converter
            steps = ->(s, x, **po) {
              c = conv.new(s, "UTF-8"); src = x.b; rs = []
              6.times {
                d = +""
                r = c.primitive_convert(src, d, nil, nil, **po)
                rs << [r, src.unpack1("H*"), d.unpack1("H*"), c.primitive_errinfo[3]&.unpack1("H*")]
                break if r == :finished || r == :source_buffer_empty
              }
              rs
            }
            parts = ->(s, x, **o) {
              c = conv.new(s, "UTF-8", invalid: :replace, **o)
              x.b.each_char.map { |ch| c.convert(ch).unpack1("H*") }.push(c.finish.unpack1("H*")).join("|")
            }
            whole = ->(s, x) {
              c = conv.new(s, "UTF-8", invalid: :replace); src = x.b; d = +""
              [c.primitive_convert(src, d), src, d.unpack1("H*")]
            }
            [
              steps.("UTF-16", "a\x00b\x00"),
              steps.("UTF-16", "a\x00b\x00c", partial_input: true),
              steps.("UTF-16", "abc"),
              steps.("UTF-16", "a\x00\xFE\xFF\x00b"),
              steps.("UTF-32", "\x00\x00\x00a\x00\x00\xFE\xFF\x00\x00\x00b"),
              steps.("UTF-32", "abcde"),
              %w[UTF-16 UTF-32].map { |s|
                ["\xFE", "\xFE\xFF", "a", "a\x00b\x00c", "a\x00\xFE\xFF\x00b", "\xFF\xFEa\x00\x00\xD8b\x00"].map { |x|
                  [parts.(s, x), parts.(s, x, xml: :text), whole.(s, x)]
                }
              },
              %w[UTF-16LE UTF-32BE UTF-16BE].map { |s|
                ["\xFE", "\x00\xD8", "\x00\xD8a\x00", "abcde"].map { |x| [parts.(s, x), whole.(s, x)] }
              },
            ]
            "#,
    );
}

/// A capped ISO-2022-JP destination writes each character once (#2910).
#[test]
fn converter_iso2022jp_capped_destination() {
    run_test_once(
        r#"
            drain = ->(d, t, cap) {
              c = Encoding::Converter.new("UTF-8", d)
              src = t.dup; dst = +""; rs = []
              40.times {
                r = c.primitive_convert(src, dst, nil, cap)
                rs << [r, src.dup]
                break if r == :finished
              }
              [rs, dst.unpack1("H*")]
            }
            %w[ISO-2022-JP CP50221 ISO-2022-JP-KDDI].map { |d|
              [1, 3, 4, 5].map { |cap| [drain.(d, "ab\u3042cd", cap), drain.(d, "\u3042\u3044a", cap)] }
            }
            "#,
    );
}

/// Between two stateful encodings the reader and the writer are each in
/// a designation of their own: wherever a chunk ends, the escapes come
/// out as they do for the whole text (#2954).
#[test]
fn converter_between_stateful_encodings_in_chunks() {
    run_test_once(
        r#"
            encs = %w[ISO-2022-JP CP50221 CP50220 ISO-2022-JP-KDDI]
            opts = [{}, { invalid: :replace, undef: :replace }, { xml: :attr }]
            texts = [
              "a\e$B$\"$$\e(Bb",
              "\e(J\a\e$B0l\e(Bz",
              "\e$B$\"\e(Bx\e$B$$\e(B",
              "\e$B$\"",
            ]
            hex = ->(s) { s.unpack1("H*") }
            encs.product(encs, opts, texts).filter_map { |s, d, o, t|
              next if s == d
              splits = (0..t.size).map { |i|
                c = Encoding::Converter.new(s, d, **o)
                [c.convert(t[0, i]), c.convert(t[i..]), c.finish].map(&hex)
              }
              c = Encoding::Converter.new(s, d, **o)
              bytes = t.each_char.map { |b| hex.(c.convert(b)) } << hex.(c.finish)
              capped = [1, 3, 5].map { |cap|
                c = Encoding::Converter.new(s, d, **o)
                src = t.dup; out = "".b
                60.times {
                  dst = +""
                  r = c.primitive_convert(src, dst, nil, cap)
                  out << dst.b
                  break if r == :finished
                }
                hex.(out)
              }
              [s, d, o, splits, bytes, capped]
            }
            "#,
    );
}

/// An error between two stateful encodings leaves both designations as
/// they were, and a replacement is written in the writer's (#2954).
#[test]
fn converter_between_stateful_encodings_errors() {
    run_test_once(
        r#"
            pairs = [%w[ISO-2022-JP CP50221], %w[CP50221 ISO-2022-JP]]
            text = "a\e$B$\"\xff$$\e(Bb".b
            pairs.map { |s, d|
              c = Encoding::Converter.new(s, d)
              src = text.dup; steps = []
              10.times {
                dst = +""
                r = c.primitive_convert(src, dst)
                steps << [r, dst.unpack1("H*"), src.unpack1("H*")]
                break if r == :finished
              }
              replaced = [nil, "?", "\u3044"].map { |rep|
                o = { invalid: :replace }
                o[:replace] = rep if rep
                (0..text.size).map { |i|
                  c = Encoding::Converter.new(s, d, **o)
                  (c.convert(text.byteslice(0, i)) + c.convert(text.byteslice(i..)) + c.finish).unpack1("H*")
                }
              }
              [steps, replaced]
            }
            "#,
    );
}

/// `#insert_output` writes in the writer's designation, whatever the
/// reader is in, and the end of the stream closes it once (#2954).
#[test]
fn converter_insert_output_designation() {
    run_test_once(
        r#"
            [["ISO-2022-JP", "CP50221"], ["CP50221", "ISO-2022-JP"], ["EUC-JP", "ISO-2022-JP"]].flat_map { |s, d|
              [{}, { universal_newline: true }, { xml: :text }].flat_map { |o|
                ["!", "\u3044"].map { |ins|
                  text = s == "EUC-JP" ? "\xA4\xA2".b : "\e$B$\"".b
                  c = Encoding::Converter.new(s, d, **o)
                  dst = +""
                  c.primitive_convert(text, dst, nil, nil, partial_input: true)
                  c.insert_output(ins)
                  tail = s == "EUC-JP" ? "\xA4\xA4".b : "$$".b
                  [dst, c.convert(tail), c.finish].map { |x| x.unpack1("H*") }
                }
              }
            }
            "#,
    );
}

/// Corners of the decorated conversion: UTF-32 and IBM037 layouts, an
/// empty replacement, a CR held in front of a byte that is not ASCII,
/// what a `UTF8-MAC` source was holding when it met a bad byte, the
/// end of the input after an error, and a BOM that comes late in a
/// capped `UTF-16` / `UTF-32` stream (#2682, #2909).
#[test]
fn converter_decorators_corners() {
    run_test_once(
        r#"
            conv = Encoding::Converter
            run = ->(s, d, o, t) {
              c = conv.new(s, d, **o)
              begin
                (c.convert(t.dup.force_encoding(s)) + c.finish).unpack1("H*")
              rescue => e
                [e.class.to_s, e.message]
              end
            }
            loop_errors = ->(s, d, o, t, cap = nil) {
              c = conv.new(s, d, **o)
              src = t.dup.force_encoding(s); dst = +""; rs = []
              30.times {
                r = c.primitive_convert(src, dst, nil, cap)
                rs << r
                break if r == :finished
              }
              [rs, dst.unpack1("H*")]
            }
            [
              run.("UTF-8", "UTF-32LE", { xml: :text, crlf_newline: true }, "a<\n"),
              run.("UTF-8", "UTF-32BE", { xml: :attr, universal_newline: true }, "a\r\"\r\n"),
              run.("UTF-8", "ISO-8859-1", { universal_newline: true }, "a\r\u00e9\r"),
              run.("UTF-8", "ISO-8859-1", { xml: :text, invalid: :replace, replace: "" }, "a\xFF<"),
              run.("UTF-8", "IBM037", { xml: :text, invalid: :replace, replace: "" }, "a\xFF<\u00e9"),
              run.("UTF-8", "UTF-16LE", { xml: :text, invalid: :replace, replace: "" }, "a\xFF<"),
              run.("UTF-8", "IBM037", { xml: :attr, crlf_newline: true }, "\u00e9<\n\u00e9"),
              loop_errors.("UTF-8", "ISO-2022-JP", { xml: :text }, "\u3042\xFF"),
              loop_errors.("UTF-8", "ISO-2022-JP", { xml: :attr }, "\u3042\xFF<"),
              loop_errors.("UTF-8", "ISO-8859-1", { xml: :attr }, "a\xFF"),
              run.("UTF8-MAC", "ISO-8859-1", { xml: :text, undef: :replace }, "a\u3042<e\u0301>"),
              run.("UTF8-MAC", "ISO-8859-1", { crlf_newline: true, undef: :replace, invalid: :replace }, "a\n\u3042\xFFe\u0301\n"),
              run.("UTF8-MAC", "UTF-8", { xml: :text, invalid: :replace }, "e\u0301<\xFFa\u0301"),
              run.("UTF8-MAC", "ISO-8859-1", { xml: :text }, "a\u0301\u3042<"),
              loop_errors.("UTF8-MAC", "ISO-8859-1", { xml: :text }, "ab\u3042<e\u0301\u3044>"),
              [{ xml: :text }, { xml: :attr }, { universal_newline: true }].map { |o|
                ["\u3042\xE3", "\u3042\r\xE3"].map { |t|
                  c = conv.new("UTF-8", "ISO-2022-JP", **o)
                  dst = +""
                  rs = [c.primitive_convert(t.dup, dst, nil, nil, partial_input: true)]
                  3.times { rs << c.primitive_convert(+"", dst) }
                  [rs, dst.unpack1("H*")]
                }
              },
              %w[UTF-16 UTF-32].map { |s|
                ["a\x00\xFF\xFEb\x00", "abcd\xFF\xFE\x00\x00b\x00\x00\x00", "a\x00\xFE\xFF\x00b"].map { |x|
                  [3, 4, nil].map { |cap| loop_errors.(s, "UTF-8", { invalid: :replace }, x.b, cap) }
                }
              },
            ]
            "#,
    );
}

/// The helpers of the `fallback:` walk: where a source may be cut,
/// which character an error message names, and which encoding the
/// fallback's answer is written in (#2904).
#[test]
fn fallback_walk_helpers() {
    use super::{cut_points, error_char_of, fallback_text_encoding, reads_across_characters};
    use crate::value::Encoding as E;
    let enc = |n: &str| E::try_from_str(n).unwrap();
    // Characters, counted from where the walk stands.
    let s = "a\u{3042}b\u{3044}c".as_bytes();
    assert_eq!(cut_points(E::UTF8, s, 0, 2), vec![1, 4]);
    assert_eq!(cut_points(E::UTF8, s, 4, 16), vec![5, 8, 9]);
    assert_eq!(cut_points(E::UTF8, s, 9, 4), vec![9]);
    // A run of bytes that are no character is never cut inside.
    let bad = b"a\xff\xfe\xfdb";
    assert_eq!(cut_points(E::UTF8, bad, 0, 8), vec![1, 4, 5]);
    // The converter's idea of a character, where it differs from the
    // encoding's: Big5-UAO's transcoder takes 0xA0 as a lead byte.
    assert_eq!(cut_points(enc("Big5-UAO"), b"\xa0\x40a", 0, 8), vec![2, 3]);
    assert_eq!(
        cut_points(enc("UTF-16LE"), b"a\0\x42\x30", 0, 8),
        vec![2, 4]
    );

    assert_eq!(
        error_char_of("U+3042 from UTF-8 to US-ASCII"),
        Some(("\u{3042}".as_bytes().to_vec(), E::UTF8))
    );
    assert_eq!(
        error_char_of("\"\\x85@\" from Windows-31J to UTF-8"),
        Some((vec![0x85, 0x40], enc("Windows-31J")))
    );
    assert_eq!(
        error_char_of(
            "\"\\xEE\\xAC\\xA6\" to UTF8-DoCoMo in conversion from SJIS-KDDI to UTF8-KDDI to UTF8-DoCoMo"
        ),
        Some((vec![0xee, 0xac, 0xa6], enc("UTF8-KDDI")))
    );
    assert_eq!(error_char_of("no character here"), None);
    assert_eq!(error_char_of("U+ZZ from UTF-8 to US-ASCII"), None);

    assert_eq!(fallback_text_encoding(E::UTF8), E::UTF8);
    assert_eq!(fallback_text_encoding(enc("IBM037")), enc("ISO-8859-1"));
    assert_eq!(fallback_text_encoding(enc("UTF-16")), E::UTF8);
    assert_ne!(
        fallback_text_encoding(enc("ISO-2022-JP")),
        enc("ISO-2022-JP")
    );
    assert!(reads_across_characters(enc("ISO-2022-JP")));
    assert!(reads_across_characters(enc("UTF-16")));
    assert!(reads_across_characters(enc("UTF8-MAC")));
    assert!(!reads_across_characters(enc("UTF-16LE")));
    assert!(!reads_across_characters(enc("Shift_JIS")));
}

/// The pieces of the `xml:` decorators: the escapes over bytes, the
/// numeric reference, and the hops whose cells can be asked for
/// without running them (#2935).
#[test]
fn xml_decorator_helpers() {
    use super::{Holds, push_hex_charref, xml_escape_bytes};
    use crate::value::Encoding as E;
    use crate::value::transcode::XmlMode;
    let enc = |n: &str| E::try_from_str(n).unwrap();
    assert_eq!(
        xml_escape_bytes(b"a<&>\"'\x82\xa0", XmlMode::Text),
        b"a&lt;&amp;&gt;\"'\x82\xa0"
    );
    assert_eq!(
        xml_escape_bytes(b"a<&>\"'", XmlMode::Attr),
        b"a&lt;&amp;&gt;&quot;&apos;"
    );
    assert_eq!(xml_escape_bytes(b"", XmlMode::Attr), b"");

    let mut out = b"x".to_vec();
    push_hex_charref(&mut out, '\u{e9}');
    push_hex_charref(&mut out, '\u{1f600}');
    assert_eq!(out, b"x&#xE9;&#x1F600;");

    // Only the one hop out of UTF-8, into a destination whose cells
    // are a table or nothing above ASCII.
    let ascii = Holds::of(E::UTF8, E::UsAscii).unwrap();
    assert!(ascii.holds('a') && !ascii.holds('\u{e9}'));
    assert!(Holds::of(E::UTF8, E::Ascii8).is_some());
    let cp1252 = Holds::of(E::UTF8, enc("Windows-1252")).unwrap();
    assert!(cp1252.holds('\u{e9}') && cp1252.holds('\u{20ac}') && cp1252.holds('~'));
    assert!(!cp1252.holds('\u{81}') && !cp1252.holds('\u{3042}'));
    let cp1255 = Holds::of(E::UTF8, enc("Windows-1255")).unwrap();
    assert!(cp1255.holds('\u{fb2e}') && !cp1255.holds('\u{fb37}'));
    assert!(Holds::of(E::UTF8, enc("Shift_JIS")).is_none());
    assert!(Holds::of(E::UTF8, enc("UTF-16LE")).is_none());
    assert!(Holds::of(enc("Shift_JIS"), E::UsAscii).is_none());
    assert!(Holds::of(enc("UTF8-DoCoMo"), E::UsAscii).is_none());
}

/// What a converter's error names is the hop of CRuby's path that gave
/// up and the character as that hop read it; a carrier source into a
/// stateful destination closes the stream once, at the end; and no
/// path leads from an encoding to itself (#2901).
#[test]
fn converter_errors_name_the_hop_and_carrier_streams_stay_open() {
    run_test_once(
        r#"
            conv = Encoding::Converter
            err = ->(&b) {
              begin
                r = b.call
                r.is_a?(String) ? r.unpack1("H*") : r
              rescue => e
                [e.class.to_s, e.message]
              end
            }
            whole = ->(s, d, t, **o) {
              c = conv.new(s, d, **o)
              begin
                [(c.convert(t.dup.force_encoding(s)) + c.finish).unpack1("H*")]
              rescue => e
                [e.class.to_s, e.message, c.primitive_errinfo.map { |x| x.is_a?(String) ? x.unpack1("H*") : x }]
              end
            }
            steps = ->(s, d, t, cap = nil, **o) {
              c = conv.new(s, d, **o)
              src = t.dup.force_encoding(s); dst = +""; rs = []
              30.times {
                r = c.primitive_convert(src, dst, nil, cap)
                rs << r
                break if r == :finished
              }
              [rs, dst.unpack1("H*")]
            }
            [
              # search_convpath between an encoding and itself (#2901)
              err.() { conv.search_convpath("UTF-8", "UTF-8") },
              err.() { conv.search_convpath("EUC-JP", "EUC-JP", crlf_newline: true) },
              # The hop and the character a converter's error names (#2901)
              whole.("UTF-8", "SJIS-KDDI", "\u00e9"),
              whole.("UTF-8", "SJIS-DoCoMo", "\u00e9"),
              whole.("UTF-8", "stateless-ISO-2022-JP", "\u00e9"),
              whole.("UTF8-KDDI", "ISO-2022-JP-KDDI", "\u00e9"),
              whole.("UTF8-DoCoMo", "stateless-ISO-2022-JP", "\u2600"),
              whole.("IBM037", "CP50220", "\x51"),
              # No closing escape per chunk from a carrier source (#2901)
              whole.("UTF8-KDDI", "ISO-2022-JP-KDDI", "\u3042"),
              whole.("SJIS-KDDI", "CP50221", "\x82\xA0"),
              whole.("SJIS-DoCoMo", "ISO-2022-JP-KDDI", "\xF8\x9F"),
              ["UTF8-KDDI", "SJIS-KDDI"].map { |s|
                c = conv.new(s, "ISO-2022-JP")
                t = "\u3042".encode(s == "UTF8-KDDI" ? "UTF-8" : "Shift_JIS").b
                [c.convert(t), c.convert("a"), c.convert(t), c.finish].map { |x| x.unpack1("H*") }
              },
              [1, 2, 3, 4, 5, 8].map { |cap| steps.("UTF8-KDDI", "ISO-2022-JP", "a\u3042\u3044b", cap) },
              [1, 2, 3, 5].map { |cap| steps.("UTF-8", "ISO-2022-JP", "a\u3042\u3044b", cap) },
            ]
            "#,
    );
}

/// A converter into a carrier encoding keeps what a `dst_bytesize` cap
/// cut off, and one reading a carrier encoding consumes what it
/// reports (so the usual loop ends) and honours `invalid: :replace`.
#[test]
fn converter_carrier_streams_read_on() {
    run_test_once(
        r#"
            conv = Encoding::Converter
            steps = ->(s, d, t, cap = nil, **o) {
              c = conv.new(s, d, **o)
              src = t.dup.force_encoding(s); dst = +""; rs = []
              30.times {
                r = c.primitive_convert(src, dst, nil, cap)
                rs << r
                rs << c.primitive_errinfo.map { |x| x.is_a?(String) ? x.unpack1("H*") : x } unless %i[finished destination_buffer_full source_buffer_empty].include?(r)
                break if r == :finished
              }
              [rs, dst.unpack1("H*"), src.unpack1("H*")]
            }
            [
              # A converter into a carrier encoding under a cap keeps what the
              # cap cut off.
              [1, 2, 3, 4].map { |cap| steps.("UTF-8", "SJIS-KDDI", "a\u3042\u3044b", cap) },
              [1, 2, 3].map { |cap| steps.("UTF-8", "UTF8-DoCoMo", "a\u3042\u2600b", cap) },
              # One reading a carrier encoding reads on past what it reports.
              steps.("UTF8-DoCoMo", "EUC-JP", "a\u00e9b\u{1F600}c"),
              steps.("UTF8-DoCoMo", "EUC-JP", "a\xFFb\xE3\x81c"),
              steps.("SJIS-KDDI", "EUC-JP", "a\x82b\xFDc"),
              steps.("UTF8-KDDI", "Shift_JIS", "a\xE3\x81"),
              steps.("UTF8-DoCoMo", "EUC-JP", "a\xFFb\xE3\x81c", invalid: :replace),
              steps.("UTF8-SoftBank", "Shift_JIS", "\xFFa\xFF\xFE\u3042", invalid: :replace),
              steps.("SJIS-DoCoMo", "UTF-8", "a\x82b\xFDc", invalid: :replace),
              [1, 2, 3].map { |cap| steps.("UTF8-DoCoMo", "EUC-JP", "a\xFF\u3042\xFFb", cap, invalid: :replace) },
              [2, 3, 4].map { |cap| steps.("UTF8-DoCoMo", "stateless-ISO-2022-JP", "a\u3042b", cap) },
              [1, 2, 3].map { |cap| steps.("UTF8-KDDI", "EUC-JP", "a\u3042\u3044b", cap) },
            ]
            "#,
    );
}

/// The bytes the Windows code pages leave undefined (#2912); a later
/// hop's refusal of an earlier character before an earlier hop's of a
/// later one, and the character a `fallback:` is asked about; a
/// `replace:` given in another encoding (#2892).
#[test]
fn undefined_bytes_and_the_order_of_hops() {
    run_test_once(
        r#"
            conv = Encoding::Converter
            err = ->(&b) {
              begin
                r = b.call
                r.is_a?(String) ? r.unpack1("H*") : r
              rescue => e
                [e.class.to_s, e.message]
              end
            }
            whole = ->(s, d, t, **o) {
              c = conv.new(s, d, **o)
              begin
                [(c.convert(t.dup.force_encoding(s)) + c.finish).unpack1("H*")]
              rescue => e
                [e.class.to_s, e.message, c.primitive_errinfo.map { |x| x.is_a?(String) ? x.unpack1("H*") : x }]
              end
            }
            holes = %w[Windows-1250 Windows-1251 Windows-1252 Windows-1253 Windows-1254 Windows-1255 Windows-1256 Windows-1257]
            [
              # Bytes the Windows code pages leave undefined (#2912)
              holes.map { |e| (0x80..0xFF).reject { |b| b.chr.force_encoding(e).encode("UTF-8") rescue nil }.map { |b| "%02X" % b }.join },
              err.() { "\x81".force_encoding("Windows-1252").encode("UTF-8") },
              err.() { "a\x81b".force_encoding("Windows-1252").encode("UTF-8", undef: :replace) },
              err.() { "a\x81b".force_encoding("Windows-1252").encode("EUC-JP") },
              err.() { "a\x81b".force_encoding("Windows-1252").encode("ISO-2022-JP") },
              err.() { "a\x81b".force_encoding("Windows-1252").encode("UTF-16LE", undef: :replace) },
              err.() { "a\x81b".force_encoding("Windows-1252").encode("EUC-JP", xml: :text) },
              whole.("Windows-1252", "UTF-8", "a\x81b"),
              whole.("Windows-1250", "EUC-JP", "a\x81b"),
              whole.("Windows-1252", "UTF-8", "a\x81b", undef: :replace),
              # A later hop's refusal of an earlier character comes first (#2892)
              err.() { "\xE9\x81".force_encoding("Windows-1252").encode("EUC-JP") },
              err.() { "\xE9\x81".force_encoding("Windows-1252").encode("US-ASCII") },
              err.() { "a\x80\x81".force_encoding("Windows-1252").encode("ISO-8859-1") },
              err.() { "\xA1\xDB".force_encoding("TIS-620").encode("ISO-8859-1") },
              err.() { "\xE9\x81".force_encoding("Windows-1252").encode("EUC-JP", xml: :text) },
              err.() { "\xE9\x81".force_encoding("Windows-1252").encode("US-ASCII", fallback: { "\u00e9" => "e" }) },
              err.() { "\xE9\x81".force_encoding("Windows-1252").encode("US-ASCII", fallback: ->(c) { nil }) },
              whole.("Windows-1252", "EUC-JP", "\xE9\x81"),
              whole.("Windows-1252", "US-ASCII", "a\xE9\x81"),
              err.() { "\u00e9\u3042\u{1F600}".encode("stateless-ISO-2022-JP") },
              err.() { "\uFF71\u{1F600}".encode("stateless-ISO-2022-JP") },
              err.() { "\u00e9\u3042\u{1F600}".encode("UTF-16LE").encode("stateless-ISO-2022-JP") },
              err.() { "\u3042\u{1F600}\u00e9".encode("stateless-ISO-2022-JP") },
              # The fallback is asked about the character as the failing hop read it
              err.() { seen = []; r = "\u00e9\u3042\u{1F600}".encode("ISO-2022-JP", fallback: ->(c) { seen << [c.unpack1("H*"), c.encoding.to_s]; "?" }); [r.unpack1("H*"), seen] },
              err.() { seen = []; r = "\uFF71\u00e9".encode("stateless-ISO-2022-JP", fallback: ->(c) { seen << [c.unpack1("H*"), c.encoding.to_s]; "?" }); [r.unpack1("H*"), seen] },
              err.() { seen = []; r = "a\u00e9".encode("ISO-8859-2", fallback: ->(c) { seen << [c.unpack1("H*"), c.encoding.to_s]; "?" }); [r.unpack1("H*"), seen] },
              # A `replace:` given in another encoding is converted (#2892)
              err.() { "a\u00e9".encode("US-ASCII", undef: :replace, replace: "!".encode("UTF-16LE")) },
              err.() { "a\u00e9".encode("EUC-JP", undef: :replace, replace: "\u3042".encode("UTF-16BE")) },
              err.() { "a\xFF".encode("UTF-16LE", invalid: :replace, replace: "?".encode("UTF-32LE")) },
              err.() { "a\u00e9".encode("ISO-2022-JP", undef: :replace, replace: "\u3042".encode("ISO-2022-JP")) },
            ]
            "#,
    );
}

/// SO, SI and ESC on their way into the ISO-2022-JP family, and out
/// of stateless-ISO-2022-JP (#2892).
#[test]
fn iso_2022_jp_family_refuses_its_controls() {
    run_test_once(
        r#"
            conv = Encoding::Converter
            err = ->(&b) {
              begin
                r = b.call
                r.is_a?(String) ? r.unpack1("H*") : r
              rescue => e
                [e.class.to_s, e.message]
              end
            }
            whole = ->(s, d, t, **o) {
              c = conv.new(s, d, **o)
              begin
                [(c.convert(t.dup.force_encoding(s)) + c.finish).unpack1("H*")]
              rescue => e
                [e.class.to_s, e.message, c.primitive_errinfo.map { |x| x.is_a?(String) ? x.unpack1("H*") : x }]
              end
            }
            steps = ->(s, d, t, cap = nil, **o) {
              c = conv.new(s, d, **o)
              src = t.dup.force_encoding(s); dst = +""; rs = []
              30.times {
                r = c.primitive_convert(src, dst, nil, cap)
                rs << r
                rs << c.primitive_errinfo.map { |x| x.is_a?(String) ? x.unpack1("H*") : x } unless %i[finished destination_buffer_full source_buffer_empty].include?(r)
                break if r == :finished
              }
              [rs, dst.unpack1("H*"), src.unpack1("H*")]
            }
            dsts = %w[ISO-2022-JP CP50220 CP50221 ISO-2022-JP-KDDI stateless-ISO-2022-JP]
            [
            [
              # SO, SI and ESC have no place in the ISO-2022-JP family (#2892)
              dsts.map { |d|
                ["a\eb", "a\x0Eb", "\u3042\x0F", "\e"].map { |t|
                  [
                    err.() { t.encode(d) },
                    err.() { t.encode(d, undef: :replace) },
                    err.() { t.encode(d, invalid: :replace, replace: "!") },
                    err.() { t.encode(d, xml: :text) },
                    err.() { t.encode(d, fallback: ->(c) { "<#{c.unpack1("H*")}>" }) },
                    whole.("UTF-8", d, t),
                    whole.("UTF-8", d, t, undef: :replace),
                    steps.("UTF-8", d, t),
                  ]
                }
              },
              %w[EUC-JP Shift_JIS US-ASCII UTF-16LE Windows-31J CP51932 ISO-8859-1].map { |s|
                %w[ISO-2022-JP CP50221 ISO-2022-JP-KDDI stateless-ISO-2022-JP].map { |d|
                  next if s == d
                  t = s =~ /ASCII|8859/ ? "c\eb" : "\u3042\eb"
                  [err.() { t.encode(s).encode(d) }, whole.(s, d, t.encode(s).b), err.() { "a\eb".encode(s).encode(d) }]
                }
              },
              err.() { "a\eb".encode("UTF-8").encode("EUC-JP") },
              err.() { "\u3042\eb".encode("EUC-JP").encode("stateless-ISO-2022-JP", undef: :replace, replace: "\u3044".encode("EUC-JP")) },
              err.() { "\u3042\e\uFF71\x0E\u00e9b\x0F".encode("stateless-ISO-2022-JP", undef: :replace) },
              err.() { "\u3042\e\uFF71".encode("EUC-JP").encode("stateless-ISO-2022-JP", undef: :replace) },
              steps.("EUC-JP", "stateless-ISO-2022-JP", "\u3042\e\uFF71b".encode("EUC-JP").b, undef: :replace),
              [1, 2, 4].map { |cap| steps.("UTF-8", "ISO-2022-JP", "\u3042\eb", cap) },
            ],
            [
              ["ISO-2022-JP", "CP50221", "EUC-JP", "UTF-8"].map { |d|
                x = "a\eb".dup.force_encoding("stateless-ISO-2022-JP")
                [(x.encode(d).unpack1("H*") rescue [$!.class.to_s, $!.message]), whole.("stateless-ISO-2022-JP", d, "a\eb")]
              },
            ]
            ]
            "#,
    );
}

/// A high surrogate before a cut unit in UTF-16LE (#2912), and
/// UTF-16 / UTF-32 to themselves with `invalid: :replace`, which is
/// `scrub` (#2892).
#[test]
fn utf16_cut_surrogate_and_wide_scrub() {
    run_test_once(
        r#"
            conv = Encoding::Converter
            err = ->(&b) {
              begin
                r = b.call
                r.is_a?(String) ? r.unpack1("H*") : r
              rescue => e
                [e.class.to_s, e.message]
              end
            }
            [
              # A high surrogate and a cut unit, little-endian, are one character
              # cut short (#2912)
              ["\x00\xD8a", "a\x00\x00\xD8b", "\x00\xD8", "\x00\xD8a\x00", "\x00\xD8\x00\xD8a", "a\x00\x00\xDCb"].map { |x|
                [
                  err.() { x.dup.force_encoding("UTF-16LE").encode("UTF-8", invalid: :replace) },
                  err.() { x.dup.force_encoding("UTF-16LE").encode("EUC-JP", invalid: :replace, replace: "?") },
                  err.() { x.dup.force_encoding("UTF-16LE").scrub("?".encode("UTF-16LE")) },
                  err.() { x.dup.force_encoding("UTF-16LE").encode("UTF-16LE", invalid: :replace) },
                  err.() { x.dup.force_encoding("UTF-16LE").encode("UTF-8") },
                  err.() { y = x.bytes.each_slice(2).flat_map { |a| a.size == 2 ? a.reverse : a }.pack("C*"); y.force_encoding("UTF-16BE").encode("UTF-8", invalid: :replace) },
                  err.() { y = x.bytes.each_slice(2).flat_map { |a| a.size == 2 ? a.reverse : a }.pack("C*"); y.force_encoding("UTF-16BE").scrub("?".encode("UTF-16BE")) },
                ]
              },
              # UTF-16 / UTF-32 to themselves with `invalid: :replace` is `scrub` (#2892)
              %w[UTF-32LE UTF-32BE UTF-16LE UTF-16BE].map { |e|
                ["\xC3\xA9\xFF\xE3\x81\x82", "a\x00\x00\x00\x00\xD8\x00\x00b", "a\x00\x00\xD8b", "\xFE\xFF\x00a\xD8\x00\x00", "a\x00b\x00"].map { |x|
                  [
                    err.() { x.dup.force_encoding(e).encode(e, invalid: :replace) },
                    err.() { x.dup.force_encoding(e).encode(e, invalid: :replace, replace: "?".encode(e)) },
                    err.() { y = x.dup.force_encoding(e); y.valid_encoding? ? :valid : y.encode(e, invalid: :replace, replace: "?") },
                    err.() { x.dup.force_encoding(e).encode(e, undef: :replace) },
                    err.() { x.dup.force_encoding(e).scrub },
                  ]
                }
              },
            ]
            "#,
    );
}

/// `Encoding::Converter#insert_output` (#2912), and the closing escape
/// of an ISO-2022-JP stream written a byte at a time.
#[test]
fn converter_insert_output() {
    run_test_once(
        r#"
            conv = Encoding::Converter
            err = ->(&b) {
              begin
                r = b.call
                r.is_a?(String) ? r.unpack1("H*") : r
              rescue => e
                [e.class.to_s, e.message]
              end
            }
            [
              # Encoding::Converter#insert_output (#2912)
              err.() { c = conv.new("UTF-8", "ISO-8859-1"); [c.insert_output("<x>"), c.convert("a")] },
              err.() { c = conv.new("UTF-8", "ISO-2022-JP"); r = c.convert("\u3042"); c.insert_output("?"); r + c.convert("\u3044") + c.finish },
              err.() { c = conv.new("UTF-8", "UTF-16LE"); c.insert_output("\u3042"); c.convert("a") },
              err.() { c = conv.new("UTF-8", "ISO-8859-1"); c.insert_output("\u3042") },
              err.() { c = conv.new("UTF-8", "ISO-8859-1"); d = +""; r = c.primitive_convert("a\u3042b", d); c.insert_output("?"); r2 = c.primitive_convert("", d); [r, r2, d] },
              err.() { c = conv.new("UTF-8", "ISO-8859-1"); c.insert_output(1) },
              err.() { c = conv.new("UTF-8", "ISO-8859-1"); c.insert_output(nil) },
              err.() { o = Object.new; def o.to_str = "!"; c = conv.new("UTF-8", "ISO-8859-1"); c.insert_output(o); c.finish },
              err.() { c = conv.new("UTF-8", "ISO-2022-JP"); c.insert_output("\u3042"); c.convert("a") + c.finish },
              err.() { c = conv.new("UTF-8", "ISO-2022-JP"); c.insert_output("\u3042"); c.finish },
              err.() { c = conv.new("UTF-8", "ISO-2022-JP"); c.insert_output("\u3042".encode("EUC-JP")); c.convert("\u3044") + c.finish },
              err.() { c = conv.new("UTF-8", "ISO-2022-JP"); c.insert_output("\u00e9") },
              err.() { c = conv.new("UTF-8", "CP50221"); r = c.convert("\uFF71"); c.insert_output("?"); r + c.convert("\u3044") + c.finish },
              err.() { c = conv.new("UTF-8", "UTF-16"); c.insert_output("a"); c.convert("b") + c.finish },
              err.() { c = conv.new("UTF-8", "EUC-JP"); c.insert_output("\u3042".encode("Shift_JIS")); c.insert_output("b"); c.finish },
              err.() { c = conv.new("UTF-8", "EUC-JP"); o = +""; c.insert_output("abc"); r = c.primitive_convert("d", o, nil, 2); [r, o, c.finish] },
              err.() { c = conv.new("UTF-8", "ISO-8859-1"); o = +""; r = c.primitive_convert("a\u3042b", o); c.insert_output("\u00e9"); r2 = c.primitive_convert("b", o); [r, r2, o.unpack1("H*")] },
              err.() { c = conv.new("UTF-8", "ISO-2022-JP"); o = +""; r = c.primitive_convert("\u3042\u00e9\u3044", o); c.insert_output("?"); r2 = c.primitive_convert("\u3044", o); [r, r2, o.unpack1("H*")] },
              err.() { c = conv.new("UTF-8", "ISO-8859-1"); c.insert_output("\xE9".dup.force_encoding("ISO-8859-1")); c.convert("a") },
              err.() { c = conv.new("UTF-8", "ISO-8859-1"); c.insert_output("a".encode("UTF-16LE")); c.convert("b") },
              err.() { c = conv.new("UTF-8", "ISO-8859-1"); c.insert_output("a".b); c.convert("b") },
              err.() { c = conv.new("UTF-8", "stateless-ISO-2022-JP"); c.insert_output("\u3042"); c.convert("a") },
              err.() { c = conv.new("EUC-JP", "UTF-8"); c.insert_output("\u3042"); c.convert("a") },
              err.() { c = conv.new("UTF-8", "ISO-8859-1"); c.insert_output("x"); begin; c.convert("\u3042"); rescue => e; end; c.insert_output("y"); c.finish },
              # The closing escape of an ISO-2022-JP stream, written a byte at a time
              [1, 2, 3].map { |cap|
                c = conv.new("EUC-JP", "ISO-2022-JP"); src = "\u3042".encode("EUC-JP").b; dst = +""; rs = []
                20.times { r = c.primitive_convert(src, dst, nil, cap); rs << r; break if r == :finished }
                [rs, dst.unpack1("H*")]
              },
            ]
            "#,
    );
}

/// `fallback:` into CP50220 / CP50221: the bytes their encoder refuses
/// are asked about as characters of CP51932, in the order of the text
/// with the characters an earlier hop refused, and so is such a byte
/// in an answer (#2892).
#[test]
fn fallback_for_the_controls_cp5022x_refuses() {
    run_test_once(
        r#"
            err = ->(&b) { b.call rescue [$!.class.to_s, $!.message] }
            [
              %w[CP50220 CP50221 ISO-2022-JP].map { |d|
                ["\u{1F600}\e\u{1F601}\x0F", "\e\e", "a\eb", "\u3042\x0E\uFF71"].map { |t|
                  %w[UTF-8 UTF-16LE CP51932 EUC-JP].map { |s|
                    asked = []
                    x = (t.encode(s) rescue next)
                    fb = ->(c) { asked << [c.unpack1("H*"), c.encoding.to_s]; "x\ny" }
                    [{}, { crlf_newline: true }].map { |o|
                      asked.clear
                      [err.() { x.encode(d, fallback: fb, **o).unpack1("H*") }, asked.dup]
                    }
                  }
                }
              },
              # An answer the encoder refuses in turn. (One byte, with
              # nothing behind it: CRuby writes the next answer behind
              # what its encoder had read ahead, text or answer.)
              ["\e", "a\e", "\u3042\x0F"].map { |t|
                asked = []
                fb = ->(c) { asked << c.unpack1("H*"); asked.size > 6 ? "z" : (c == "\e" ? "\x0E" : "\x0F") }
                [err.() { t.encode("CP50221", fallback: fb).unpack1("H*") }, asked]
              },
              "a\eb".encode("CP50221", fallback: { "\e".encode("CP51932") => "E" }).unpack1("H*"),
              err.() { "a\eb".encode("CP50221", fallback: {}) },
              err.() { "\u3042\eb".encode("EUC-JP").encode("CP50221", fallback: ->(c) { nil }) },
              err.() { "a\eb".encode("CP50221", fallback: ->(c) { 1 }) },
              err.() { "a\eb".encode("CP50221", fallback: ->(c) { "\u{1F600}" }) },
              err.() { "a\eb".dup.force_encoding("CP51932").encode("CP50221", fallback: ->(c) { "\uFF71" }).unpack1("H*") },
              err.() { "a\eb\xA4".dup.force_encoding("CP51932").encode("CP50221", fallback: ->(c) { "q" }) },
            ]
            "#,
    );
}

/// `invalid: :replace` / `undef: :replace` answer the errors of
/// `#primitive_convert` for every pair, whatever branch of the stream it
/// runs through, and with the converter's own replacement (#2941).
#[test]
fn primitive_convert_replaces() {
    run_test_once(
        r#"
            c = Encoding::Converter
            run = ->(s, d, x, cap: nil, part: false, **o) {
              conv = c.new(s, d, **o)
              src = [x].pack("H*"); dst = +""; rs = []
              40.times {
                rs << r = conv.primitive_convert(src, dst, nil, cap, partial_input: part)
                break if r == :finished || r == :source_buffer_empty
                rs << conv.primitive_errinfo unless r == :destination_buffer_full
              }
              [rs, dst.unpack1("H*"), src.unpack1("H*"), (conv.finish.unpack1("H*") rescue $!.message)]
            }
            bad = {
              "UTF-8" => %w[61ff62 61e3ff818262 61e38182 61e381],
              "UTF-16LE" => %w[610000d86200 6100423062 61000030ff62],
              "UTF-16BE" => %w[0061d8000062 006130ff420062],
              "UTF-32LE" => %w[610000004230ff0062000000 6100000062],
              "EUC-JP" => %w[61ff62 61a4a2a4],
              "Shift_JIS" => %w[61ff62 6182a082],
              "ISO-2022-JP" => %w[611b2442242222ff1b284262 61ff62],
              "UTF8-MAC" => %w[6162ff63 65cc81ff62 6162e3],
            }
            dsts = %w[UTF-8 EUC-JP ISO-8859-1 Shift_JIS US-ASCII UTF-16LE Windows-1252 IBM037]
            opts = [{ invalid: :replace }, { undef: :replace }, { invalid: :replace, undef: :replace, replace: "!" }]
            bad.flat_map { |s, xs|
              (dsts - [s]).map { |d|
                xs.map { |x| opts.map { |o| [run.(s, d, x, **o), run.(s, d, x, part: true, **o)] } }
              }
            } << [
              run.("UTF-8", "ISO-2022-JP", "61ffe3818262", invalid: :replace),
              run.("UTF-8", "ISO-2022-JP", "e38182ffe38184", invalid: :replace, replace: "\u3046"),
              run.("UTF-8", "ISO-8859-1", "61ffff6263", invalid: :replace, cap: 1),
              run.("UTF8-MAC", "ISO-8859-1", "61e3818262ff", invalid: :replace),
              run.("UTF-16", "EUC-JP", "feff0061d8000062", invalid: :replace),
              run.("TIS-620", "UTF8-MAC", "61db62", undef: :replace),
              run.("ISO-2022-JP", "CP50221", "61ff62", invalid: :replace),
            ]
            "#,
    );
}

/// A strict stream reports what comes first in the text: a character
/// with no place in the destination ahead of the malformed bytes behind
/// it. A group of UTF-32 a chunk ends inside is no error, and the bytes
/// behind an error the converter had read before stay its own (#2941).
#[test]
fn primitive_convert_reports_in_text_order() {
    run_test_once(
        r#"
            c = Encoding::Converter
            run = ->(s, d, x, part = false) {
              conv = c.new(s, d)
              src = [x].pack("H*"); dst = +""; rs = []
              12.times {
                rs << (r = conv.primitive_convert(src, dst, partial_input: part)) << src.unpack1("H*")
                break if r == :finished || r == :source_buffer_empty
                rs << conv.primitive_errinfo
              }
              [rs, dst.unpack1("H*")]
            }
            [
              %w[US-ASCII ISO-8859-1 EUC-JP Shift_JIS].map { |d|
                [run.("UTF-16BE", d, "0061ffff420062"), run.("UTF-16LE", d, "6100ff30004262"),
                 run.("UTF-32LE", d, "61000000ff300000004200006200"), run.("UTF-8", d, "61e3ff818262"),
                 run.("UTF-8", d, "61e380d8818262")]
              },
              run.("UTF8-MAC", "ISO-2022-JP", "6165cc81f09f62"),
              run.("UTF8-MAC", "UTF-8", "6162e3"),
              %w[4230ff 42d800 ffffff 4230ff00].map { |x| [run.("UTF-32LE", "UTF-8", x), run.("UTF-32LE", "UTF-8", x, true)] },
              %w[ff 0011 0000d8 0000d800].map { |x| [run.("UTF-32BE", "UTF-8", x), run.("UTF-32BE", "UTF-8", x, true)] },
            ]
            "#,
    );
}

/// `#convert` in replacement mode: chunks, `#finish`, and a text with
/// more errors than one run answers (#2941).
#[test]
fn converter_convert_replaces_in_chunks() {
    run_test_once(
        r#"
            c = Encoding::Converter
            both = { invalid: :replace, undef: :replace }
            cv = ->(s, d, *parts, **o) {
              conv = c.new(s, d, **o)
              out = parts.map { |x| conv.convert([x].pack("H*")).unpack1("H*") rescue [$!.class, $!.message] }
              out << (conv.finish.unpack1("H*") rescue [$!.class, $!.message])
            }
            long = ->(s, d, **o) {
              t = ("ab\u3042\u00e9\u{1F600}cdefgh" * 60 + "z" * 300 + "\u3042" * 40).encode(s, undef: :replace).b
              t = t + t.sub("\x63".b, "\xFF".b)
              conv = c.new(s, d, **o)
              one = conv.convert(t) + conv.finish
              conv = c.new(s, d, **o)
              two = t.bytes.each_slice(97).map { |x| conv.convert(x.pack("C*")) }.join + conv.finish
              [one.b.sum, one.bytesize, one.b == two.b]
            }
            [
              cv.("CP51932", "CP50221", "61a4", "a262"),
              cv.("CP51932", "CP50221", "61a4", "a262", **both),
              cv.("CP51932", "CP50221", "61a4", **both),
              cv.("UTF8-MAC", "Shift_JIS", "6165cc81f09f80d89880620d0a3c", **both),
              cv.("UTF8-MAC", "EUC-JP", "6162", "ff63", "cc8164", **both),
              cv.("UTF8-MAC", "UTF-8", "6162ff63", **both),
              cv.("UTF-16", "ISO-2022-JP", "feff0061ff30420062", undef: :replace),
              cv.("UTF-8", "ISO-2022-JP", "61ff62", "e38182", "ff", **both),
              cv.("UTF-8", "EUC-JP", "61e3", "818262", "e3", invalid: :replace, crlf_newline: true),
              %w[UTF-8 UTF-16LE EUC-JP UTF8-MAC UTF-32BE].map { |s|
                (%w[UTF-8 ISO-8859-1 US-ASCII EUC-JP ISO-2022-JP UTF-16BE] - [s]).map { |d|
                  [long.(s, d, **both), long.(s, d, universal_newline: true, replace: "?!", **both)]
                }
              },
            ]
            "#,
    );
}

/// `Encoding::Converter.asciicompat_encoding` knows every encoding CRuby
/// has a partner for, by alias too.
#[test]
fn converter_asciicompat_encoding_all() {
    run_test_once(
        r#"
            Encoding.name_list.sort.map { |n|
              [n, Encoding::Converter.asciicompat_encoding(n)&.name] unless n =~ /\A(locale|external|filesystem|internal)\z/
            }.compact.select(&:last) +
              [Encoding::IBM037, Encoding::UTF_8, "nope"].map { |e| Encoding::Converter.asciicompat_encoding(e)&.name }
            "#,
    );
}

/// A destination that fills up in front of an ill-formed byte: what did
/// not fit is written by the next call, whatever the text in front of
/// that byte was read through (#2961).
#[test]
fn primitive_convert_capped_before_an_ill_formed_byte() {
    run_test_once(
        r#"
            c = Encoding::Converter
            pairs = [
              ["CP51932", "EUC-JP", "61a4a262ff"], ["CP51932", "ISO-2022-JP", "61a4a262ff"],
              ["Big5", "UTF-8", "61a4a462ff"], ["UTF-16BE", "UTF-8", "00610030420062ff"],
              ["UTF-16LE", "EUC-JP", "610042306200ff"], ["UTF-32LE", "ISO-2022-JP", "610000004230000062000000ff"],
              ["CESU-8", "US-ASCII", "61e3818262ff"], ["CESU-8", "ISO-2022-JP", "61e3818262ff"],
              ["ISO-2022-JP", "GB18030", "611b244224221b284262ff"], ["ISO-2022-JP", "UTF-8", "611b244224221b284262ff"],
            ]
            conv = c.new("ISO-2022-JP", "CP50221", invalid: :replace)
            src = "a\xFFbc".b; held = +""
            nil until conv.primitive_convert(src, held, nil, 3) == :finished
            [held] + pairs.flat_map { |s, d, x|
              [{}, { invalid: :replace, undef: :replace }].flat_map { |o|
                [1, 2, 3].map { |cap|
                  conv = c.new(s, d, **o)
                  src = [x].pack("H*"); dst = +""; rs = []
                  40.times {
                    rs << (r = conv.primitive_convert(src, dst, nil, cap))
                    break if r == :finished
                    rs << conv.primitive_errinfo unless r == :destination_buffer_full
                  }
                  [s, d, o, cap, rs, dst.unpack1("H*"), src.unpack1("H*")]
                }
              }
            }
            "#,
    );
}

/// Where a capped destination stops a replacing converter: the source
/// is read no further than the character it has no room for, a
/// replacement is held like any other output, and an ISO-2022-JP
/// destination is still closed (#2941).
#[test]
fn primitive_convert_replaces_under_a_cap() {
    run_test_once(
        r#"
            c = Encoding::Converter
            rows = [
              ["UTF-8", "EUC-JP", "61c3a96263", { undef: :replace }],
              ["UTF-8", "ISO-8859-1", "61ff62ff63", { invalid: :replace, replace: "<?>" }],
              ["UTF-8", "ISO-2022-JP", "e38182c3a9", { undef: :replace, replace: "\u3044" }],
              ["UTF-8", "ISO-2022-JP", "61ff", { invalid: :replace }],
              ["UTF-16LE", "UTF-8", "610000d86200", { invalid: :replace }],
            ]
            rows.flat_map { |s, d, x, o|
              [0, 1, 2, 4].map { |cap|
                conv = c.new(s, d, **o)
                src = [x].pack("H*"); dst = +""; rs = []
                20.times {
                  r = conv.primitive_convert(src, dst, nil, cap)
                  rs << [r, src.bytesize, dst.unpack1("H*")]
                  break if r == :finished
                }
                [s, d, cap, rs]
              }
            }
            "#,
    );
}

#[test]
fn converter_of_decorators_alone() {
    // `Converter.new("", "", ...)`: no conversion, only what the options
    // ask to be rewritten, over binary text (#2912).
    run_test_once(
        r##"
        c = Encoding::Converter
        h = ->(s) { [s.unpack1("H*"), s.encoding.name] }
        res = []
        [{}, {crlf_newline: true}, {newline: :cr}, {universal_newline: true}, {newline: :lf},
         {xml: :text}, {xml: :attr}, {xml: :attr, newline: :crlf},
         {invalid: :replace, undef: :replace, replace: "?"}].each do |o|
          mk = -> { c.new("", "", **o) }
          res << [mk[].inspect, mk[].source_encoding, mk[].destination_encoding, mk[].convpath, mk[].replacement]
          ["", "a\nb", "a\r\nb\rc\n", "<\u3042&\">\n", "\xFF\n".b, "x\r"].each do |text|
            e = mk[]
            res << [h[e.convert(text)], h[e.finish]]
            e = mk[]
            res << [text.b.each_char.map { |b| e.convert(b) }.join.unpack1("H*"), h[e.finish]]
            [nil, 3].each do |cap|
              e = mk[]
              src, dst, answers = text.dup, +"", []
              20.times do
                answers << e.primitive_convert(src, dst, nil, cap)
                break if answers.last == :finished
              end
              res << [answers.last, h[src], h[dst], e.primitive_errinfo]
            end
          end
          e = mk[]
          e.finish
          res << (e.convert("a") rescue $!.message)
        end
        res << (c.new("", "UTF-8") rescue $!.message)
        res << (c.new("", "", universal_newline: true, crlf_newline: true) rescue $!.message)
        res << (c.search_convpath("", "", crlf_newline: true) rescue $!.message)
        res
        "##,
    );
}

#[test]
fn converter_of_a_conversion_path() {
    // `Converter.new(convpath)` (#2912).
    run_test_once(
        r##"
        c = Encoding::Converter
        h = ->(s) { [s.unpack1("H*"), s.encoding.name] }
        names = ->(path) { path.map { |s| s.is_a?(Array) ? s.map(&:name) : s } }
        path = Object.new
        def path.to_ary = [["UTF-8", "EUC-JP"]]
        res = []
        [
          [["UTF-8", "EUC-JP"]],
          ["universal_newline", ["EUC-JP", "UTF-8"], ["UTF-8", "UTF-16BE"]],
          [["UTF-8", "EUC-JP"], "crlf_newline"],
          [["ISO-8859-1", "EUC-JP"]],
          [["ISO-8859-1", "UTF-8"], "cr_newline", ["UTF-8", "EUC-JP"]],
          ["xml_text_escape"],
          ["xml_attr_content_escape", "xml_attr_quote", [Encoding::UTF_8, "UTF-16LE"]],
          [["UTF-8", "ISO-2022-JP"], "crlf_newline"],
          [["", "crlf_newline"]],
          [],
          path,
          [["UTF-8"]], [["UTF-8", "EUC-JP", "x"]], ["nope"], [["UTF-8", "nope"]], [["nope", "UTF-8"]],
          [["UTF-8", "UTF-8"]], [1], [nil], [[1, 2]], ["a\0"], [["", ""]], nil, "UTF-8",
        ].each do |convpath|
          e = c.new(convpath)
          res << [e.inspect, e.source_encoding&.name, e.destination_encoding&.name, names[e.convpath],
                  h[e.convert("a\r\nb<\n")], h[e.finish]]
        rescue => x
          res << [x.class.name, x.message]
        end
        res << (c.new rescue $!.message)
        res << (c.new([["UTF-8", "EUC-JP"]], crlf_newline: true) rescue $!.message)
        res
        "##,
    );
    // Only a path that amounts to one conversion is supported.
    run_test_error(r##"Encoding::Converter.new([["UTF-8", "EUC-JP"], ["EUC-JP", "UTF-8"]])"##);
}

/// Where a decorator stands in the path: in front of the hop CRuby
/// declares as an encoder, CESU-8's included.
#[test]
fn convpath_decorator_before_an_encoder() {
    run_test_once(
        r##"
        %w[CESU-8 UTF-16LE ISO-2022-JP Shift_JIS].map { |dst|
          Encoding::Converter.search_convpath("EUC-JP", dst, crlf_newline: true).inspect
        } + [Encoding::Converter.new("UTF-8", "CESU-8", xml: :attr).convpath.inspect,
             Encoding::Converter.new("UTF-8", "CESU-8", xml: :attr).convert("a<\u{1F600}").b]
        "##,
    );
}

#[test]
fn converter_equality() {
    run_test_once(
        r##"
        c = Encoding::Converter
        list = [
          c.new("UTF-8", "EUC-JP"), c.new("utf-8", "eucJP"), c.new([["UTF-8", "EUC-JP"]]),
          c.new("UTF-8", "EUC-JP", crlf_newline: true), c.new([["UTF-8", "EUC-JP"], "crlf_newline"]),
          c.new("UTF-8", "EUC-JP", undef: :replace),
          c.new("UTF-8", "Shift_JIS"), Class.new(c).new("UTF-8", "EUC-JP"),
        ]
        mark, mark2, ask = %w[! ! ?].map { |r| c.new("UTF-8", "EUC-JP", replace: r) }
        bare = c.new("", "")
        list.map { |a| list.map { |b| a == b } } +
          [list[0] == "x", list[0] == nil, bare == bare, mark == mark2, mark == ask, mark == list[0]]
        "##,
    );
    // CRuby 4.0.9 crashes on these (`strcmp` on a null name): one side has no
    // encodings, or no replacement text where the other has one.
    let res = run_test_no_result_check(
        r##"
        c = Encoding::Converter
        named = c.new("UTF-8", "EUC-JP")
        bare = c.new("", "")
        crlf = c.new("", "", crlf_newline: true)
        [bare == c.new([]), bare == crlf, crlf == c.new("", "", crlf_newline: true),
         bare == named, named == bare, crlf == named,
         c.new("UTF-8", "EUC-JP", undef: :replace) == c.new("UTF-8", "EUC-JP", replace: "!")] ==
          [true, false, true, false, false, false, false]
        "##,
    );
    assert!(res.as_bool());
}

/// A cell ISO-2022-JP-KDDI has no character for is three errors, a byte
/// of it each: the second and the third are read again (#3010).
#[test]
fn kddi_cell_without_a_character() {
    run_test_once(
        r##"
        res = []
        src = "\e$B)!\e(BA".b
        %w[UTF-8 EUC-JP Shift_JIS].each do |dst|
          [{}, {invalid: :replace}, {invalid: :replace, replace: "!"}].each do |opts|
            ec = Encoding::Converter.new("ISO-2022-JP-KDDI", dst, **opts)
            s, out = src.dup, +""
            5.times do
              r = ec.primitive_convert(s, out)
              res << [r, out.b, ec.primitive_errinfo]
              break if r == :finished
            end
            ec = Encoding::Converter.new("ISO-2022-JP-KDDI", dst, **opts)
            res << 4.times.map do
              ec.convert(src).b
            rescue => e
              [e.class, e.message, e.error_bytes, e.readagain_bytes]
            end
            res << (src.encode(dst, "ISO-2022-JP-KDDI", **opts).b rescue [$!.class, $!.message])
          end
        end
        res
        "##,
    );
}

/// The error of the character in front of such a cell comes first, and
/// what was written before it keeps its designation.
#[test]
fn kddi_cell_behind_other_text() {
    run_test_once(
        r##"
        kanji = "\u3042".encode("ISO-2022-JP").b[0, 5]
        src = kanji + ")!\e(BA".b
        %w[UTF-8 Shift_JIS ISO-2022-JP US-ASCII].flat_map do |dst|
          [{invalid: :replace}, {invalid: :replace, undef: :replace}].map do |opts|
            src.encode(dst, "ISO-2022-JP-KDDI", **opts).b
          rescue => e
            [e.class, e.message]
          end
        end
        "##,
    );
}

/// A `replace:` no converter reads, or the destination has no character
/// for, is a converter that cannot be opened (#2892).
#[test]
fn replacement_that_cannot_be_converted() {
    run_test_once(
        r##"
        mule = "a".dup.force_encoding("EMACS-MULE")
        ask = ->(&b) { r = b.(); r.is_a?(String) ? [r.b, r.encoding.name] : r }
        reps = ["\xFF".b, "a\xFF".b, "a".b, mule, "\x81".dup.force_encoding("Windows-1252"),
                "!".dup.force_encoding("UTF-7"), "!".encode("UTF-16LE"), "\u3042".encode("EUC-JP"),
                "\u00e9".encode("ISO-8859-1"), "", "".encode("UTF-16LE")]
        srcs = ["abc", "a\u00e9", "a\xffb", "a\u00e9".encode("UTF-16LE")]
        srcs.product(%w[US-ASCII EUC-JP UTF-8 UTF-16LE UTF8-MAC], reps).flat_map do |s, d, r|
          [{undef: :replace}, {invalid: :replace}, {xml: :text}, {crlf_newline: true}].map do |o|
            ask.() { s.encode(d, replace: r, **o) }
          rescue => e
            [e.class, e.message]
          end
        end
        "##,
    );
}

#[test]
fn converter_replacement_conversion() {
    run_test_once(
        r##"
        o = Object.new
        def o.to_str = "\u3042".encode("EUC-JP")
        bad = Object.new
        def bad.to_str = 1
        reps = ["a", "\xFF".b, "\u3042", "a".dup.force_encoding("EMACS-MULE"), o, bad, 1, nil, :a,
                "\xE3", "", "!".encode("UTF-16LE"), "\xE9".dup.force_encoding("ISO-8859-1")]
        dsts = %w[US-ASCII UTF-16 UTF-16LE IBM037 EUC-JP CESU-8 UTF8-MAC ISO-2022-JP]
        dsts.product(reps).flat_map do |d, r|
          set = begin
            c = Encoding::Converter.new("UTF-8", d, undef: :replace)
            c.replacement = r
            [c.replacement.b, c.replacement.encoding.name, c.convert("x\u{1F600}").b]
          rescue => e
            [e.class, e.message]
          end
          new = begin
            c = Encoding::Converter.new("UTF-8", d, undef: :replace, replace: r)
            [c.replacement.b, c.replacement.encoding.name, c.convert("x\u{1F600}").b]
          rescue => e
            [e.class, e.message]
          end
          [set, new]
        end
        "##,
    );
}

/// A name the converters read as a C string: a UTF-16 one ends at its
/// first zero byte (#2682).
#[test]
fn encoding_name_in_utf16() {
    run_test_once(
        r##"
        wrap = ->(s) { o = Object.new; o.define_singleton_method(:to_str) { s }
                       o.define_singleton_method(:to_s) { "O" }; o }
        names = ["UTF-8".encode("UTF-16LE"), "UTF-8".encode("UTF-16BE"), "UTF-8".encode("UTF-32LE"),
                 "UTF-8".encode("UTF-16"), "UTF-8\0".encode("UTF-16LE"), "UTF-8\0x", "\0",
                 "".encode("UTF-16LE"), "\u3042".encode("UTF-16LE"), "xx".encode("ISO-2022-JP"), "xx", "utf8"]
        ec = Encoding::Converter
        names.flat_map { |n| [n, wrap[n]] }.flat_map do |n|
          [-> { "abc".encode(n) }, -> { "abc".encode("EUC-JP", n) },
           -> { "abc".encode(n, crlf_newline: true) }, -> { "abc".dup.encode!(n) },
           -> { ec.new(n, "EUC-JP") }, -> { ec.new("EUC-JP", n) },
           -> { ec.search_convpath("EUC-JP", n) }, -> { ec.new([["EUC-JP", n]]) },
           -> { ec.asciicompat_encoding(n) }, -> { Encoding.find(n) },
           -> { "a".dup.force_encoding(n) }, -> { String.new("a", encoding: n) },
           -> { File.open("/dev/null", external_encoding: n) { |f| f.external_encoding } },
          ].map do |f|
            f.().inspect
          rescue => e
            [e.class, e.message]
          end
        end
        "##,
    );
}

/// UTF8-MAC and its like are not the encoding `#inspect` answers in, so
/// their characters are escaped.
#[test]
fn inspect_of_other_utf8_encodings() {
    run_test_once(
        r##"
        %w[UTF8-MAC UTF8-DoCoMo UTF8-KDDI UTF-8].flat_map do |e|
          s = "a\u3042\n\u{1F600}\u0085#x".dup.force_encoding(e)
          t = "\u3042".dup.force_encoding(e)
          [s.inspect, s.to_sym.inspect, t.to_sym.inspect, {t.to_sym => 1}.inspect,
           [t].inspect, "ab".dup.force_encoding(e).inspect, "\xE3x".dup.force_encoding(e).inspect]
        end
        "##,
    );
}

/// A same-encoding `invalid: :replace` is `String#scrub`, down to which
/// replacements suit the receiver.
#[test]
fn scrub_replacement_compatibility() {
    run_test_once(
        r##"
        reps = ["", "".encode("UTF-16LE"), "".b, "".dup.force_encoding("UTF-7"), "a", "a".b,
                "!".encode("UTF-16LE"), "\u3042", "a".dup.force_encoding("EMACS-MULE"), "\xFF".b]
        strs = %w[UTF-8 EUC-JP US-ASCII EMACS-MULE UTF8-MAC GBK].map { |e| "a\xFF".dup.force_encoding(e) }
        strs << "a\0\0\xD8b\0".dup.force_encoding("UTF-16LE") << "a\xED".dup.force_encoding("CESU-8")
        strs.product(reps).flat_map do |s, r|
          [-> { s.encode(s.encoding, invalid: :replace, replace: r) }, -> { s.scrub(r) },
           -> { s.scrub { r } }].map do |f|
            f.().b
          rescue => e
            [e.class, e.message]
          end
        end
        "##,
    );
}

/// A `UTF8-MAC` source holds the letters of a Hangul syllable together,
/// and UTF-16BE the two bytes of a lone low surrogate, however the input
/// is cut (#3033).
#[test]
fn converter_keeps_split_units_together() {
    run_test_once(
        r##"
        l, v, t = "\u1112", "\u1161", "\u11ab"
        res = [l + v + t + "x", l + v + "x", l + "x", l + v, l, l + l + v, v + t, l + v + t + t, "\uAC00" + t + "x",
               "\uD55C" + t, l + v + l + v + t, "a" + l + v + t + "b", l + v + "e\u0301", l + "\u1175\u11c2y", l + "\u1176",
               l + v + "\u11a7x"].map do |s|
          steps = [1, 3].map do |n|
            ec = Encoding::Converter.new("UTF8-MAC", "UTF-8")
            r = s.b.each_char.each_slice(n).map { |c| d = +""; ec.primitive_convert(c.join, d, nil, nil, partial_input: true); d }
            r << ec.finish
          end
          ec = Encoding::Converter.new("UTF8-MAC", "EUC-JP")
          c, d, r = s.b, +"", []
          8.times { r << [ec.primitive_convert(c, d), d.b, ec.primitive_errinfo[3]]; break if r[-1][0] == :finished }
          [steps, r]
        end
        ["\xDE\x00\x00\x0A", "\xD8\x00\x00\x0A", "\x00a\xDE\x00"].each do |s|
          ec = Encoding::Converter.new("UTF-16BE", "UTF-8")
          d = +""
          r = s.b.each_char.map { |c| [ec.primitive_convert(c, d, nil, nil, partial_input: true), ec.primitive_errinfo[3..]] }
          res << [r, ec.primitive_convert(+"", d), ec.primitive_errinfo[3..], d]
        end
        res
        "##,
    );
}
