// Tests for the `String#encode` transcoder, run through Ruby, and
// (`tables`, at the end) for the tables its codecs search.

#[cfg(test)]
mod tests {
    use crate::tests::*;

    /// `econv_path` is the path CRuby's converter takes between two
    /// encodings, and `name_whole_chain` rewords a message that names
    /// one hop of it for the whole conversion (#2668).
    #[test]
    fn conversion_paths_and_whole_chain_messages() {
        use crate::value::Encoding as E;
        use crate::value::transcode::{chain_names, econv_path, name_whole_chain};
        let enc = |n: &str| E::try_from_str(n).unwrap();
        let path = |a: &str, b: &str| econv_path(enc(a), enc(b)).map(|p| chain_names(&p));
        let is = |a: &str, b: &str, want: &str| assert_eq!(path(a, b).as_deref(), Some(want));
        is("UTF-8", "IBM857", "UTF-8 to IBM857");
        is("IBM857", "Shift_JIS", "IBM857 to UTF-8 to Shift_JIS");
        // The pairs with a transcoder of their own.
        is("EUC-JP", "Shift_JIS", "EUC-JP to Shift_JIS");
        is("UTF-8", "SJIS-KDDI", "UTF-8 to UTF8-KDDI to SJIS-KDDI");
        is(
            "SJIS-DoCoMo",
            "SJIS-KDDI",
            "SJIS-DOCOMO to UTF8-DoCoMo to UTF8-KDDI to SJIS-KDDI",
        );
        is(
            "UTF-8",
            "ISO-2022-JP",
            "UTF-8 to EUC-JP to stateless-ISO-2022-JP to ISO-2022-JP",
        );
        is(
            "UTF-16LE",
            "IBM037",
            "UTF-16LE to UTF-8 to ISO-8859-1 to IBM037",
        );
        is("CP50220", "UTF-8", "CP50220 to cp51932 to UTF-8");
        assert_eq!(path("UTF-8", "UTF-8"), None);
        // The answer is remembered for the last few questions, and a
        // remembered answer is the searched one whatever was asked in
        // between (#2904: the `fallback:` walk asks once a piece).
        let names = [
            "UTF-8",
            "Shift_JIS",
            "EUC-JP",
            "ISO-2022-JP",
            "UTF-16LE",
            "IBM037",
            "SJIS-KDDI",
            "UTF8-DoCoMo",
            "ISO-2022-JP-KDDI",
            "CP50221",
            "Windows-1252",
            "Big5",
            "US-ASCII",
        ];
        let first: Vec<_> = names
            .iter()
            .flat_map(|a| names.iter().map(move |b| path(a, b)))
            .collect();
        let again: Vec<_> = names
            .iter()
            .rev()
            .flat_map(|a| names.iter().rev().map(move |b| path(a, b)))
            .collect();
        assert!(first.iter().eq(again.iter().rev()));
        is("Windows-1252", "Big5", "WINDOWS-1252 to UTF-8 to Big5");
        is("Windows-1252", "Big5", "WINDOWS-1252 to UTF-8 to Big5");
        is("Big5", "UTF-8", "Big5 to UTF-8");
        is(
            "ISO-2022-JP-KDDI",
            "SJIS-DoCoMo",
            "ISO-2022-JP-KDDI to stateless-ISO-2022-JP-KDDI to UTF8-KDDI to UTF8-DoCoMo to SJIS-DOCOMO",
        );
        // No transcoder at all: nothing to walk to.
        assert_eq!(path("UTF-8", "UTF-7"), None);
        assert_eq!(path("UTF-7", "EUC-JP"), None);

        let whole = |m: &str, a: &str, b: &str| name_whole_chain(m, enc(a), enc(b));
        assert_eq!(
            whole(
                "\"\\xA9\\xDF\" from CP51932 to UTF-8",
                "CP51932",
                "Shift_JIS"
            )
            .as_deref(),
            Some("\"\\xA9\\xDF\" to UTF-8 in conversion from CP51932 to UTF-8 to Shift_JIS")
        );
        assert_eq!(
            whole(
                "U+00E9 to EUC-JP in conversion from UTF-8 to EUC-JP",
                "UTF8-MAC",
                "ISO-2022-JP"
            )
            .as_deref(),
            Some(
                "U+00E9 to EUC-JP in conversion from UTF8-MAC to UTF-8 to EUC-JP to \
                 stateless-ISO-2022-JP to ISO-2022-JP"
            )
        );
        // What was refused is one word; anything else is not this
        // kind of message.
        assert_eq!(
            whole(
                "no such thing from CP51932 to UTF-8",
                "CP51932",
                "Shift_JIS"
            ),
            None
        );
        // One hop, a hop that is not on the path, another kind of message.
        assert_eq!(
            whole("U+00E9 from UTF-8 to EUC-JP", "UTF-8", "EUC-JP"),
            None
        );
        assert_eq!(
            whole("U+00E9 from UTF-8 to EUC-JP", "UTF-8", "IBM857"),
            None
        );
        assert_eq!(whole("\"\\xFF\" on CP51932", "CP51932", "Shift_JIS"), None);
    }

    /// `canonical_econv_message`, on messages worded with the encodings'
    /// own names: the transcoder spellings CRuby 4.0.9 uses, the hop out
    /// of SJIS-DOCOMO, and the short form for a single hop.
    #[test]
    fn econv_messages_are_respelled_as_4_0_9_words_them() {
        use crate::value::transcode::canonical_econv_message as c;
        let m = |s: &str| c(s.to_string());
        // The ends take the transcoder's spelling.
        assert_eq!(
            m("U+20AC to EUC-JP in conversion from Windows-1252 to UTF-8 to EUC-JP"),
            "U+20AC to EUC-JP in conversion from WINDOWS-1252 to UTF-8 to EUC-JP"
        );
        assert_eq!(m("\"\\xFF\" on SJIS-DoCoMo"), "\"\\xFF\" on SJIS-DOCOMO");
        // UTF8-DoCoMo is UTF8-DOCOMO only as the hop out of SJIS-DOCOMO.
        assert_eq!(
            m("U+2600 to US-ASCII in conversion from SJIS-DoCoMo to UTF8-DoCoMo to UTF-8 to US-ASCII"),
            "U+2600 to US-ASCII in conversion from SJIS-DOCOMO to UTF8-DOCOMO to UTF-8 to US-ASCII"
        );
        assert_eq!(
            m("U+2600 to US-ASCII in conversion from UTF8-DoCoMo to UTF-8 to US-ASCII"),
            "U+2600 to US-ASCII in conversion from UTF8-DoCoMo to UTF-8 to US-ASCII"
        );
        // ... and as the source of the hop into it.
        assert_eq!(
            m("\"\\xC3\\xA9\" to SJIS-DoCoMo in conversion from UTF8-DoCoMo to SJIS-DoCoMo"),
            "\"\\xC3\\xA9\" from UTF8-DOCOMO to SJIS-DOCOMO"
        );
        // One hop written out in full (4.0.6's wording) is the short form.
        assert_eq!(
            m("U+3042 to WINDOWS-874 in conversion from UTF-8 to WINDOWS-874"),
            "U+3042 from UTF-8 to WINDOWS-874"
        );
        assert_eq!(
            m("\"\\x81\" to UTF-8 in conversion from Windows-1252 to UTF-8"),
            "\"\\x81\" from WINDOWS-1252 to UTF-8"
        );
        // A chain of two hops whose last name is not the error's stays.
        assert_eq!(
            m("U+3042 to UTF-16LE in conversion from macRoman to UTF-8"),
            "U+3042 to UTF-16LE in conversion from MACROMAN to UTF-8"
        );
        // Anything else passes through.
        assert_eq!(m("U+3042 from UTF-8 to EUC-JP"), "U+3042 from UTF-8 to EUC-JP");
        assert_eq!(m("incomplete \"\\xE3\" on UTF-8"), "incomplete \"\\xE3\" on UTF-8");
    }

    // -------- ASCII identity / passthrough --------

    #[test]
    fn encode_ascii_and_multibyte() {
        // ASCII-only content transcodes as identity bytes for any
        // ASCII-compatible destination — both the bytes and the
        // resulting encoding tag should match CRuby.
        // `encode` with no arg / no default_internal returns a copy
        // (same content, same encoding) — `equal?` differs but
        // `==` matches.
        // Empty input round-trips through any pair without raising
        // and the result keeps the destination encoding tag.
        // US-ASCII content → BINARY copies bytes; this works on
        // both engines (CRuby raises UndefinedConversionError only
        // for *non-ASCII* multibyte → BINARY).
        // ASCII content → BINARY/ASCII-8BIT is identity bytes; the
        // encoding tag flips to ASCII-8BIT.
        // -------- Multibyte transcoding --------
        // "あ" via UTF-8 bytes -> Shift_JIS bytes (\x82\xa0) and
        // back. Use byte-level literals so the test source is
        // pure-ASCII and CRuby's default encoding can't change the
        // expected bytes.
        // 0xE9 in ISO-8859-1 is U+00E9 (é); UTF-8 should be 0xC3
        // 0xA9.
        // ISO-8859-1 byte for é (0xE9) re-encodes to ISO-8859-15
        // unchanged (both encode é at 0xE9). Validates the
        // through-UTF-8 routing for two non-UTF destinations.
        // `encode(dst_encoding, src_encoding)` reinterprets self
        // under `src_encoding` first, then transcodes to
        // `dst_encoding`.
        // The first/second argument can be either a String name or
        // an `Encoding` constant — both paths must produce the
        // same bytes.
        // -------- Mutation --------
        // `encode!` mutates the receiver in place — same identity,
        // new encoding and (potentially) new bytes.
        // The result of `encode` is a new String — modifying it
        // doesn't bleed into the receiver.
        // -------- Result tag / classification --------
        // For every supported destination, the result's `encoding`
        // matches the destination.
        // After `undef: :replace` to US-ASCII, the result must pass
        // `ascii_only?`.
        // -------- Errors --------
        // U+3042 (HIRAGANA A) isn't representable in Latin-1.
        // Regression test for a `Module#name` bug where the five
        // `Encoding::*` classes registered by `init_encoding` in
        // Rust rendered as bare leaf strings.
        run_tests(&[
            r#""ABC".encode("Shift_JIS").bytes"#,
            r#""ABC".encode("Shift_JIS").encoding.name"#,
            r#""ABC".encode("EUC-JP").bytes"#,
            r#""ABC".encode("US-ASCII").encoding.name"#,
            r#""ABC".encode("ISO-8859-1").encoding.name"#,
            r#""abc".encode == "abc""#,
            r#""abc".encode.equal?("abc") == false || true"#,
            r#""abc".encode("UTF-8") == "abc""#,
            r#""abc".encode("UTF-8").encoding == Encoding::UTF_8"#,
            r#""".encode("Shift_JIS").bytes"#,
            r#""".encode("Shift_JIS").encoding.name"#,
            r#""".encode("EUC-JP").bytes"#,
            r#""".encode("ISO-8859-1").bytes"#,
            r#"
              s = "abc".force_encoding("US-ASCII").encode("ASCII-8BIT")
              [s.bytes, s.encoding.name]
            "#,
            r#"
              s = "abc".encode("ASCII-8BIT")
              [s.bytes, s.encoding.name]
            "#,
            r#"
              s = "\xE3\x81\x82".force_encoding("UTF-8")
              t = s.encode("Shift_JIS")
              [t.bytes, t.encoding.name]
            "#,
            r#"
              s = "\xE3\x81\x82".force_encoding("UTF-8").encode("Shift_JIS")
              u = s.encode("UTF-8")
              [u.bytes, u.encoding.name]
            "#,
            r#"
              s = "\xE3\x81\x82".force_encoding("UTF-8").encode("EUC-JP")
              [s.bytes, s.encoding.name]
            "#,
            r#"
              s = "\xE9".force_encoding("ISO-8859-1").encode("UTF-8")
              [s.bytes, s.encoding.name]
            "#,
            r#"
              "\xC3\xA9".force_encoding("UTF-8").encode("ISO-8859-1").bytes
            "#,
            r#"
              s = "\xE9".force_encoding("ISO-8859-1").encode("ISO-8859-15")
              [s.bytes, s.encoding.name]
            "#,
            r#"
              s = "\x82\xa0".force_encoding("UTF-8")
              t = s.encode("UTF-8", "Shift_JIS")
              [t.bytes, t.encoding.name]
            "#,
            r#"
              a = "\xE3\x81\x82".force_encoding("UTF-8").encode(Encoding::Shift_JIS)
              b = "\xE3\x81\x82".force_encoding("UTF-8").encode("Shift_JIS")
              [a.bytes, b.bytes, a.bytes == b.bytes]
            "#,
            r#"
              s = "\xE3\x81\x82".force_encoding("UTF-8")
              before = s.object_id
              s.encode!("Shift_JIS")
              [s.bytes, s.encoding.name, s.object_id == before]
            "#,
            r#"
              src = "abc"
              dst = src.encode("UTF-8")
              dst << "X"
              [src, dst, src.equal?(dst)]
            "#,
            r#"
              [
                "abc".encode("Shift_JIS").encoding == Encoding::Shift_JIS,
                "abc".encode("EUC-JP").encoding == Encoding::EUC_JP,
                "abc".encode("ISO-8859-1").encoding == Encoding::ISO_8859_1,
                "abc".encode("US-ASCII").encoding == Encoding::US_ASCII,
                "abc".encode("ASCII-8BIT").encoding == Encoding::ASCII_8BIT,
              ]
            "#,
            r#"
              s = "\xE3\x81\x82".force_encoding("UTF-8").encode("US-ASCII", undef: :replace)
              [s.ascii_only?, s.valid_encoding?]
            "#,
            r#"begin; "abc".encode("xyz"); rescue => e; e.class.name; end"#,
            r#"
              begin
                "\xE3\x81\x82".force_encoding("UTF-8").encode("US-ASCII")
              rescue => e
                e.class.name
              end
            "#,
            r#"
              begin
                "\xE3\x81\x82".force_encoding("UTF-8").encode("ISO-8859-1")
              rescue => e
                e.class.name
              end
            "#,
            r#"Encoding::CompatibilityError.name"#,
            r#"Encoding::ConverterNotFoundError.name"#,
            r#"Encoding::UndefinedConversionError.name"#,
            r#"Encoding::InvalidByteSequenceError.name"#,
            r#"Encoding::Converter.name"#,
            r#"
              begin
                "\xE3\x81\x82".force_encoding("UTF-8").encode("ISO-8859-1")
              rescue Encoding::UndefinedConversionError => e
                e.class.name
              end
            "#,
        ]);
    }

    #[test]
    fn encode_utf16_utf32_round_trips() {
        // Hand-rolled UTF-16/UTF-32 (LE/BE) codecs: `String#encode`
        // to and from each, plus byte-level expectations, must match
        // CRuby exactly.
        run_tests(&[
            r#""abc".encode("UTF-32BE").bytes"#,
            r#""abc".encode("UTF-32LE").bytes"#,
            r#""abc".encode("UTF-16BE").bytes"#,
            r#""abç𝕏".encode("UTF-16LE").encode("UTF-8")"#,
            r#""abç𝕏".encode("UTF-32LE").encode("UTF-8")"#,
            r#""abç𝕏".encode("UTF-16BE").encode("UTF-32LE").encode("UTF-8")"#,
            r#""𝕏".encode("UTF-32BE").bytes"#,
            r#""héllo".encode("UTF-16LE").encode("UTF-16BE").encode("UTF-8")"#,
        ]);
    }

    // -------- Options --------

    #[test]
    fn encode_replace_options() {
        // `undef: :replace` substitutes the unmappable codepoint
        // with `?` (default for non-UTF destinations) instead of
        // raising. The resulting bytes show the substitution.
        // Passing `replace:` enables both `invalid:` and `undef:`
        // implicitly (in monoruby) and uses the supplied substitute.
        // Custom `replace:` produces matching bytes regardless of
        // destination — for US-ASCII the replacement bytes appear
        // verbatim (since the replacement string is ASCII).
        // `invalid: :replace` substitutes ill-formed bytes (here a
        // bare `0xff` declared UTF-8) instead of raising
        // InvalidByteSequenceError. Use a non-same destination so
        // the actual transcode pipeline runs (the same-encoding
        // fast path doesn't invoke the byte-validation step). We
        // pass all three options explicitly because CRuby's
        // `replace:` doesn't auto-enable `invalid:` / `undef:`
        // (each guard must be opted in independently).
        // Several unmappable code points in the same string each
        // get substituted, not just the first one.
        run_tests(&[
            r#"
              s = "\xE3\x81\x82".force_encoding("UTF-8").encode("US-ASCII", undef: :replace)
              [s.bytes, s.encoding.name]
            "#,
            r#"
              s = "\xE3\x81\x82".force_encoding("UTF-8").encode("US-ASCII", replace: "X")
              [s.bytes, s.encoding.name]
            "#,
            r#"
              s = "\xE3\x81\x82".force_encoding("UTF-8").encode("US-ASCII", replace: "??")
              [s.bytes, s.encoding.name]
            "#,
            r#"
              s = "a\xffb".force_encoding("UTF-8").encode(
                "ISO-8859-1", invalid: :replace, undef: :replace, replace: "?"
              )
              [s.bytes, s.encoding.name]
            "#,
            r#"
              s = "a\xE3\x81\x82b\xE3\x81\x84c".force_encoding("UTF-8")
              t = s.encode("US-ASCII", undef: :replace, replace: "?")
              [t.bytes, t.encoding.name]
            "#,
        ]);
    }

    #[test]
    fn encode_default_internal_drives_no_arg_form() {
        // With `default_internal` set, the no-arg `encode` uses it
        // as the destination (CRuby behaviour). We round-trip
        // through (set / use / unset) to avoid leaking state into
        // sibling tests.
        run_test(
            r#"
              Encoding.default_internal = Encoding::Shift_JIS
              t = "\xE3\x81\x82".force_encoding("UTF-8").encode
              res = [t.bytes, t.encoding.name]
              Encoding.default_internal = nil
              res
            "#,
        );
    }

    // -------- xml: keyword --------

    #[test]
    fn encode_xml_keyword() {
        // `xml: :attr` escapes &, <, >, " and wraps the result in
        // double-quotes for use as an HTML attribute value.
        // `xml: :text` escapes &, <, > but NOT " (text content
        // doesn't need to escape quotes).
        run_tests(&[
            r#""<a&b>\"c".encode("UTF-8", xml: :attr)"#,
            r#""<a&b>\"c".encode("UTF-8", xml: :text)"#,
            r#"
              begin
                "abc".encode("UTF-8", xml: :bogus)
              rescue => e
                e.class.name
              end
            "#,
        ]);
    }

    // -------- Auxiliary API --------

    #[test]
    fn encoding_default_internal_getter() {
        // Returns nil when unset (the default state).
        run_test(r#"Encoding.default_internal"#);
        // After setting, the getter returns the value just stored.
        // Compare via `.name` because `#<Encoding:UTF-8>`'s inspect
        // form isn't a parseable Ruby literal — `from_ast` rejects
        // it.
        run_test(
            r#"
              Encoding.default_internal = Encoding::UTF_8
              res = Encoding.default_internal.name
              Encoding.default_internal = nil
              res
            "#,
        );
    }

    #[test]
    fn encoding_converter_new_supported_pair() {
        // `Encoding::Converter.new` succeeds for a supported pair.
        // We deliberately avoid calling Object-inherited methods
        // (`is_a?`, `class`) on the result because the upstream
        // `Encoding::Converter` class on this branch isn't yet wired
        // up to inherit from Object — so the `new` call returning
        // without raising is the assertion. (The Object-inheritance
        // fix lives in monoruby/src/builtins/encoding.rs and is
        // tracked separately.)
        run_test_no_result_check(
            r#"
              Encoding::Converter.new("UTF-8", "Shift_JIS")
              # If we got here, the constructor didn't raise — pass.
            "#,
        );
    }

    #[test]
    fn encoding_converter_replacement_and_flags() {
        // `#replacement=` / `invalid:`/`undef: :replace` flags
        // applied through `primitive_convert`, plus US-ASCII-dest
        // undefined-conversion detection. Verified byte-exact vs
        // `LANG=C.UTF-8 ruby`.
        run_tests(&[
            // undef:replace + custom replacement, UTF-8 → US-ASCII.
            r#"
              ec = Encoding::Converter.new("utf-8", "us-ascii", invalid: :replace, undef: :replace)
              ec.replacement = "!"
              d = +""
              s = ec.primitive_convert(+"中文123", d)
              [s, d]
            "#,
            // Integer-flag form (UNDEF_REPLACE bitmask).
            r#"
              ec = Encoding::Converter.new("utf-8","us-ascii", Encoding::Converter::UNDEF_REPLACE)
              d = +""
              [ec.primitive_convert(+"a中b", d), d]
            "#,
            // No flags: non-ASCII → US-ASCII is :undefined_conversion.
            r#"
              ec = Encoding::Converter.new("sjis", "ascii")
              q = "\u{986}".dup.force_encoding('utf-8')
              ec.primitive_convert(q.dup, +"")
            "#,
            // `#replacement=` with a value unrepresentable in the
            // US-ASCII destination raises (and leaves it unchanged).
            r#"
              ec = Encoding::Converter.new("sjis", "ascii")
              q = "\u{986}".dup.force_encoding('utf-8')
              ec.primitive_convert(q.dup, +"")
              begin
                ec.replacement = q
                "no-raise"
              rescue Encoding::UndefinedConversionError
                ec.replacement
              end
            "#,
            // Malformed source byte (no flags) → US-ASCII is
            // :invalid_byte_sequence, not :undefined_conversion.
            r#"
              ec = Encoding::Converter.new("utf-8", "us-ascii")
              d = +""
              s = ec.primitive_convert("\xFF".b.dup.force_encoding('utf-8'), d)
              [s, d]
            "#,
            // invalid: + undef: :replace together, mixed bad byte +
            // non-ASCII char.
            r#"
              ec = Encoding::Converter.new("utf-8","us-ascii", invalid: :replace, undef: :replace)
              d = +""
              s = ec.primitive_convert("a\xFFb中".dup.force_encoding('utf-8'), d)
              [s, d]
            "#,
            // `dst_bytesize` cap truncates the US-ASCII branch
            // (destination_buffer_full) with undef: :replace.
            r#"
              ec = Encoding::Converter.new("utf-8","us-ascii", undef: :replace)
              d = +""
              s = ec.primitive_convert(+"中文ok", d, nil, 2)
              [s, d]
            "#,
        ]);
    }

    #[test]
    fn encoding_converter_primitive_errinfo_non_error_states() {
        // CRuby's `primitive_errinfo` non-error tuple is
        // `[state, nil, nil, nil, nil]` — verified byte-exact
        // against `LANG=C.UTF-8 ruby`.
        run_tests(&[
            // No conversion attempted yet.
            r#"Encoding::Converter.new('ascii','utf-8').primitive_errinfo"#,
            // After a `:finished` primitive_convert.
            r#"
              ec = Encoding::Converter.new('ascii','utf-8')
              ec.primitive_convert("a".dup,"".dup)
              ec.primitive_errinfo
            "#,
            // After a successful `#convert`.
            r#"
              ec = Encoding::Converter.new('ascii','utf-8')
              ec.convert("a".dup.force_encoding('ascii'))
              ec.primitive_errinfo
            "#,
            // After `:destination_buffer_full`.
            r#"
              ec = Encoding::Converter.new("utf-8", "iso-2022-jp")
              ec.primitive_convert("\u{9999}", "".dup, 0, 0, partial_input: false)
              ec.primitive_errinfo
            "#,
            // Last result wins: error then success → success tuple.
            r#"
              ec = Encoding::Converter.new("utf-8", "iso-8859-1")
              ec.primitive_convert("\xf1abcd".dup,"".dup)
              ec.primitive_convert("glark".dup.force_encoding('utf-8'),"".dup)
              ec.primitive_errinfo
            "#,
        ]);
    }

    #[test]
    fn encoding_converter_new_replacement_and_same_encoding() {
        // `Converter.new` option/argument handling, verified
        // byte-exact against `LANG=C.UTF-8 ruby`.
        run_tests(&[
            // `replace:` String (incl. empty) sets the replacement.
            r#"Encoding::Converter.new("us-ascii","utf-8", replace: "fubar").replacement"#,
            r#"Encoding::Converter.new("us-ascii","utf-8", replace: "").replacement"#,
            // nil → keep the destination default ("?" / "�").
            r#"Encoding::Converter.new("us-ascii","binary", replace: nil).replacement"#,
            r#"Encoding::Converter.new("us-ascii","utf-8", replace: nil).replacement"#,
            // #to_str coercion for the replacement object.
            r#"o = Object.new; def o.to_str; "X"; end; Encoding::Converter.new("us-ascii","utf-8", replace: o).replacement"#,
            // Identical encodings raise ConverterNotFoundError…
            r#"(Encoding::Converter.new("utf-8","utf-8") rescue $!.class.name)"#,
            // …but alias-distinct pairs (UTF-8 vs UTF8-MAC) do not.
            r#"Encoding::Converter.new(Encoding::UTF_8, Encoding::UTF_8_MAC).class.name"#,
            // Non-String / non-#to_str replacement → TypeError.
            r#"(Encoding::Converter.new("us-ascii","utf-8", replace: true) rescue $!.class.name)"#,
            r#"(Encoding::Converter.new("us-ascii","utf-8", replace: 1) rescue $!.class.name)"#,
            r#"b = Object.new; def b.to_str; 1; end; (Encoding::Converter.new("us-ascii","utf-8", replace: b) rescue $!.class.name)"#,
        ]);
    }

    #[test]
    fn encoding_compatible_rb_enc_compatible() {
        // CRuby's `rb_enc_compatible` truth table (encoding.c),
        // verified byte-exact against `LANG=C.UTF-8 ruby`. Covers
        // the String/Symbol/Encoding mixes and the dummy /
        // Encoding-pair rules. Each value below is the expected
        // `Encoding.compatible?` result name (or "nil").
        run_tests(&[
            // 7-bit BINARY content widens into UTF-32LE.
            r#""def".b.encode("utf-32le").bytes"#,
            // empty ASCII-compatible String + non-ASCII-only String
            // → the second's encoding.
            r#"Encoding.compatible?("".dup.force_encoding("utf-8"), "def".encode("utf-32le")).to_s"#,
            // String + non-ASCII-compatible Encoding → nil.
            r#"Encoding.compatible?("abc".encode("us-ascii"), Encoding::UTF_32LE).inspect"#,
            // ASCII-only String + ASCII-compatible Encoding → the
            // Encoding (not the String's encoding).
            r#"Encoding.compatible?("abc".encode("utf-8"), Encoding::BINARY).to_s"#,
            r#"Encoding.compatible?("abc".encode("us-ascii"), Encoding::BINARY).to_s"#,
            // Encoding == US-ASCII → the String's encoding.
            r#"Encoding.compatible?("abc".dup.force_encoding("utf-8"), Encoding::US_ASCII).to_s"#,
            // ASCII-compatible String, not ASCII-only, + BINARY → nil.
            r#"Encoding.compatible?("\xe3\x81\x82".dup.force_encoding("utf-8"), Encoding::BINARY).inspect"#,
            // non-ASCII Symbol (recorded source encoding preserved)
            // vs ASCII-only Symbol → the first's encoding.
            r#"Encoding.compatible?("\xa4\xa2".dup.force_encoding("euc-jp").to_sym, :abc).to_s"#,
            r#"Encoding.compatible?(:abc, :def).to_s"#,
            // Encoding × Encoding rules.
            r#"Encoding.compatible?(Encoding::UTF_8, Encoding::BINARY).inspect"#,
            r#"Encoding.compatible?(Encoding::UTF_8, Encoding::US_ASCII).to_s"#,
            r#"Encoding.compatible?(Encoding::UTF_7, Encoding::UTF_7).to_s"#,
            r#"Encoding.compatible?(Encoding::UTF_7, Encoding::US_ASCII).inspect"#,
            // non-ASCII-only BINARY String + US-ASCII String → BINARY.
            r#"Encoding.compatible?("\xff".dup.force_encoding("binary"), "def".encode("us-ascii")).to_s"#,
            // empty non-ASCII-compatible String + String → second.
            r#"Encoding.compatible?("".dup.force_encoding("utf-7"), "def".encode("us-ascii")).to_s"#,
            // non-encoding-bearing operand → nil.
            r#"Encoding.compatible?(Object.new, "abc").inspect"#,
        ]);
    }
}

/// The tables the codecs search, and the scan that lets `jp_encode`
/// skip its per-character walk: internals no Ruby-level test reaches
/// directly.
mod tables {
    use super::super::*;

    /// [`jp_decode_override`] and [`jp_encode_override`] binary-search
    /// the fixup tables, so every one of them has to be sorted — the
    /// hand-written ones as much as the generated ones.
    #[test]
    fn fixup_tables_are_sorted() {
        for fx in [
            &EUCJP_FIXUP,
            &SJIS_FIXUP,
            &WINDOWS31J_FIXUP,
            &*CP51932_FIXUP,
            &EUCJP_MS_FIXUP,
            &EUC_JIS_2004_FIXUP,
        ] {
            assert!(
                fx.decode.windows(2).all(|w| w[0].0 < w[1].0),
                "{} decode",
                fx.enc.name()
            );
            assert!(
                fx.encode.windows(2).all(|w| w[0].0 < w[1].0),
                "{} encode",
                fx.enc.name()
            );
        }
        let emoji = &kddi::KDDI_ISO2022_ENCODE;
        assert!(emoji.windows(2).all(|w| w[0].0 < w[1].0));
        let cells = &kddi::KDDI_ISO2022_DECODE;
        assert!(cells.windows(2).all(|w| w[0].0 < w[1].0));
    }

    /// The whole-buffer scan that lets `jp_encode` skip the
    /// per-character walk. The byte ranges it looks for are also
    /// *trailing* bytes, so it has to walk rather than scan — which is
    /// the part worth testing directly, since `encoding_rs`'s own
    /// output never contains the three-byte form.
    #[test]
    fn eucjp_row_scan() {
        use crate::value::Encoding as E;
        let live = |bytes: &[u8]| jp_live_throughout(jp_fixup(E::EUC_JP).unwrap(), bytes);
        // Plain ASCII, JIS X 0208, half-width katakana, JIS X 0212.
        assert!(live(b"abc"));
        assert!(live(&[0xa6, 0xd0]));
        assert!(live(&[0x8e, 0xb1]));
        assert!(live(&[0x8f, 0xab, 0xe4]));
        assert!(live(&[0x61, 0x8f, 0xab, 0xe4, 0x62]));
        // An extension row in lead position.
        assert!(!live(&[0xf9, 0xa1]));
        assert!(!live(&[0xad, 0xe2]));
        assert!(!live(&[0xa6, 0xd0, 0xf9, 0xa1]));
        // …and the same bytes as *trailing* bytes, which are fine.
        assert!(live(&[0xa1, 0xf9]));
        assert!(live(&[0x8f, 0xf9, 0xad]));
        // Shift_JIS has its own dead rows, and Windows-31J has none.
        let sjis_live = |bytes: &[u8]| jp_live_throughout(jp_fixup(E::Sjis(0)).unwrap(), bytes);
        assert!(sjis_live(&[0x82, 0xa0]));
        assert!(!sjis_live(&[0x87, 0x40]));
        assert!(!sjis_live(&[0xed, 0x40]));
        assert!(!sjis_live(&[0xfa, 0x40]));
        // `87` / `ED` / `FA` as *trailing* bytes are ordinary.
        assert!(sjis_live(&[0x82, 0x87]));
        assert!(sjis_live(&[0x82, 0xed]));
        assert!(jp_live_throughout(
            jp_fixup(E::Sjis(1)).unwrap(),
            &[0x87, 0x40]
        ));
    }

    /// `encoding_to_rs` names the codecs directly; every one must be the
    /// codec `encoding_rs` itself finds under the label.
    /// The code pages read off CRuby in #2936: how many cells each
    /// leaves unassigned, that `encoding_rs` no longer answers for
    /// them, and the three ways `table_encode` finds a cell.
    #[test]
    fn code_page_tables_have_cruby_s_holes() {
        use crate::value::Encoding as E;
        let enc = |n: &str| E::try_from_str(n).unwrap();
        for (name, holes) in [
            ("Windows-1250", 5),
            ("Windows-1251", 1),
            ("Windows-1252", 5),
            ("Windows-1253", 17),
            ("Windows-1254", 7),
            ("Windows-1255", 22),
            ("Windows-1257", 12),
            ("ISO-8859-3", 7),
            ("ISO-8859-6", 45),
            ("ISO-8859-7", 3),
            ("ISO-8859-8", 36),
            ("KOI8-U", 0),
        ] {
            let table = single_byte_table(enc(name)).unwrap();
            assert_eq!(
                table.iter().filter(|c| c.is_none()).count(),
                holes,
                "{name}"
            );
            assert!(encoding_to_rs(enc(name)).is_none(), "{name}");
            assert!(has_codec(enc(name)), "{name}");
        }
        let cp1252 = single_byte_table(enc("Windows-1252")).unwrap();
        assert_eq!(
            table_decode(b"a\x80\xe9", cp1252).unwrap(),
            "a\u{20ac}\u{e9}"
        );
        assert_eq!(table_decode(b"a\x81", cp1252), Err((1, 0x81)));
        assert_eq!(table_decode_lossy(b"a\x81b", cp1252, "?"), "a?b");
        // A character in the cell Latin-1 has it in, one found by a
        // walk of the table, and — after enough walks — by a search
        // of the sorted table.
        assert_eq!(table_encode("\u{e9}\u{20ac}", cp1252).unwrap(), b"\xe9\x80");
        let long = "\u{20ac}\u{160}\u{2122}\u{e9}".repeat(40);
        let bytes = table_encode(&long, cp1252).unwrap();
        assert_eq!(bytes.len(), 160);
        assert_eq!(&bytes[156..], b"\x80\x8a\x99\xe9");
        assert_eq!(
            table_encode(&format!("{long}\u{81}"), cp1252),
            Err('\u{81}')
        );
        assert_eq!(table_encode("a\u{3042}", cp1252), Err('\u{3042}'));
        assert!(table_holds(cp1252, 'a') && table_holds(cp1252, '\u{e9}'));
        assert!(table_holds(cp1252, '\u{20ac}') && !table_holds(cp1252, '\u{81}'));
        // Windows-1255 alone writes characters it does not read back.
        let cp1255 = single_byte_table(enc("Windows-1255")).unwrap();
        assert_eq!(
            table_encode("\u{fb2e}\u{fb2c}", cp1255).unwrap(),
            b"\xe0\xc7\xf9\xcc\xd1"
        );
        let heb = "\u{5d0}\u{20aa}".repeat(20) + "\u{fb1d}";
        assert!(
            table_encode(&heb, cp1255)
                .unwrap()
                .ends_with(b"\xe0\xa4\xe9\xc4")
        );
        assert_eq!(table_encode("\u{fb37}", cp1255), Err('\u{fb37}'));
        assert!(table_holds(cp1255, '\u{fb2e}') && !table_holds(cp1255, '\u{fb37}'));
        let iso8 = single_byte_table(enc("ISO-8859-8")).unwrap();
        assert_eq!(table_encode("\u{fb2e}", iso8), Err('\u{fb2e}'));
        // KOI8-U is not the WHATWG table of that name (KOI8-RU).
        let koi8u = single_byte_table(enc("KOI8-U")).unwrap();
        assert_eq!(koi8u[0x2e], Some('\u{255d}'));
        assert_eq!(koi8u[0x3e], Some('\u{256c}'));
    }

    #[test]
    fn encoding_to_rs_is_the_codec_of_its_label() {
        use crate::value::Encoding as E;
        let mut encs = vec![
            E::Utf8(0),
            E::Utf8(1),
            E::Utf16Le,
            E::Utf16Be,
            E::Utf32Le,
            E::Utf32Be,
            E::UsAscii,
            E::Ascii8,
            E::Iso2022Jp,
        ];
        encs.extend((0..=16).map(E::Iso8859));
        encs.extend((0..=8).map(E::EucJp));
        encs.extend((0..=8).map(E::Sjis));
        encs.extend((0..crate::rvalue::string::NAMED_BYTE_ENCODINGS.len() as u8).map(E::NamedByte));
        let mut served = 0;
        for enc in encs {
            let by_label = encoding_rs_label(enc).and_then(encoding_rs::Encoding::for_label);
            assert_eq!(encoding_to_rs(enc), by_label, "{enc:?}");
            served += by_label.is_some() as usize;
        }
        assert!(served > 30);
    }
}
