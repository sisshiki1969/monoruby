use super::*;
use crate::value::transcode::*;
use crate::value::transcode_bytes_with_opts;

//
// Encoding class and encoding-related String methods
//

pub(super) fn encoding_class(globals: &Globals) -> ClassId {
    globals
        .store
        .get_constant_noautoload(OBJECT_CLASS, IdentId::ENCODING)
        .unwrap()
        .as_class_id()
}

/// `v` is one of the `Encoding` singletons. Compared by the real class:
/// an Encoding can be given a singleton class, and `v.class()` would
/// then be that.
pub(super) fn is_encoding_object(globals: &Globals, v: Value) -> bool {
    !v.is_packed_value() && v.real_class(&globals.store).id() == encoding_class(globals)
}

/// Map a constant-style encoding name (`SHIFT_JIS`, `EUC_JP`,
/// `Windows_1252`, …) to the canonical CRuby name (`Shift_JIS`,
/// `EUC-JP`, `Windows-1252`). Most encodings just translate
/// underscores to hyphens; a handful (Shift_JIS, eucJP-ms, …) need
/// explicit overrides because CRuby uses mixed-case or keeps
/// underscores.
/// The `Encoding::<NAME>` constants an encoding *name* contributes, per
/// CRuby's `set_encoding_const`:
///
/// - a name starting with a digit (`"646"`) contributes none;
/// - a name that already spells a constant (leading uppercase, then
///   only alphanumerics and underscores) is registered as written;
/// - otherwise every non-alphanumeric character becomes `_` and a
///   leading lowercase letter is upcased — that spelling is registered
///   when the name carries an uppercase letter anywhere
///   (`"eucJP-ms"` → `EucJP_ms`, but `"euc-jp-ms"` → nothing here);
/// - and a name carrying a lowercase letter anywhere also gets the
///   all-uppercase spelling (`"Windows-31J"` → `WINDOWS_31J`).
///
/// Verified name for name against CRuby 4.0: the set below is exactly
/// `Encoding.constants` for every name in `Encoding.name_list`.
fn encoding_const_names(name: &str) -> Vec<String> {
    let mut out: Vec<String> = vec![];
    let Some(first) = name.chars().next() else {
        return out;
    };
    if first.is_ascii_digit() {
        return out;
    }
    let has_upper = name.bytes().any(|b| b.is_ascii_uppercase());
    let has_lower = name.bytes().any(|b| b.is_ascii_lowercase());
    if first.is_ascii_uppercase() && name.bytes().all(|b| b.is_ascii_alphanumeric() || b == b'_') {
        out.push(name.to_string());
    }
    let mut sanitized: String = name
        .bytes()
        .map(|b| {
            if b.is_ascii_alphanumeric() {
                b as char
            } else {
                '_'
            }
        })
        .collect();
    // SAFETY of the index: `sanitized` is ASCII by construction and
    // `name` is non-empty, so byte 0 is a whole character.
    sanitized.replace_range(0..1, &sanitized[0..1].to_ascii_uppercase());
    if has_upper && !out.contains(&sanitized) {
        out.push(sanitized.clone());
    }
    if has_lower {
        let upper = sanitized.to_ascii_uppercase();
        if !out.contains(&upper) {
            out.push(upper);
        }
    }
    out
}

pub(super) fn canonical_encoding_name(name: &str) -> &'static str {
    match name {
        // Underscore-preserving / mixed-case names CRuby exposes.
        "SHIFT_JIS" | "Shift_JIS" => "Shift_JIS",
        "EUCJP_MS" => "eucJP-ms",
        // CRuby's canonical name for code page 850 is `CP850`, with
        // `IBM850` as the alias — the other way round from the rest of
        // the family — and the stateless ISO-2022-JP variant is
        // lower-case (#1520).
        "IBM850" => "CP850",
        "STATELESS_ISO_2022_JP" => "stateless-ISO-2022-JP",
        "EUC_JIS_2004" => "EUC-JIS-2004",
        "STATELESS_ISO_2022_JP_KDDI" => "stateless-ISO-2022-JP-KDDI",
        // The constant is `Encoding::EBCDIC_CP_US`, the name `IBM037`
        // (#1555).
        "EBCDIC_CP_US" => "IBM037",
        "Windows_874" => "Windows-874",
        // The carrier sets, whose names carry the vendor's own
        // capitalisation (#1573).
        "SJIS_DOCOMO" => "SJIS-DoCoMo",
        "SJIS_KDDI" => "SJIS-KDDI",
        "SJIS_SOFTBANK" => "SJIS-SoftBank",
        "UTF8_DOCOMO" => "UTF8-DoCoMo",
        "UTF8_KDDI" => "UTF8-KDDI",
        "UTF8_SOFTBANK" => "UTF8-SoftBank",
        "ISO_2022_JP_2" => "ISO-2022-JP-2",
        "ISO_2022_JP_KDDI" => "ISO-2022-JP-KDDI",
        // CRuby spells the Mac OS script encodings with a lowercase
        // `mac` — everywhere but `MacJapanese`, which keeps the capital
        // (#1471). The constant is `Encoding::MacRoman` either way.
        "MacRoman" => "macRoman",
        "MacCyrillic" => "macCyrillic",
        "MacCentEuro" => "macCentEuro",
        "MacCroatian" => "macCroatian",
        "MacGreek" => "macGreek",
        "MacIceland" => "macIceland",
        "MacRomania" => "macRomania",
        "MacThai" => "macThai",
        "MacTurkish" => "macTurkish",
        "MacUkraine" => "macUkraine",
        // Defaults: replace `_` with `-`. The `match` returns
        // `&'static str`, but the input is also `&'static str` from
        // the call site (a literal name in the constant table). The
        // wildcard arm uses a `Box::leak` trick at startup time —
        // the encoding table is initialized once.
        _ => Box::leak(name.replace('_', "-").into_boxed_str()),
    }
}

/// CRuby 4.0's `Encoding.list`, by canonical name: an encoding's index
/// (`rb_enc_to_index`, what a C extension sees) is its position here.
/// The first twelve are CRuby's preserved indices
/// (`RUBY_ENCINDEX_ASCII_8BIT` … `RUBY_ENCINDEX_Windows_31J`); the rest
/// is the order its encoding database registers them in.
const CRUBY_ENCODING_ORDER: &[&str] = &[
    "ASCII-8BIT",
    "UTF-8",
    "US-ASCII",
    "UTF-16BE",
    "UTF-16LE",
    "UTF-32BE",
    "UTF-32LE",
    "UTF-16",
    "UTF-32",
    "UTF8-MAC",
    "EUC-JP",
    "Windows-31J",
    "Big5",
    "Big5-HKSCS",
    "Big5-UAO",
    "CESU-8",
    "CP949",
    "Emacs-Mule",
    "EUC-KR",
    "EUC-TW",
    "GB18030",
    "GBK",
    "ISO-8859-1",
    "ISO-8859-2",
    "ISO-8859-3",
    "ISO-8859-4",
    "ISO-8859-5",
    "ISO-8859-6",
    "ISO-8859-7",
    "ISO-8859-8",
    "ISO-8859-9",
    "ISO-8859-10",
    "ISO-8859-11",
    "ISO-8859-13",
    "ISO-8859-14",
    "ISO-8859-15",
    "ISO-8859-16",
    "KOI8-R",
    "KOI8-U",
    "Shift_JIS",
    "Windows-1250",
    "Windows-1251",
    "Windows-1252",
    "Windows-1253",
    "Windows-1254",
    "Windows-1257",
    "IBM437",
    "IBM720",
    "IBM737",
    "IBM775",
    "CP850",
    "IBM852",
    "CP852",
    "IBM855",
    "CP855",
    "IBM857",
    "IBM860",
    "IBM861",
    "IBM862",
    "IBM863",
    "IBM864",
    "IBM865",
    "IBM866",
    "IBM869",
    "Windows-1258",
    "GB1988",
    "macCentEuro",
    "macCroatian",
    "macCyrillic",
    "macGreek",
    "macIceland",
    "macRoman",
    "macRomania",
    "macThai",
    "macTurkish",
    "macUkraine",
    "CP950",
    "CP951",
    "IBM037",
    "stateless-ISO-2022-JP",
    "eucJP-ms",
    "CP51932",
    "EUC-JIS-2004",
    "GB2312",
    "GB12345",
    "ISO-2022-JP",
    "ISO-2022-JP-2",
    "CP50220",
    "CP50221",
    "Windows-1256",
    "Windows-1255",
    "TIS-620",
    "Windows-874",
    "MacJapanese",
    "UTF-7",
    "UTF8-DoCoMo",
    "SJIS-DoCoMo",
    "UTF8-KDDI",
    "SJIS-KDDI",
    "ISO-2022-JP-KDDI",
    "stateless-ISO-2022-JP-KDDI",
    "UTF8-SoftBank",
    "SJIS-SoftBank",
];

pub(super) fn init_encoding(globals: &mut Globals) {
    let enc = globals.define_class_under_obj("Encoding");
    let val = Value::object(enc.id());
    globals
        .store
        .set_ivar(
            val,
            IdentId::_NAME,
            Value::string_usascii_from_str("#<Encoding:BINARY (ASCII-8BIT)>"),
        )
        .unwrap();
    globals
        .store
        .set_ivar(
            val,
            IdentId::_ENCODING,
            Value::string_usascii_from_str("ASCII-8BIT"),
        )
        .unwrap();
    globals.register_encoding_object(val, Encoding::Ascii8);
    globals.set_constant(enc.id(), IdentId::ASCII_8BIT, val);
    globals.set_constant_by_str(enc.id(), "BINARY", val);
    // `(canonical display name, encoding object)` for every constant
    // registered below, so the CRuby-spelling pass afterwards can find
    // each encoding's object without re-deriving it.
    let mut registered: Vec<(&'static str, Value)> = vec![];
    // Add encoding constants (placeholder objects for compatibility).
    // monoruby does not actually support these encodings natively, but the
    // constants must exist so that code like `str.encoding == Encoding::UTF_16LE`
    // can evaluate to false.
    for name in [
        "UTF_8",
        "UTF_16LE",
        "UTF_16BE",
        "UTF_16",
        "UTF_32LE",
        "UTF_32BE",
        "UTF_32",
        "US_ASCII",
        "ISO_8859_1",
        "ISO_8859_2",
        "ISO_8859_3",
        "ISO_8859_4",
        "ISO_8859_5",
        "ISO_8859_6",
        "ISO_8859_7",
        "ISO_8859_8",
        "ISO_8859_9",
        "ISO_8859_10",
        "ISO_8859_11",
        "ISO_8859_13",
        "ISO_8859_14",
        "ISO_8859_15",
        "ISO_8859_16",
        "Shift_JIS",
        "SHIFT_JIS",
        "EUC_JP",
        "ISO_2022_JP",
        "Windows_1250",
        "Windows_1251",
        "Windows_1252",
        "Windows_1253",
        "Windows_1254",
        "Windows_1255",
        "Windows_1256",
        "Windows_1257",
        "Windows_1258",
        "Windows_31J",
        "IBM437",
        "IBM737",
        "IBM775",
        "IBM850",
        "IBM852",
        "IBM855",
        "IBM857",
        "IBM860",
        "IBM861",
        "IBM862",
        "IBM863",
        "IBM864",
        "IBM865",
        "IBM866",
        "IBM869",
        "KOI8_R",
        "KOI8_U",
        "GB2312",
        "GBK",
        "GB18030",
        "Big5",
        "EUC_KR",
        "EUC_TW",
        "CP949",
        "TIS_620",
        // Registered in #1555: the Arabic / Thai DOS pages, the ISO-646
        // Chinese variant, the two DOS pages CRuby keeps apart from
        // their IBM namesakes, the Big5 variants, EBCDIC, and the two
        // stateful ISO-2022-JP variants.
        "IBM720",
        "Windows_874",
        "GB1988",
        "CP852",
        "CP855",
        "CP950",
        "CP951",
        "EBCDIC_CP_US",
        "ISO_2022_JP_2",
        "ISO_2022_JP_KDDI",
        "MacJapanese",
        "EUCJP_MS",
        "CP51932",
        "STATELESS_ISO_2022_JP",
        // The last two of the EUC-JP family, which needed the variant
        // index to keep a name of their own (#1562).
        "EUC_JIS_2004",
        "STATELESS_ISO_2022_JP_KDDI",
        // Additional encodings exercised by ruby/spec. Aliases that
        // share an *object* with an existing constant (BINARY ↔
        // ASCII-8BIT, ASCII ↔ US-ASCII, CP65001 ↔ UTF-8) are handled
        // separately below so the constants compare equal under
        // object-identity `==`.
        "UTF_7",
        "CP50220",
        "CP50221",
        "Emacs_Mule",
        "Big5_HKSCS",
        "Big5_UAO",
        "GB12345",
        "MacCyrillic",
        "MacCentEuro",
        "MacCroatian",
        "MacGreek",
        "MacIceland",
        "MacRoman",
        "MacRomania",
        "MacThai",
        "MacTurkish",
        "MacUkraine",
        // `UTF8_MAC` is CRuby's HFS+/macOS-NFD UTF-8 variant. The
        // legacy `UTF_8_MAC` spelling is wired as an alias of this
        // single object below (not a distinct encoding).
        "UTF8_MAC",
        // `CESU-8`: UTF-8 with the supplementary planes spelled as
        // surrogate pairs. It has a byte walk and a codec of its own
        // (#1562).
        "CESU_8",
        // The six carrier-emoji sets: their bases' bytes throughout,
        // with a block of characters spelled as one Japanese
        // carrier's emoji (#1573).
        "SJIS_DOCOMO",
        "SJIS_KDDI",
        "SJIS_SOFTBANK",
        "UTF8_DOCOMO",
        "UTF8_KDDI",
        "UTF8_SOFTBANK",
    ] {
        let canonical: &'static str = canonical_encoding_name(name);
        // If a constant with the same canonical name has already been
        // registered (for example, `Shift_JIS` registered before
        // `SHIFT_JIS` — both canonicalise to "Shift_JIS"), reuse its
        // Value so `Encoding::SHIFT_JIS.equal?(Encoding::Shift_JIS)`
        // is `true`.
        let val = if let Some(existing) = globals
            .store
            .get_constant_noautoload(enc.id(), IdentId::get_id(canonical))
        {
            existing
        } else {
            let val = Value::object(enc.id());
            globals
                .store
                .set_ivar(
                    val,
                    IdentId::_NAME,
                    Value::string_usascii_from_str(&format!("#<Encoding:{}>", canonical)),
                )
                .unwrap();
            globals
                .store
                .set_ivar(
                    val,
                    IdentId::_ENCODING,
                    Value::string_usascii_from_str(canonical),
                )
                .unwrap();
            // The object's `Encoding`, recorded once so
            // `String#force_encoding(Encoding::X)` never re-parses the
            // name. A name monoruby has no `Encoding` for keeps only the
            // name path.
            if let Ok(e) = Encoding::try_from_str(canonical) {
                globals.register_encoding_object(val, e);
            }
            val
        };
        globals.set_constant_by_str(enc.id(), name, val);
        registered.push((canonical, val));
    }

    // CRuby's `set_encoding_const`: every canonical name and every
    // alias contributes its constant spellings, so `Encoding::EUCJP`,
    // `Encoding::SJIS`, `Encoding::ISO8859_9` and
    // `Encoding::WINDOWS_1252` all resolve. A display name is not a
    // constant name — the loop above registered "ISO-8859-1" verbatim,
    // which no Ruby program can even write.
    for (canonical, val) in registered {
        let aliases = ENCODING_NAMES
            .iter()
            .find(|(c, _)| *c == canonical)
            .map(|(_, a)| *a)
            .unwrap_or(&[]);
        for name in std::iter::once(canonical).chain(aliases.iter().copied()) {
            // The three run-time aliases name whatever the locale and
            // `default_external` currently are, so they are not
            // constants in CRuby either.
            if DYNAMIC_ALIASES.contains(&name) {
                continue;
            }
            for c in encoding_const_names(name) {
                if globals
                    .store
                    .get_constant_noautoload(enc.id(), IdentId::get_id(&c))
                    .is_none()
                {
                    globals.set_constant_by_str(enc.id(), &c, val);
                }
            }
        }
    }

    // Aliases that share their underlying Value with another
    // constant — `Encoding::ASCII == Encoding::US_ASCII` and
    // `Encoding::CP65001 == Encoding::UTF_8` per CRuby. (BINARY ↔
    // ASCII-8BIT is already wired above.)
    if let Some(us_ascii) = globals
        .store
        .get_constant_noautoload(enc.id(), IdentId::get_id("US_ASCII"))
    {
        globals.set_constant_by_str(enc.id(), "ASCII", us_ascii);
    }
    if let Some(utf8) = globals
        .store
        .get_constant_noautoload(enc.id(), IdentId::UTF_8)
    {
        globals.set_constant_by_str(enc.id(), "CP65001", utf8);
    }
    // `UTF_8_MAC` is CRuby's legacy spelling of `UTF8_MAC` — the same
    // encoding, not a distinct one. Share the object so `Encoding.list`
    // lists it once and `Encoding.find` round-trips its name.
    if let Some(utf8_mac) = globals
        .store
        .get_constant_noautoload(enc.id(), IdentId::get_id("UTF8_MAC"))
    {
        globals.set_constant_by_str(enc.id(), "UTF_8_MAC", utf8_mac);
    }
    // CP-numbered alias constants sharing their object with the
    // canonical encoding, per CRuby (`Encoding::CP1251 ==
    // Encoding::Windows_1251`, `Encoding::CP437 == Encoding::IBM437`,
    // `Encoding::CP936 == Encoding::GBK`).
    for (alias, canonical) in [
        ("CP1250", "Windows_1250"),
        ("CP1251", "Windows_1251"),
        ("CP1252", "Windows_1252"),
        ("CP1253", "Windows_1253"),
        ("CP1254", "Windows_1254"),
        ("CP1255", "Windows_1255"),
        ("CP1256", "Windows_1256"),
        ("CP1257", "Windows_1257"),
        ("CP1258", "Windows_1258"),
        ("CP437", "IBM437"),
        ("CP737", "IBM737"),
        ("CP775", "IBM775"),
        ("CP850", "IBM850"),
        ("CP857", "IBM857"),
        ("CP860", "IBM860"),
        ("CP861", "IBM861"),
        ("CP862", "IBM862"),
        ("CP863", "IBM863"),
        ("CP864", "IBM864"),
        ("CP865", "IBM865"),
        ("CP866", "IBM866"),
        ("CP869", "IBM869"),
        ("CP936", "GBK"),
    ] {
        if let Some(val) = globals
            .store
            .get_constant_noautoload(enc.id(), IdentId::get_id(canonical))
        {
            globals.set_constant_by_str(enc.id(), alias, val);
        }
    }

    // The constants are final. An object made for one name and then
    // replaced under it by another name's object (a name listed twice
    // above, an alias wired to its canonical encoding's object) is no
    // constant any more, and must not keep its record: the record is
    // keyed by the object's address.
    let constants: Vec<u64> = globals
        .store
        .get_constant_names(enc.id())
        .into_iter()
        .filter_map(|name| globals.store.get_constant_noautoload(enc.id(), name))
        .map(|v| v.id())
        .collect();
    globals.retain_encoding_objects(|v| constants.contains(&v.id()));

    // `Encoding.list`, in CRuby's order, so that an encoding's index is
    // its position in the list as there.
    let objects: Vec<(String, Value)> = globals
        .store
        .get_constant_names(enc.id())
        .into_iter()
        .filter_map(|name| globals.store.get_constant_noautoload(enc.id(), name))
        .filter(|v| is_encoding_object(globals, *v))
        .filter_map(|v| Some((encoding_object_name(globals, v)?, v)))
        .collect();
    let mut list: Vec<Value> = CRUBY_ENCODING_ORDER
        .iter()
        .filter_map(|name| objects.iter().find(|(n, _)| n == name).map(|(_, v)| *v))
        .collect();
    debug_assert_eq!(list.len(), CRUBY_ENCODING_ORDER.len());
    // Anything not in CRuby's list (there should be nothing) comes last,
    // by name.
    let mut rest: Vec<&(String, Value)> = objects
        .iter()
        .filter(|(_, v)| !list.iter().any(|w| w.id() == v.id()))
        .collect();
    rest.sort_by(|a, b| a.0.cmp(&b.0));
    for (_, v) in rest {
        if !list.iter().any(|w| w.id() == v.id()) {
            list.push(*v);
        }
    }
    for v in list {
        globals.push_encoding(v);
    }

    // Encoding::CompatibilityError < EncodingError < StandardError.
    // The fourth `define_class` argument is the *lexical parent* —
    // pass `enc.id()` so `Module#name` walks back through `Encoding`
    // and renders `"Encoding::CompatibilityError"`. (Passing
    // `OBJECT_CLASS` would still register the class as the
    // `Encoding::CompatibilityError` *constant*, but its `parent`
    // field would point at `Object`, and `set_constant` only
    // re-parents anonymous / non-permanent classes — so the bare
    // leaf `"CompatibilityError"` would leak through.)
    let enc_error_val = globals
        .store
        .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("EncodingError"))
        .unwrap();
    let enc_error_module = enc_error_val.expect_class(globals).unwrap();
    let compat_error = globals.define_class("CompatibilityError", enc_error_module, enc.id());
    globals.set_constant_by_str(enc.id(), "CompatibilityError", compat_error.get());
    // Encoding::ConverterNotFoundError < EncodingError. Stubbed so
    // specs that reference the constant (e.g.
    // `String#encode` expectations) don't fail with NameError before
    // we get to the actual encode behaviour.
    let conv_not_found = globals.define_class("ConverterNotFoundError", enc_error_module, enc.id());
    globals.set_constant_by_str(enc.id(), "ConverterNotFoundError", conv_not_found.get());
    // Encoding::UndefinedConversionError < EncodingError. Same
    // motivation — referenced by `String#encode` specs.
    let undef_conv = globals.define_class("UndefinedConversionError", enc_error_module, enc.id());
    globals.set_constant_by_str(enc.id(), "UndefinedConversionError", undef_conv.get());
    // Encoding::InvalidByteSequenceError < EncodingError. Same
    // motivation.
    let invalid_byte = globals.define_class("InvalidByteSequenceError", enc_error_module, enc.id());
    globals.set_constant_by_str(enc.id(), "InvalidByteSequenceError", invalid_byte.get());

    // Instance accessors on the encoding-error subclasses, exposed
    // by parsing the canonical `"U+XXXX from SRC to DST"` /
    // `"\"\\xXX\" on SRC"` message strings monoruby formats in
    // `transcode_bytes_with_opts`. Threading the structured data
    // through the `MonorubyErr` → exception materialisation
    // pipeline would need a new `MonorubyErrKind` variant; the
    // message-parse approach gets the same observable behaviour
    // for the cases the spec exercises without that surgery.
    globals.define_builtin_func(
        undef_conv.id(),
        "source_encoding_name",
        enc_err_source_encoding_name,
        0,
    );
    globals.define_builtin_func(
        undef_conv.id(),
        "destination_encoding_name",
        enc_err_destination_encoding_name,
        0,
    );
    globals.define_builtin_func(
        undef_conv.id(),
        "source_encoding",
        enc_err_source_encoding,
        0,
    );
    globals.define_builtin_func(
        undef_conv.id(),
        "destination_encoding",
        enc_err_destination_encoding,
        0,
    );
    globals.define_builtin_func(undef_conv.id(), "error_char", enc_err_error_char, 0);
    globals.define_builtin_func(
        invalid_byte.id(),
        "source_encoding_name",
        enc_err_source_encoding_name,
        0,
    );
    globals.define_builtin_func(
        invalid_byte.id(),
        "destination_encoding_name",
        enc_err_destination_encoding_name,
        0,
    );
    globals.define_builtin_func(
        invalid_byte.id(),
        "source_encoding",
        enc_err_source_encoding,
        0,
    );
    globals.define_builtin_func(
        invalid_byte.id(),
        "destination_encoding",
        enc_err_destination_encoding,
        0,
    );
    globals.define_builtin_func(
        invalid_byte.id(),
        "incomplete_input?",
        enc_err_incomplete_input_p,
        0,
    );
    globals.define_builtin_func(invalid_byte.id(), "error_bytes", enc_err_error_bytes, 0);
    globals.define_builtin_func(
        invalid_byte.id(),
        "readagain_bytes",
        enc_err_readagain_bytes,
        0,
    );

    // Encoding class methods
    globals.define_builtin_class_func(enc.id(), "default_external", enc_default_external, 0);
    globals.define_builtin(
        enc.id(),
        builtin_sig("default_external=", ENC_SET_DEFAULT_EXTERNAL_SIG).class_method(),
    );
    globals.define_builtin_class_func(enc.id(), "default_internal", enc_default_internal, 0);
    globals.define_builtin(
        enc.id(),
        builtin_sig("default_internal=", ENC_SET_DEFAULT_INTERNAL_SIG).class_method(),
    );

    // Encoding::Converter — minimal stub. `Encoding::Converter.new(src,
    // dst)` validates that monoruby can transcode the pair (mostly
    // used in spec setup expectations). The runtime `convert` /
    // `primitive_convert` API is not exposed yet.
    // Inherit from `Object` explicitly so `Encoding::Converter#class`
    // and the Kernel methods inherited via Object (`is_a?`,
    // `inspect`, …) work on Converter instances. Passing `None`
    // produces a class with no superclass, which monoruby renders
    // as an empty string for `Converter.superclass` (CRuby shows
    // `Object`).
    let object_class = globals.store.object_class();
    // Its state is a payload of its own (`ConverterInner`), not
    // instance variables: the pair, the flags and every buffer the
    // stream carries between calls.
    let converter = globals.store.define_class_with_instance_ty(
        "Converter",
        object_class,
        enc.id(),
        ObjTy::CONVERTER,
    );
    globals.store[converter.id()].set_alloc_func(converter_alloc);
    globals.set_constant_by_str(enc.id(), "Converter", converter.get());
    // Mirror CRuby's Encoding::Converter::* flag constants. monoruby
    // doesn't implement the underlying behaviour (decorators / output
    // pacing) — exposing the integers is enough for spec setup like
    // `Encoding::Converter.new(src, dst, INVALID_REPLACE | UNDEF_REPLACE)`
    // not to NameError on constant lookup.
    for (name, val) in [
        ("INVALID_MASK", 0x0000_000fi64),
        ("INVALID_REPLACE", 0x0000_0002),
        ("UNDEF_MASK", 0x0000_00f0),
        ("UNDEF_REPLACE", 0x0000_0020),
        ("UNDEF_HEX_CHARREF", 0x0000_0030),
        ("PARTIAL_INPUT", 0x0002_0000),
        ("AFTER_OUTPUT", 0x0004_0000),
        ("UNIVERSAL_NEWLINE_DECORATOR", ECONV_UNIVERSAL_NEWLINE),
        ("CRLF_NEWLINE_DECORATOR", ECONV_CRLF_NEWLINE),
        ("CR_NEWLINE_DECORATOR", ECONV_CR_NEWLINE),
        ("LF_NEWLINE_DECORATOR", ECONV_LF_NEWLINE),
        ("XML_TEXT_DECORATOR", ECONV_XML_TEXT),
        ("XML_ATTR_CONTENT_DECORATOR", ECONV_XML_ATTR_CONTENT),
        ("XML_ATTR_QUOTE_DECORATOR", ECONV_XML_ATTR_QUOTE),
    ] {
        globals.set_constant_by_str(converter.id(), name, Value::integer(val));
    }
    // 2..3 positional args: (src, dst, opts?). `opts` accepts an
    // Integer flag mask or an option Hash; both are tolerated and
    // ignored beyond construction-time validation.
    // kw_rest=true so `Converter.new(src, dst, replace: …)` and
    // `**opts` deliver the options as a trailing Hash (read via
    // `get_options_hash_value`, like `String#encode`).
    globals.define_builtin(
        converter.id(),
        builtin("new", converter_new, 0)
            .max(3)
            .kw_rest()
            .class_method(),
    );
    globals.define_builtin(
        converter.id(),
        builtin_sig("asciicompat_encoding", CONVERTER_ASCIICOMPAT_ENCODING_SIG).class_method(),
    );
    globals.define_builtin(
        converter.id(),
        builtin("search_convpath", converter_search_convpath, 2)
            .max(3)
            .kw_rest()
            .class_method(),
    );
    globals.define_builtin_func(converter.id(), "convpath", converter_convpath, 0);
    globals.define_builtin_func(
        converter.id(),
        "source_encoding",
        converter_source_encoding,
        0,
    );
    globals.define_builtin_func(
        converter.id(),
        "destination_encoding",
        converter_destination_encoding,
        0,
    );
    globals.define_builtin_func(converter.id(), "replacement", converter_replacement, 0);
    globals.define_builtin(
        converter.id(),
        builtin_sig("replacement=", CONVERTER_REPLACEMENT_SET_SIG),
    );
    globals.define_builtin(
        converter.id(),
        builtin_sig("convert", CONVERTER_CONVERT_SIG),
    );
    globals.define_builtin_func(converter.id(), "finish", converter_finish, 0);
    globals.define_builtin(
        converter.id(),
        builtin_sig("insert_output", CONVERTER_INSERT_OUTPUT_SIG),
    );
    globals.define_builtin_func(converter.id(), "inspect", converter_inspect, 0);
    // Streaming-API stubs. monoruby's transcoder is single-shot
    // (`convert` runs the whole input at once and either succeeds
    // or raises), so the chunked / partial-output variants
    // (`primitive_convert`, `last_error`, `primitive_errinfo`)
    // can't faithfully report mid-stream state. We expose them
    // anyway so spec setup like
    // `ec.primitive_errinfo[0]` doesn't NoMethodError before the
    // assertion we actually care about runs.
    globals.define_builtin_func(
        converter.id(),
        "primitive_errinfo",
        converter_primitive_errinfo,
        0,
    );
    globals.define_builtin_func(converter.id(), "last_error", converter_last_error, 0);
    globals.define_builtin(
        converter.id(),
        builtin_sig("putback", CONVERTER_PUTBACK_SIG),
    );
    globals.define_builtin(converter.id(), builtin_sig("==", CONVERTER_EQ_SIG));
    // `primitive_convert(src, dst, dst_offset = 0, dst_bytesize = nil, opts = {})`
    // — chunked variant of `convert` that mutates `src` and `dst`
    // in place and returns a Symbol describing the outcome.
    globals.define_builtin(
        converter.id(),
        builtin_sig("primitive_convert", CONVERTER_PRIMITIVE_CONVERT_SIG),
    );
    globals.define_builtin_class_func(enc.id(), "list", enc_list, 0);
    globals.define_builtin(enc.id(), builtin_sig("find", ENC_FIND_SIG).class_method());
    globals.define_builtin_class_func(enc.id(), "locale_charmap", enc_locale_charmap, 0);
    globals.define_builtin_class_func(enc.id(), "aliases", enc_aliases, 0);
    globals.define_builtin_class_func(enc.id(), "name_list", enc_name_list, 0);
    globals.define_builtin(
        enc.id(),
        builtin_sig("compatible?", ENC_COMPATIBLE_SIG).class_method(),
    );
    globals.define_builtin_func(enc.id(), "names", enc_names, 0);
    globals.define_builtin_func(enc.id(), "to_s", enc_to_s, 0);
    globals.define_builtin_func(enc.id(), "inspect", enc_inspect, 0);
    globals.define_builtin_func(enc.id(), "name", enc_to_s, 0);
    globals.define_builtin_func(enc.id(), "ascii_compatible?", enc_ascii_compatible_p, 0);
    globals.define_builtin_func(enc.id(), "dummy?", enc_dummy_p, 0);
    // Marshal: an Encoding dumps as its name ('u' payload) and loads by
    // looking that name up again — `_load` itself hands the string
    // back, and Marshal (`finish_user_marshal`) resolves it, as CRuby's
    // compat loader does.
    globals.define_builtin(enc.id(), builtin_sig("_dump", ENC_DUMP_SIG));
    globals.define_builtin(enc.id(), builtin_sig("_load", ENC_LOAD_SIG).class_method());
    // Every Encoding is a frozen singleton: there is no allocator, so
    // `allocate`, `dup` and `clone` are TypeErrors (Kernel's copy
    // methods refuse an object whose class has none) and `new` is not
    // a method at all.
    globals.store[enc.id()].clear_alloc_func();
    let meta = globals.store.get_metaclass(enc.id()).id();
    globals
        .store
        .add_empty_method(meta, IdentId::NEW, Visibility::Undefined);
    // The version of the regexp engine's Unicode tables, as in CRuby
    // (`enc/unicode/<version>/casefold.h`).
    globals.set_constant_by_str(
        enc.id(),
        "UNICODE_VERSION",
        frozen_usascii(naraku_regex::UNICODE_VERSION),
    );
    // Freeze the objects and the names they hand out (`name` / `to_s`
    // answer the `_ENCODING` string itself), now that every constant
    // is registered.
    for cname in globals.store.get_constant_names(enc.id()) {
        if let Some(mut v) = globals.store.get_constant_noautoload(enc.id(), cname)
            && v.class() == enc.id()
            && !v.is_frozen()
        {
            for ivar in [IdentId::_NAME, IdentId::_ENCODING] {
                if let Some(mut s) = globals.store.get_ivar(v, ivar) {
                    s.set_frozen();
                }
            }
            // CRuby's objects carry their name as `@name`, and it is
            // the one instance variable they show.
            if let Some(name) = globals.store.get_ivar(v, IdentId::_ENCODING) {
                globals
                    .store
                    .set_ivar(v, IdentId::get_id("@name"), name)
                    .unwrap();
            }
            v.set_frozen();
        }
    }
}

/// A frozen US-ASCII string, which is what every name an Encoding
/// hands out is.
fn frozen_usascii(s: &str) -> Value {
    let mut v = Value::string_usascii_from_str(s);
    v.set_frozen();
    v
}

///
/// ### Encoding#_dump
/// - _dump(limit = nil) -> String
///
/// The encoding's name; Marshal resolves it back to the singleton.
#[monoruby_builtin]
fn enc_dump(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    _arg0: Option<Value>,
) -> Result<Value> {
    Ok(globals
        .store
        .get_ivar(lfp.self_val(), IdentId::_ENCODING)
        .unwrap_or_else(|| frozen_usascii("UTF-8")))
}

///
/// ### Encoding._load
/// - _load(str) -> str
///
/// Answers its argument unchanged: it is Marshal that turns the name
/// into the encoding (`finish_user_marshal`), as CRuby's compat loader
/// does after `_load`.
#[monoruby_builtin]
fn enc_load(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    Ok(arg0)
}

// -------------------------------------------------------
// Transcoding (String#encode, String#encode!, Encoding::Converter)
// -------------------------------------------------------

// -------------------------------------------------------
// String instance methods related to encoding
// -------------------------------------------------------

/// Resolve an encoding argument (String or Encoding object) to a validated
/// constant name via `enc_name_to_const`.  Returns the constant name on
/// success or an ArgumentError on unknown encoding.
fn resolve_enc_arg(vm: &mut Executor, globals: &mut Globals, arg: Value) -> Result<&'static str> {
    let name = if is_encoding_object(globals, arg) {
        let s = globals.store.get_ivar(arg, IdentId::_ENCODING).unwrap();
        Some(s.as_str().to_string())
    } else {
        let s = arg.coerce_to_rstring(vm, globals)?;
        if s.encoding().is_ascii_compatible() {
            Some(s.to_str()?.to_string())
        } else {
            None
        }
    };
    // A name that stands for a setting names the encoding that setting
    // currently holds; the table below only knows fixed names. CRuby
    // reaches the same place from the other side — the four are
    // ordinary aliases in its encoding table, re-pointed as the
    // settings move — so `"x".encode("locale")` converts to whatever
    // `Encoding.find("locale")` answers, and an unset `"internal"`,
    // whose alias was never registered, is a converter that does not
    // exist rather than a conversion to BINARY (#1575).
    let name = name.map(|name| dynamic_alias_name(globals, &name).unwrap_or(name));
    if let Some(c) = name
        .and_then(|name| known_encoding_name(globals, &name))
        .and_then(|canonical| enc_name_to_const(&canonical))
    {
        return Ok(c);
    }
    // A name that resolves to nothing is read a second time: CRuby's
    // `enc_arg` asks `rb_to_encoding_index` first and, when that
    // fails, takes the label with `StringValueCStr`, so a `#to_str`
    // argument is converted once more — and the second answer is the
    // one the message names.
    let label = arg.coerce_to_rstring(vm, globals)?;
    let name = cstr_label(&label)?;
    // CRuby raises `Encoding::ConverterNotFoundError` (not
    // ArgumentError) for `String#encode("xyz")` when the label is
    // unknown. The encoding-search path below the call
    // (`Encoding.find`) does still raise ArgumentError; the wrapper at
    // `resolve_enc_label` lifts it to `ConverterNotFoundError` for the
    // converter paths.
    Err(MonorubyErr::argumenterr(format!(
        "unknown encoding name - {}",
        name
    )))
}

/// `name` as the converters read a label that is no known encoding's:
/// `StringValueCStr`, so a NUL is reported as such, and as an
/// ArgumentError even on the paths that lift an unknown name to
/// `ConverterNotFoundError`. In UTF-16 and UTF-32 the NUL is a whole
/// code unit; what is read is still a C string, which ends at its first
/// zero byte (`"UTF-8"` in UTF-16LE is `"U"`, #2682).
fn cstr_label(name: &crate::value::RStringInner) -> Result<String> {
    use crate::value::Encoding as E;
    let bytes = name.as_bytes();
    let unit = match name.encoding() {
        E::Utf16Le | E::Utf16Be => 2,
        E::Utf32Le | E::Utf32Be => 4,
        _ => {
            if bytes.contains(&0) {
                return Err(MonorubyErr::argumenterr("string contains null byte"));
            }
            return Ok(name.to_str()?.to_string());
        }
    };
    if bytes.chunks_exact(unit).any(|c| c.iter().all(|b| *b == 0)) {
        return Err(MonorubyErr::argumenterr("string contains null char"));
    }
    let end = bytes.iter().position(|b| *b == 0).unwrap_or(bytes.len());
    Ok(String::from_utf8_lossy(&bytes[..end]).into_owned())
}

/// The canonical name [`dynamic_alias_object`] resolves `name` to, for
/// the callers that work in names rather than in `Encoding` objects.
/// `None` when `name` is not one of the four, and also when it is
/// `"internal"` with no `default_internal` — the name stands unresolved
/// then, and fails the lookup it is handed to.
fn dynamic_alias_name(globals: &Globals, name: &str) -> Option<String> {
    let v = dynamic_alias_object(globals, name)?;
    encoding_object_name(globals, v)
}

/// `resolve_enc_arg` variant that lifts the unknown-encoding
/// `ArgumentError` to `Encoding::ConverterNotFoundError`,
/// matching CRuby's `String#encode` semantics.
fn resolve_enc_label(
    vm: &mut Executor,
    globals: &mut Globals,
    arg: Value,
) -> Result<std::result::Result<&'static str, String>> {
    match resolve_enc_arg(vm, globals, arg) {
        Ok(c) => Ok(Ok(c)),
        // Only the unknown-encoding-name case is a label; other
        // argument errors (TypeError on a non-coercible argument,
        // etc.) pass through unchanged.
        Err(e) if e.message().starts_with("unknown encoding name - ") => Ok(Err(e
            .message()
            .trim_start_matches("unknown encoding name - ")
            .to_string())),
        Err(e) => Err(e),
    }
}

/// The source of a converter request: an argument, or the receiver's
/// own encoding when `String#encode` was given only a destination.
enum ConverterSrc {
    Given(Value),
    Receiver(crate::value::Encoding),
}

/// Resolve a converter request's two encodings together, so that a
/// name that is no encoding's is reported the way CRuby's
/// `rb_econv_open_exc` reports it: `code converter not found (SRC to
/// DST with DECORATORS)`, each side spelled by its canonical name when
/// it resolved and as given when it did not, a side that is empty left
/// out, and `ecflags` (what [`econv_opts`] read) naming the
/// decorators.
///
/// Decorators that cannot be stacked are refused here as well, once
/// both sides have resolved. `for_encode` is `String#encode`'s way of
/// asking, which differs twice from `Encoding::Converter`'s: it reads
/// its destination before its source, and when the two are the same
/// encoding it opens a decorator-only converter, whose refusal names
/// no encodings (`code converter not found (crlf_newline,cr_newline)`).
fn resolve_converter_pair(
    vm: &mut Executor,
    globals: &mut Globals,
    src: ConverterSrc,
    dst: Value,
    for_encode: bool,
    ecflags: i64,
) -> Result<(crate::value::Encoding, crate::value::Encoding)> {
    // Both sides known without reading a name: an `Encoding` object
    // carries its encoding, the receiver's is at hand, and a name that
    // resolved before is remembered as it was spelled.
    let known_src = match &src {
        ConverterSrc::Given(v) => known_encoding_of(globals, *v),
        ConverterSrc::Receiver(e) => Some(*e),
    };
    if let Some(s) = known_src
        && let Some(d) = known_encoding_of(globals, dst)
        && !econv_conflict(ecflags)
    {
        return Ok((s, d));
    }
    let (src_arg, dst_arg) = (
        match &src {
            ConverterSrc::Given(v) => Some(*v),
            ConverterSrc::Receiver(_) => None,
        },
        dst,
    );
    let resolve_src = |vm: &mut Executor, globals: &mut Globals| match src {
        ConverterSrc::Given(v) => resolve_enc_label(vm, globals, v),
        ConverterSrc::Receiver(e) => Ok(Ok(encoding_const_name(e))),
    };
    let (src_label, dst_label) = if for_encode {
        let d = resolve_enc_label(vm, globals, dst)?;
        (resolve_src(vm, globals)?, d)
    } else {
        let s = resolve_src(vm, globals)?;
        (s, resolve_enc_label(vm, globals, dst)?)
    };
    let display = |label: &std::result::Result<&'static str, String>| match label {
        Ok(c) => canonical_encoding_name(c).to_string(),
        Err(given) => given.clone(),
    };
    let (sname, dname) = (display(&src_label), display(&dst_label));
    let not_found = |store: &Store| converter_not_found_named(store, &sname, &dname, ecflags);
    let (Ok(s), Ok(d)) = (&src_label, &dst_label) else {
        return Err(not_found(&globals.store));
    };
    let (Some(src), Some(dst)) = (
        encoding_from_canonical_name(s),
        encoding_from_canonical_name(d),
    ) else {
        return Err(not_found(&globals.store));
    };
    if econv_conflict(ecflags) {
        return Err(if for_encode && sname.eq_ignore_ascii_case(&dname) {
            converter_not_found_named(&globals.store, "", "", ecflags)
        } else {
            not_found(&globals.store)
        });
    }
    if let Some(v) = src_arg {
        memoize_encoding_arg(globals, v, src);
    }
    memoize_encoding_arg(globals, dst_arg, dst);
    Ok((src, dst))
}

/// The encoding `arg` stands for when no name has to be resolved for
/// it: an `Encoding` constant object, or a String spelling a name that
/// resolved before.
#[inline]
fn known_encoding_of(globals: &Globals, arg: Value) -> Option<crate::value::Encoding> {
    if let Some(enc) = globals.encoding_of_object(arg) {
        return Some(enc);
    }
    let inner = arg.is_rstring_inner()?;
    if !inner.encoding().is_ascii_compatible() {
        return None;
    }
    globals.memoized_encoding_name(inner.as_bytes())
}

/// Remember what the name `arg` spells resolved to. The four names that
/// stand for a setting (`"locale"`, `"external"`, …) are not
/// remembered: what they name moves with the setting. Nor is a name in
/// an encoding that is not ASCII-compatible, whose bytes are not read
/// as the same bytes of an ordinary String are.
fn memoize_encoding_arg(globals: &mut Globals, arg: Value, enc: crate::value::Encoding) {
    let Some(inner) = arg.is_rstring_inner() else {
        return;
    };
    let name = inner.as_bytes();
    if inner.encoding().is_ascii_compatible()
        && !["locale", "external", "filesystem", "internal"]
            .iter()
            .any(|n| name.eq_ignore_ascii_case(n.as_bytes()))
    {
        globals.memoize_encoding_name(name.into(), enc);
    }
}

/// The constant name (`enc_name_to_const`'s answer) of an `Encoding`,
/// so the receiver's encoding can stand in for a source label.
fn encoding_const_name(enc: crate::value::Encoding) -> &'static str {
    enc_name_to_const(enc.name()).unwrap_or("UTF_8")
}

/// The `xml:` option of `String#encode`, checked as CRuby checks it
/// when the converter is opened: `:text` or `:attr` (anything else is
/// an ArgumentError), a replacement the destination can hold, and a
/// pair of encodings there is a converter for. `None` for no option
/// or `xml: nil`.
///
/// The option itself is a decorator on the ordinary conversion and
/// runs in [`transcode_with_fallback`].
fn xml_mode_of(
    globals: &Globals,
    v: Option<Value>,
    opts: &TranscodeOpts,
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
) -> Result<Option<XmlMode>> {
    let Some(v) = v.filter(|v| !v.is_nil()) else {
        return Ok(None);
    };
    let mode = if v == Value::symbol_from_str("attr") {
        XmlMode::Attr
    } else if v == Value::symbol_from_str("text") {
        XmlMode::Text
    } else {
        return Err(MonorubyErr::argumenterr(format!(
            "unexpected value for xml option: {}",
            v.inspect(&globals.store)
        )));
    };
    // The decorator is work of its own, so a converter is opened even
    // for text that would otherwise pass straight through — and its
    // `replace:` is checked with it (#1566).
    // (Between an encoding and itself the decorator is all there is, and
    // it takes any replacement.)
    if src_enc != dst_enc {
        validate_replacement(opts, src_enc, dst_enc, Some(mode), &globals.store)?;
    }
    if src_enc != dst_enc && (!has_codec(src_enc) || !has_codec(dst_enc)) {
        return Err(converter_not_found(
            &globals.store,
            src_enc,
            dst_enc,
            opts,
            Some(mode),
        ));
    }
    Ok(Some(mode))
}

/// What the `xml:` decorators make of `text`, bytes of an
/// ASCII-compatible encoding: `&`, `<` and `>` become their entities,
/// and so do both quotes in an attribute value (the apostrophe since
/// CRuby 4.0). The decorators are transcoders over single bytes, so no
/// character is looked at as a whole.
pub(super) fn xml_escape_bytes(text: &[u8], mode: XmlMode) -> Vec<u8> {
    if matches!(mode, XmlMode::References) {
        return text.to_vec();
    }
    let attr = matches!(mode, XmlMode::Attr);
    let mut out = Vec::with_capacity(text.len() + 8);
    for &b in text {
        match b {
            b'&' => out.extend_from_slice(b"&amp;"),
            b'<' => out.extend_from_slice(b"&lt;"),
            b'>' => out.extend_from_slice(b"&gt;"),
            b'"' if attr => out.extend_from_slice(b"&quot;"),
            b'\'' if attr => out.extend_from_slice(b"&apos;"),
            _ => out.push(b),
        }
    }
    out
}

/// Look up a value by symbol-named key in a Hash, without
/// triggering `Hash#default` / `default_proc`. Iterates the
/// hash keys and matches by symbol name.
fn find_hash_value_for_symbol(hash: &crate::value::Hashmap, name: &str) -> Option<Value> {
    // A Symbol key matches only a name that is interned already, and by
    // its id: every `File.open` with options asks this half a dozen times,
    // and spelling each key out as a String to compare cost an allocation
    // per key per question.
    // Only a Symbol is an option's name: CRuby asks the Hash for
    // `sym_invalid` and its like, so a String key that spells one is
    // one more key nobody reads (#2669).
    let id = IdentId::try_get_id(name)?;
    hash.iter()
        .find(|(k, _)| k.try_symbol() == Some(id))
        .map(|(_, v)| v)
}

/// The options hash of `String#encode` / `#encode!` among their
/// arguments `args` (the two positionals, then the trailing `**opts`):
/// the last one that is a Hash. Returns `None` when the call site
/// didn't pass any.
fn get_options_hash_value(args: [Option<Value>; 3]) -> Option<Value> {
    args.into_iter()
        .rev()
        .flatten()
        .find(|v| v.try_hash_ty().is_some())
}

/// Map a canonical encoding name (the constant-table key) back
/// to the matching `Encoding` value.
fn encoding_from_canonical_name(name: &str) -> Option<crate::value::Encoding> {
    crate::value::Encoding::try_from_str(name).ok()
}

/// Look up the current `Encoding.default_internal` (set via
/// `Encoding.default_internal=`). Returns `None` when unset
/// (matches CRuby's "no transcoding" default).
pub(super) fn current_default_internal(globals: &mut Globals) -> Option<crate::value::Encoding> {
    let v = globals.get_gvar(IdentId::GVAR_DEFAULT_INTERNAL)?;
    if v.is_nil() {
        return None;
    }
    let enc_str = globals.store.get_ivar(v, IdentId::_ENCODING)?;
    let name = enc_str.as_str();
    encoding_from_canonical_name(&name)
}

/// Compute the (src_enc, dst_enc) pair for an `encode` call.
/// Returns `None` for `dst_enc` when no transcoding should
/// happen (no args + no default_internal — CRuby returns a
/// copy unchanged).
fn resolve_encode_pair(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0_opt: Option<Value>,
    arg1_opt: Option<Value>,
    self_enc: crate::value::Encoding,
    ecflags: i64,
) -> Result<(crate::value::Encoding, Option<crate::value::Encoding>)> {
    let Some(arg0) = arg0_opt.filter(|v| v.try_hash_ty().is_none()) else {
        let dst = current_default_internal(globals);
        if econv_conflict(ecflags) {
            // Only the decorators are asked for, and they cannot be
            // stacked (`"a".encode(crlf_newline: true, cr_newline: true)`).
            let dname = dst.map_or(self_enc.name(), |d| d.name());
            let (s, d) = if dname.eq_ignore_ascii_case(self_enc.name()) {
                ("", "")
            } else {
                (self_enc.name(), dname)
            };
            return Err(converter_not_found_named(&globals.store, s, d, ecflags));
        }
        return Ok((self_enc, dst));
    };
    let src = match arg1_opt {
        Some(arg1) => ConverterSrc::Given(arg1),
        None => ConverterSrc::Receiver(self_enc),
    };
    let (src, dst) = resolve_converter_pair(vm, globals, src, arg0, true, ecflags)?;
    Ok((src, Some(dst)))
}

///
/// ### String#encode
///
/// - encode(encoding, **opts) -> String
/// - encode(dst_encoding, src_encoding, **opts) -> String
/// - encode(**opts) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/encode.html]
#[monoruby_builtin]
pub(super) fn encode(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let self_enc = self_val.as_rstring_inner().encoding();
    // The options come first, as in `str_transcode`: a bad one is
    // reported ahead of a bad encoding name, and the decorators they
    // ask for are named when a converter cannot be found.
    let opts_val = get_options_hash_value([lfp.try_arg(0), lfp.try_arg(1), lfp.try_arg(2)]);
    let keys = EconvKeys::of(opts_val);
    let ecflags = match &keys {
        Some(keys) => econv_flags(keys)?,
        None => 0,
    };
    let replacement = prepare_replacement(
        vm,
        globals,
        keys.as_ref().and_then(|k| k.get(EconvKey::Replace)),
    )?;
    let (src_enc, dst_enc_opt) = resolve_encode_pair(
        vm,
        globals,
        lfp.try_arg(0),
        lfp.try_arg(1),
        self_enc,
        ecflags,
    )?;
    // With no destination (and no `default_internal`) the conversion is
    // to the receiver's own encoding — the options still apply, so this
    // is not a no-op: `"a\n".encode(crlf_newline: true)` converts.
    let dst_enc = dst_enc_opt.unwrap_or(self_enc);
    if (keys.is_none() || seven_bit_with_no_decorator(self_val, src_enc, dst_enc, ecflags))
        && converts_nothing(self_val, self_enc, src_enc, dst_enc)
    {
        let mut copy = crate::value::rvalue::string_copy_inner(self_val);
        copy.retag_under(dst_enc);
        return Ok(of_receivers_class(
            globals,
            self_val,
            Value::string_from_inner(copy),
        ));
    }
    // `rb_econv_open` comes first: a pair no converter serves is refused
    // before the input is looked at, so a UTF-7 source (or a broken one
    // bound for UTF-7) is `ConverterNotFoundError`, never a complaint
    // about its bytes.
    let (src_bytes, src_enc) =
        decorated_source(self_val, src_enc, dst_enc, ecflags, &globals.store);
    refuse_pair_without_converter(src_enc, dst_enc, ecflags, &globals.store)?;
    let (mut opts, fallback) = match &keys {
        Some(keys) => (
            transcode_opts_of(keys, ecflags, replacement.as_ref()),
            keys.fallback(),
        ),
        None => (TranscodeOpts::default(), None),
    };
    replace_without_encoding_argument(&mut opts, lfp.try_arg(0), src_enc, dst_enc);
    let xml = xml_mode_of(
        globals,
        keys.as_ref().and_then(|k| k.get(EconvKey::Xml)),
        &opts,
        src_enc,
        dst_enc,
    )?;
    let bytes = transcode_with_fallback(
        vm, globals, self_val, &src_bytes, src_enc, dst_enc, &opts, fallback, xml,
    )?;
    let encoded = Value::string_from_inner(crate::value::RStringInner::from_encoding_scanned(
        &bytes, dst_enc,
    ));
    Ok(of_receivers_class(globals, self_val, encoded))
}

/// The bytes `String#encode` converts and the encoding it reads them
/// in: the receiver's and the source encoding, except under
/// `str_transcode0`'s rule for a decorator (a newline one or `xml:`)
/// between two encodings that are both not ASCII-compatible. The
/// decorators work on ASCII-compatible text, so CRuby first takes the
/// receiver to UTF-8 (`rb_str_conv_enc`, which hands the bytes back as
/// they are when it has no converter or meets a byte it cannot read)
/// and converts from there. That is why the converter it then fails to
/// find for `utf16le.encode("UTF-7", crlf_newline: true)` is the one
/// from UTF-8, and why ISO-2022-JP to itself with `crlf_newline:` is a
/// conversion at all (#2829).
fn decorated_source(
    self_val: Value,
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
    ecflags: i64,
    store: &Store,
) -> (Vec<u8>, crate::value::Encoding) {
    let bytes = self_val.as_rstring_inner().as_bytes().to_vec();
    if ecflags & ECONV_DECORATORS == 0
        || src_enc.is_ascii_compatible()
        || dst_enc.is_ascii_compatible()
    {
        return (bytes, src_enc);
    }
    let utf8 = crate::value::Encoding::UTF8;
    let bytes =
        match transcode_bytes_with_opts(&bytes, src_enc, utf8, &TranscodeOpts::default(), store) {
            Ok(converted) => converted,
            Err(_) => bytes,
        };
    (bytes, utf8)
}

/// `str_transcode0`'s rule for `String#encode` called without an
/// encoding: the conversion (to `default_internal`, or the one a
/// decorator makes of a receiver that is not ASCII-compatible) then
/// replaces what it cannot convert rather than raise, as if
/// `invalid: :replace, undef: :replace` had been written (#2885).
///
/// Between an encoding and itself nothing is asked for by this: only
/// an `invalid: :replace` that was written out scrubs the receiver.
fn replace_without_encoding_argument(
    opts: &mut TranscodeOpts,
    arg0: Option<Value>,
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
) {
    if arg0.is_none_or(|v| v.try_hash_ty().is_some()) && src_enc != dst_enc {
        opts.invalid_replace = true;
        opts.undef_replace = true;
    }
}

/// Whether `String#encode` with no option at all has nothing to ask of
/// a converter: the bytes are the same in both encodings, because the
/// two agree, or because both are ASCII-compatible and the text is
/// 7-bit. CRuby's `str_transcode0` hands back a copy then without
/// opening one (so without the lookups, and without the errors, that
/// opening one brings), and so do the callers here, before anything
/// else is set up: `s.encode("UTF-8")` on a String that is UTF-8
/// already is the common call (#2642).
///
/// No dummy encoding is ASCII-compatible, so the pairs
/// `refuse_pair_without_converter` refuses are never answered for.
#[inline]
fn converts_nothing(
    self_val: Value,
    self_enc: crate::value::Encoding,
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
) -> bool {
    if src_enc == dst_enc {
        return true;
    }
    if !(src_enc.is_ascii_compatible() && dst_enc.is_ascii_compatible()) {
        return false;
    }
    let inner = self_val.as_rstring_inner();
    if src_enc == self_enc {
        // The receiver's own (cached) code range.
        inner.is_ascii_only()
    } else {
        inner.as_bytes().is_ascii()
    }
}

/// Whether options that ask for no decorator leave [`converts_nothing`]
/// its say: between two different ASCII-compatible encodings a 7-bit
/// receiver is handed back whatever `invalid:` / `undef:` / `replace:`
/// / `fallback:` say, since `str_transcode0` opens no converter for it.
/// (It shows where a converter would have refused something 7-bit:
/// ESC on its way into stateless-ISO-2022-JP, #2892.) An encoding and
/// itself is another matter: `invalid: :replace` scrubs there.
#[inline]
fn seven_bit_with_no_decorator(
    self_val: Value,
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
    ecflags: i64,
) -> bool {
    ecflags & ECONV_DECORATORS == 0
        && src_enc != dst_enc
        && self_val.as_rstring_inner().as_bytes().is_ascii()
}

/// `String#encode`'s answer is of the receiver's class, whether or not
/// anything was converted (`encoded_dup`: `rb_str_dup(str)`, or the
/// converted String given `rb_obj_class(str)`) — unlike most String
/// methods, which answer a plain String for a subclass's instance
/// (#2667). `v` is the String just made.
#[inline]
fn of_receivers_class(globals: &Globals, self_val: Value, mut v: Value) -> Value {
    if self_val.rvalue().class() != STRING_CLASS {
        v.change_class_fresh(self_val.real_class(&globals.store).id());
    }
    v
}

///
/// ### String#encode!
///
/// - encode!(encoding, **opts) -> self
/// - encode!(dst_encoding, src_encoding, **opts) -> self
/// - encode!(**opts) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/encode=21.html]
#[monoruby_builtin]
pub(super) fn encode_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let mut self_val = lfp.self_val();
    self_val.ensure_string_mutable(vm, globals)?;
    let self_enc = self_val.as_rstring_inner().encoding();
    let opts_val = get_options_hash_value([lfp.try_arg(0), lfp.try_arg(1), lfp.try_arg(2)]);
    let keys = EconvKeys::of(opts_val);
    let ecflags = match &keys {
        Some(keys) => econv_flags(keys)?,
        None => 0,
    };
    let replacement = prepare_replacement(
        vm,
        globals,
        keys.as_ref().and_then(|k| k.get(EconvKey::Replace)),
    )?;
    let (src_enc, dst_enc_opt) = resolve_encode_pair(
        vm,
        globals,
        lfp.try_arg(0),
        lfp.try_arg(1),
        self_enc,
        ecflags,
    )?;
    let dst_enc = dst_enc_opt.unwrap_or(self_enc);
    // As in `encode`: bytes that are the same in both encodings stay
    // where they are, and are re-tagged when the encoding changes.
    if (keys.is_none() || seven_bit_with_no_decorator(self_val, src_enc, dst_enc, ecflags))
        && converts_nothing(self_val, self_enc, src_enc, dst_enc)
    {
        if dst_enc != self_enc {
            self_val.as_rstring_inner_mut().retag_under(dst_enc);
        }
        return Ok(self_val);
    }
    let (src_bytes, src_enc) =
        decorated_source(self_val, src_enc, dst_enc, ecflags, &globals.store);
    refuse_pair_without_converter(src_enc, dst_enc, ecflags, &globals.store)?;
    let (mut opts, fallback) = match &keys {
        Some(keys) => (
            transcode_opts_of(keys, ecflags, replacement.as_ref()),
            keys.fallback(),
        ),
        None => (TranscodeOpts::default(), None),
    };
    replace_without_encoding_argument(&mut opts, lfp.try_arg(0), src_enc, dst_enc);
    let xml = xml_mode_of(
        globals,
        keys.as_ref().and_then(|k| k.get(EconvKey::Xml)),
        &opts,
        src_enc,
        dst_enc,
    )?;
    let bytes = transcode_with_fallback(
        vm, globals, self_val, &src_bytes, src_enc, dst_enc, &opts, fallback, xml,
    )?;
    self_val.replace_with_inner(crate::value::RStringInner::from_encoding_scanned(
        &bytes, dst_enc,
    ));
    Ok(self_val)
}

/// Parse `String#encode`'s keyword options (`invalid:`, `undef:`,
/// `replace:`) into a `TranscodeOpts`. Unknown keys are ignored
/// (CRuby silently does the same) — `xml:` is handled separately.
/// A replacement String, as its bytes and their encoding, as
/// characters, whatever encoding it was given in. `None` when no
/// converter reads it (`"\xFF".b`).
///
/// CRuby converts the replacement into the destination as soon as it
/// has one, so a replacement written in the source's encoding — or in
/// the destination's — is as good as one written in UTF-8. Reading it
/// through `is_str`, which answers only for valid UTF-8, dropped
/// those silently and left the default `"?"` in their place (#1583).
/// The pipeline here carries the replacement as text and converts it
/// with everything else, so this is that conversion one step earlier.
fn replacement_text_bytes(
    bytes: &[u8],
    enc: crate::value::Encoding,
    store: &Store,
) -> Option<String> {
    // (7-bit bytes are the text only where the encoding reads them
    // as ASCII: `"!"` in UTF-16LE is two of them, #2892. One that has
    // no converter, as EMACS-MULE, is not read at all.)
    if !has_codec(enc) {
        return None;
    }
    if let Ok(s) = std::str::from_utf8(bytes)
        && ((bytes.is_ascii() && enc.is_ascii_compatible()) || enc.is_utf8_compatible())
    {
        return Some(s.to_string());
    }
    let utf8 = transcode_bytes_with_opts(
        bytes,
        enc,
        crate::value::Encoding::UTF8,
        &TranscodeOpts::default(),
        store,
    )
    .ok()?;
    String::from_utf8(utf8).ok()
}

/// `replace:` as `rb_econv_prepare_options` settles it, which is
/// before either encoding is looked at: `StringValue` (so anything
/// but nil that is no String and has no `to_str` is a TypeError,
/// `false` included), then a refusal of a String that is broken in
/// its own encoding (#2669).
struct Replacement {
    /// The replacement as text, when it has one (see
    /// [`replacement_text_bytes`]).
    text: Option<String>,
    /// Its bytes and the encoding it was given in.
    given: (Vec<u8>, crate::value::Encoding),
}

/// The String that a `replace:` value (not nil) is, by `to_str`, which
/// has to be a sound one.
fn convert_replacement(vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<Value> {
    let s = v.coerce_to_rstring(vm, globals)?;
    if !s.is_valid_encoding() {
        return Err(MonorubyErr::argumenterr(format!(
            "replacement string is broken: {} as {}",
            s.dump_quoted(),
            s.encoding().name()
        )));
    }
    Ok(s.as_val())
}

/// [`Replacement`] of a `replace:` value. `to_str` re-enters Ruby,
/// and the answer is taken apart here, so no caller holds the
/// converted String across anything else.
fn prepare_replacement(
    vm: &mut Executor,
    globals: &mut Globals,
    v: Option<Value>,
) -> Result<Option<Replacement>> {
    let Some(v) = v.filter(|v| !v.is_nil()) else {
        return Ok(None);
    };
    let s = convert_replacement(vm, globals, v)?;
    let s = s.as_rstring_inner();
    Ok(Some(Replacement {
        text: replacement_text_bytes(s.as_bytes(), s.encoding(), &globals.store),
        given: (s.as_bytes().to_vec(), s.encoding()),
    }))
}

/// The [`TranscodeOpts`] of options read already, `flags` being what
/// `econv_flags` answered for them and `replacement` what
/// [`prepare_replacement`] made of `replace:`.
fn transcode_opts_of(
    keys: &EconvKeys,
    flags: i64,
    replacement: Option<&Replacement>,
) -> TranscodeOpts {
    let mut out = TranscodeOpts::default();
    if keys.get(EconvKey::Invalid).is_some_and(is_replace_sym) {
        out.invalid_replace = true;
    }
    if keys.get(EconvKey::Undef).is_some_and(is_replace_sym) {
        out.undef_replace = true;
    }
    if let Some(r) = replacement {
        out.replace = r.text.clone();
        out.replace_given = Some(r.given.clone());
        // CRuby's `econv_opts`: a bare `replace:` implies
        // `undef: :replace` — but only when `invalid: :replace`
        // was *not* given, so `invalid: :replace, replace: ""`
        // still raises on an unconvertible character.
        if !out.invalid_replace {
            out.undef_replace = true;
        }
    }
    with_newline_flags(out, flags)
}

/// `invalid: :replace` in an IO's conversion flags.
pub(crate) const IO_INVALID_REPLACE: i64 = 1;
/// `undef: :replace` in an IO's conversion flags.
pub(crate) const IO_UNDEF_REPLACE: i64 = 2;
/// `xml: :text` in an IO's conversion flags.
pub(crate) const IO_XML_TEXT: i64 = 4;
/// `xml: :attr` in an IO's conversion flags.
pub(crate) const IO_XML_ATTR: i64 = 8;
/// The opening quote of `xml: :attr` has been read, not a choice of the
/// options but where the read converter is.
pub(crate) const IO_XML_READ_OPEN: i64 = 16;
/// As [`IO_XML_READ_OPEN`], for the closing quote.
pub(crate) const IO_XML_READ_CLOSED: i64 = 32;

/// The conversion options an IO keeps for what it reads and writes:
/// CRuby's `encs.ecflags` and `encs.ecopts`. The objects are the ones
/// the options Hash holds until the options are stored on the stream,
/// so nothing is allocated here for a caller to root.
#[derive(Debug, Clone, Copy, Default, PartialEq)]
pub(crate) struct IoEcopts {
    /// `IO_INVALID_REPLACE` and its like.
    pub flags: i64,
    /// The `replace:` String.
    pub replace: Option<Value>,
    /// The `fallback:` object, which only the write side asks.
    pub fallback: Option<Value>,
}

impl IoEcopts {
    pub(crate) fn is_default(&self) -> bool {
        self.flags == 0 && self.replace.is_none() && self.fallback.is_none()
    }

    pub(crate) fn xml(&self) -> Option<XmlMode> {
        if self.flags & IO_XML_TEXT != 0 {
            Some(XmlMode::Text)
        } else if self.flags & IO_XML_ATTR != 0 {
            Some(XmlMode::Attr)
        } else {
            None
        }
    }
}

/// The options of a stream after `rb_econv_prepare_options(opthash,
/// &ecopts, ecflags)` with the stream's current flags as `prev_flags`.
///
/// CRuby keeps the `invalid:` / `undef:` / `xml:` choices as bits of
/// `encs.ecflags`, which `econv_opts` only ever *sets*, and the
/// `replace:` String and the `fallback:` object in `encs.ecopts`, which
/// is rebuilt from the new Hash each time — so a later `#set_encoding`
/// without options keeps `invalid: :replace` but goes back to the
/// default replacement.
/// `hash` is `None` when no options were given. A value other than
/// `:replace` (or nil) for `invalid:` / `undef:` is CRuby's
/// ArgumentError; `replace:` is a String by `to_str`, not broken in
/// its own encoding. The answer has a copy of it, which the temporary
/// stack keeps until the running builtin has stored it.
pub(crate) fn io_read_ecopts(
    vm: &mut Executor,
    globals: &mut Globals,
    prev_flags: i64,
    hash: Option<crate::value::Hashmap>,
) -> Result<IoEcopts> {
    let mut flags = prev_flags & !(IO_XML_READ_OPEN | IO_XML_READ_CLOSED);
    let Some(hash) = hash else {
        return Ok(IoEcopts {
            flags,
            ..IoEcopts::default()
        });
    };
    let get = |key: &str| find_hash_value_for_symbol(&hash, key).filter(|v| !v.is_nil());
    let is_replace = |v: Value| v.try_symbol().is_some_and(|s| s.get_name() == "replace");
    if let Some(v) = get("invalid") {
        if !is_replace(v) {
            return Err(MonorubyErr::argumenterr(
                "unknown value for invalid character option",
            ));
        }
        flags |= IO_INVALID_REPLACE;
    }
    if let Some(v) = get("undef") {
        if !is_replace(v) {
            return Err(MonorubyErr::argumenterr(
                "unknown value for undefined character option",
            ));
        }
        flags |= IO_UNDEF_REPLACE;
    }
    let mut replace = None;
    if let Some(v) = get("replace") {
        if flags & IO_INVALID_REPLACE == 0 {
            flags |= IO_UNDEF_REPLACE;
        }
        let given = convert_replacement(vm, globals, v)?;
        let mut copy = Value::string_from_inner(given.as_rstring_inner().clone());
        copy.set_frozen();
        vm.temp_push(copy);
        replace = Some(copy);
    }
    // The value of `newline:` is checked here too, wherever the options
    // are read (`econv_opts`, #2682).
    for (option, known) in [
        ("xml", &["text", "attr"][..]),
        ("newline", &["universal", "crlf", "cr", "lf"][..]),
    ] {
        if let Some(v) = get(option)
            && !v
                .try_symbol()
                .is_some_and(|s| known.contains(&s.get_name().as_str()))
        {
            return Err(MonorubyErr::argumenterr(match v.try_symbol() {
                Some(sym) => format!("unexpected value for {option} option: {}", sym.get_name()),
                None => format!("unexpected value for {option} option"),
            }));
        }
    }
    if let Some(v) = get("xml") {
        flags |= if v == Value::symbol_from_str("attr") {
            IO_XML_ATTR
        } else {
            IO_XML_TEXT
        };
    }
    Ok(IoEcopts {
        flags,
        replace,
        fallback: get("fallback"),
    })
}

/// The last step of a write stream's conversion, from `text` in the
/// ASCII-compatible partner of `dst` to `dst`: CRuby's `fptr->writeconv`,
/// which has the stream's `invalid:` / `undef:` / `replace:` but not its
/// `fallback:`, and of `xml:` only the numeric references.
pub(super) fn encode_from_partner(
    vm: &mut Executor,
    globals: &mut Globals,
    text: Value,
    dst: crate::value::Encoding,
    ecopts: &IoEcopts,
) -> Result<Vec<u8>> {
    let src = text.as_rstring_inner().encoding();
    let bytes = text.as_rstring_inner().as_bytes().to_vec();
    let opts = io_transcode_opts(&globals.store, ecopts);
    let xml = ecopts.xml().map(|_| XmlMode::References);
    transcode_with_fallback(vm, globals, text, &bytes, src, dst, &opts, None, xml)
}

/// `bytes`, read from a stream opened with `xml:`, in the encoding the
/// stream reads into: the conversion with the escapes and the numeric
/// references. The quotes of `:attr` belong around everything the
/// stream reads, so the ones around this piece are left out.
pub(super) fn read_with_xml(
    vm: &mut Executor,
    globals: &mut Globals,
    bytes: &[u8],
    (src, dst): (crate::value::Encoding, crate::value::Encoding),
    mode: XmlMode,
    ecopts: &IoEcopts,
) -> Result<Vec<u8>> {
    if src == dst {
        return Ok(xml_escape_bytes(bytes, mode));
    }
    let source = Value::bytes(bytes.to_vec());
    let opts = io_transcode_opts(&globals.store, ecopts);
    let mut out =
        transcode_with_fallback(vm, globals, source, bytes, src, dst, &opts, None, Some(mode))?;
    if matches!(mode, XmlMode::Attr) {
        let quote = xml_quote(&globals.store, dst).len();
        out.truncate(out.len() - quote);
        out.drain(..quote);
    }
    Ok(out)
}

/// The quote of `xml: :attr` in `enc`.
pub(super) fn xml_quote(store: &Store, enc: crate::value::Encoding) -> Vec<u8> {
    let utf8 = crate::value::Encoding::UTF8;
    transcode_bytes_with_opts(b"\"", utf8, enc, &TranscodeOpts::default(), store)
        .unwrap_or_else(|_| b"\"".to_vec())
}

/// The [`TranscodeOpts`] an IO's conversion runs with, from what
/// [`io_read_ecopts`] settled.
pub(crate) fn io_transcode_opts(store: &Store, ecopts: &IoEcopts) -> TranscodeOpts {
    let mut out = TranscodeOpts {
        invalid_replace: ecopts.flags & IO_INVALID_REPLACE != 0,
        undef_replace: ecopts.flags & IO_UNDEF_REPLACE != 0,
        ..TranscodeOpts::default()
    };
    if let Some(v) = ecopts.replace {
        let inner = v.as_rstring_inner();
        let (bytes, enc) = (inner.as_bytes(), inner.encoding());
        out.replace = replacement_text_bytes(bytes, enc, store);
        out.replace_given = Some((bytes.to_vec(), enc));
    }
    out
}

/// Whether `err` is an `Encoding::UndefinedConversionError`.
fn is_undefined_conversion_error(store: &Store, err: &MonorubyErr) -> bool {
    let crate::MonorubyErrKind::Other(cid) = err.kind() else {
        return false;
    };
    let Some(enc_const) = store.get_constant_noautoload(OBJECT_CLASS, IdentId::ENCODING) else {
        return false;
    };
    store
        .get_constant_noautoload(
            enc_const.as_class_id(),
            IdentId::get_id("UndefinedConversionError"),
        )
        .map(|c| c.as_class_id())
        == Some(*cid)
}

/// Transcode with `String#encode`'s `fallback:` semantics, which are
/// `transcode_loop`'s: the conversion runs until a character has no
/// place to go (an `UndefinedConversionError`), the fallback object —
/// a Hash, a Proc, a Method, anything responding to `[]` — is asked
/// for that character, its answer is written where the character would
/// have been, and the conversion goes on behind it.
///
/// - The character is handed over as the hop that refused it read it:
///   the source's own bytes for a cell that has no character
///   (`"\xA9\xDF"` in CP51932, #2904), UTF-8 for a character the
///   destination has no cell for, `"\x8F\xAB\xB1"` in EUC-JP on the way
///   into ISO-2022-JP, the vendor's `UTF8-DoCoMo` on the way into
///   `SJIS-DoCoMo`.
/// - `nil` from the fallback raises the error of that character; a
///   non-String answer goes through `#to_str` (never `#to_s`).
/// - The answer is converted into the text the last transcoder writes
///   from (`insert_text_encoding`: the destination itself, or the
///   stateless form in front of an escape-sequence encoder) and
///   inserted behind the decorators, so a newline in it is not
///   rewritten. One that does not convert is `ArgumentError: too big
///   fallback string`.
///
/// monoruby's transcoder takes its whole input through one hop after
/// the other, so there is no converter to stop and resume. The walk
/// below gets the same answer from conversions of pieces: the text is
/// cut between characters, a piece that converts is done with, and a
/// piece that does not is halved until the one character at fault is
/// left. The pieces start small after a refused character and double,
/// so the work stays near one conversion of the text however many
/// characters are refused.
///
/// The `xml:` option rides the same walk, as it rides the same
/// converter in CRuby (#2935): the text takes the path it takes
/// without the option, the escapes run where the newline decorators
/// run (in front of them, on what the conversion wrote), and a refused
/// character becomes `&#xHEX;` when it has a Unicode meaning
/// (`output_hex_charref`, which converts it to UTF-32BE). One that has
/// none is the error it is without the option, and so goes to the
/// fallback when there is one. What is inserted — a reference, the
/// fallback's answer, the replacement of a malformed sequence — is
/// behind the decorators and is not escaped.
///
/// `src_bytes` is a copy of `source`'s bytes, so the fallback (Ruby
/// code) cannot pull them from under the walk; `source` itself is
/// checked after each call as `transcode_loop` checks it — a length
/// other than the one it started with is `RuntimeError: string
/// modified`.
fn transcode_with_fallback(
    vm: &mut Executor,
    globals: &mut Globals,
    source: Value,
    src_bytes: &[u8],
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
    opts: &TranscodeOpts,
    fallback: Option<Value>,
    xml: Option<XmlMode>,
) -> Result<Vec<u8>> {
    let index_id = IdentId::get_id("[]");
    // Without `xml:` the conversion is tried in one go, and the walk
    // is for a text that holds a character to ask the fallback about.
    let mut first_err = None;
    if xml.is_none() {
        let first = transcode_bytes_with_opts(src_bytes, src_enc, dst_enc, opts, &globals.store);
        let err = match (first, fallback) {
            (Ok(b), _) => return Ok(b),
            (Err(e), None) => return Err(e),
            (Err(e), Some(_)) => e,
        };
        if !is_undefined_conversion_error(&globals.store, &err) {
            return Err(err);
        }
        first_err = Some(err);
    }
    let fallback = fallback.filter(|f| globals.check_method(*f, index_id).is_some());
    if fallback.is_none()
        && let Some(err) = first_err
    {
        return Err(err);
    }
    // Not `src_bytes`' length: a decorator between two encodings that
    // are not ASCII-compatible had the receiver converted to UTF-8
    // first (`decorated_source`).
    let source_len = source.as_rstring_inner().len();
    // An error of a piece is worded for the piece; the conversion it
    // is part of is this one.
    let whole = |mut e: MonorubyErr| {
        if let Some(msg) = name_whole_chain(e.message(), src_enc, dst_enc) {
            e.set_msg(msg);
        }
        e
    };
    // The text the pieces are written in, and the encoder behind it
    // that runs once, over all of it, at the end.
    let work_dst = fallback_text_encoding(dst_enc);
    // The replacement of a malformed sequence is inserted like a
    // fallback's answer, behind the decorators. A piece replaces on
    // its own all the same, unless the replacement holds a byte the
    // decorators would rewrite: then the walk stops at the sequence.
    let inserts_replacement = xml.is_some()
        && opts.invalid_replace
        && opts
            .replace_str(dst_enc)
            .bytes()
            .any(|b| b"&<>\"'\r\n".contains(&b));
    // The pieces convert without the newline decorators, which run on
    // what the conversion wrote and not on what the fallback answered.
    // Under `xml:` a refused character is the walk's to settle, so
    // `undef: :replace` is set aside (the two share one field of the
    // converter's flags, and the reference wins).
    let last_opts = TranscodeOpts {
        replace: (opts.invalid_replace || opts.undef_replace)
            .then(|| opts.replace_str(dst_enc).to_string()),
        replace_given: None,
        undef_replace: opts.undef_replace && xml.is_none(),
        universal_newline: false,
        crlf_newline: false,
        cr_newline: false,
        lf_newline: false,
        ..opts.clone()
    };
    let piece_opts = TranscodeOpts {
        invalid_replace: opts.invalid_replace && !inserts_replacement,
        ..last_opts.clone()
    };
    // A source that cannot be cut between its characters — escape
    // sequences, a byte order mark, UTF8-MAC's composing reader — goes
    // through its own first hop whole.
    //
    // Any other hop the whole text gets through holds nothing for the
    // walk either, so the text is taken through it at once: what is
    // left to cut is the text in front of the hop that refuses, or of
    // the last one. A hop is tried without the replacements, which
    // are characters of the destination.
    let strict_opts = TranscodeOpts {
        invalid_replace: false,
        undef_replace: false,
        replace: None,
        ..last_opts.clone()
    };
    let mut cur = src_enc;
    let mut held: Option<Vec<u8>> = None;
    while cur != work_dst {
        let next = econv_path(cur, work_dst).and_then(|p| p.get(1).copied());
        if !reads_across_characters(cur) {
            let bytes = held.as_deref().unwrap_or(src_bytes);
            match next.filter(|next| *next != work_dst).map(|next| {
                let hop = transcode_bytes_with_opts(bytes, cur, next, &strict_opts, &globals.store);
                (next, hop)
            }) {
                Some((next, Ok(b))) => {
                    held = Some(b);
                    cur = next;
                    continue;
                }
                _ => break,
            }
        }
        let Some(next) = next else {
            return Err(first_err.unwrap_or_else(|| {
                converter_not_found(&globals.store, src_enc, dst_enc, opts, xml)
            }));
        };
        let bytes = held.as_deref().unwrap_or(src_bytes);
        // The replacement is a character of the destination, and the
        // stateless form of an escape-sequence source may have no cell
        // for it (U+FFFD on the way to UTF-8).
        let fits = last_opts.replace.as_deref().is_none_or(|r| {
            let utf8 = crate::value::Encoding::UTF8;
            transcode_bytes_with_opts(
                r.as_bytes(),
                utf8,
                next,
                &TranscodeOpts::default(),
                &globals.store,
            )
            .is_ok()
        });
        let hop_opts = if fits { &last_opts } else { &strict_opts };
        match transcode_bytes_with_opts(bytes, cur, next, hop_opts, &globals.store) {
            Ok(b) => {
                held = Some(b);
                cur = next;
            }
            Err(e) if fits || !opts.invalid_replace => return Err(whole(e)),
            Err(_) => {
                // Malformed, and nothing to stand for the replacement
                // on the way: the text converts in one piece, to where
                // the replacement is a character. A cell without a
                // character in it is then the error, and neither a
                // reference nor a question to the fallback.
                held = Some(
                    transcode_bytes_with_opts(bytes, cur, work_dst, &last_opts, &globals.store)
                        .map_err(whole)?,
                );
                cur = work_dst;
            }
        }
    }
    let bytes = held.as_deref().unwrap_or(src_bytes);
    let mut w = Insertions {
        out: Vec::with_capacity(bytes.len() + 2),
        run: vec![],
        opts,
        xml,
        fallback,
        work_dst,
        source,
        source_len,
        conversion: (src_enc, dst_enc),
        piece_opts: &piece_opts,
        // CP50220's and CP50221's encoders have no cell for the bytes
        // that would read as their own escapes (`jis_refused_control`),
        // so the hop behind the walk refuses characters too (#2892).
        encoder_refuses_controls: work_dst != dst_enc
            && transcode_bytes_with_opts(&[0x1b], work_dst, dst_enc, &piece_opts, &globals.store)
                .is_err_and(|e| is_undefined_conversion_error(&globals.store, &e)),
    };
    if matches!(xml, Some(XmlMode::Attr)) {
        // CRuby's quote decorator writes the opening quote with the
        // first byte that reaches it, which puts a reference inserted
        // before that byte in front of the quote whenever another
        // decorator or an encoder follows. The quote opens the value
        // here in every case.
        w.out.push(b'"');
    }
    const FIRST_SPAN: usize = 1;
    let mut span = FIRST_SPAN;
    let mut pos = 0;
    if xml.is_some()
        && let Some(holds) = Holds::of(cur, work_dst)
        && let Ok(text) = std::str::from_utf8(bytes)
    {
        // The last hop is one whose cells can be asked for without
        // running it: the characters it has none for are written as
        // references, and what lies between them is converted.
        for (at, c) in text.char_indices() {
            if holds.holds(c) {
                continue;
            }
            let Ok(b) = transcode_bytes_with_opts(
                &bytes[pos..at],
                cur,
                work_dst,
                &piece_opts,
                &globals.store,
            ) else {
                break;
            };
            w.run.extend(b);
            w.decorate();
            push_hex_charref(&mut w.out, c);
            pos = at + c.len_utf8();
        }
    }
    if xml.is_some()
        && cur != work_dst
        && let Ok(b) =
            transcode_bytes_with_opts(&bytes[pos..], cur, work_dst, &piece_opts, &globals.store)
    {
        // Nothing (more) to insert: the text converts as it does
        // without the option.
        w.converted(vm, globals, &b)?;
        pos = bytes.len();
    }
    while cur != work_dst && pos < bytes.len() {
        let cuts = cut_points(cur, bytes, pos, span);
        let piece = |end: usize, store: &Store| {
            transcode_bytes_with_opts(&bytes[pos..end], cur, work_dst, &piece_opts, store)
        };
        let end = cuts[cuts.len() - 1];
        let mut bad = match piece(end, &globals.store) {
            Ok(b) => {
                w.converted(vm, globals, &b)?;
                pos = end;
                span = (span * 2).min(1 << 16);
                continue;
            }
            Err(e) => e,
        };
        // `cuts[good - 1]` is the last cut the text converts up to
        // (`pos` itself for 0), `cuts[fails]` the first it does not.
        let (mut good, mut fails) = (0, cuts.len() - 1);
        let mut converted = vec![];
        while good < fails {
            let mid = (good + fails) / 2;
            match piece(cuts[mid], &globals.store) {
                Ok(b) => {
                    good = mid + 1;
                    converted = b;
                }
                Err(e) => {
                    fails = mid;
                    bad = e;
                }
            }
        }
        w.converted(vm, globals, &converted)?;
        let start = if good == 0 { pos } else { cuts[good - 1] };
        let stop = cuts[fails];
        pos = stop;
        span = FIRST_SPAN;
        if !is_undefined_conversion_error(&globals.store, &bad) {
            if inserts_replacement {
                // A cut never falls inside a run of malformed bytes,
                // so the piece at fault is such a run and nothing
                // else: its replacements go in as they are.
                let replaced = transcode_bytes_with_opts(
                    &bytes[start..stop],
                    cur,
                    work_dst,
                    &last_opts,
                    &globals.store,
                )
                .map_err(whole)?;
                w.insert(&replaced);
                continue;
            }
            // Malformed bytes: what follows them is part of how they
            // are reported, and the piece may have ended on them.
            return Err(
                match transcode_bytes_with_opts(
                    &bytes[start..],
                    cur,
                    work_dst,
                    &piece_opts,
                    &globals.store,
                ) {
                    Err(e) if !is_undefined_conversion_error(&globals.store, &e) => e,
                    _ => bad,
                },
            );
        }
        let (ch, ch_enc) =
            error_char_of(bad.message()).unwrap_or_else(|| (bytes[start..stop].to_vec(), cur));
        // The character a later hop refused may be one of several the
        // source character became on the way (a keycap of `SJIS-KDDI`
        // is a digit and U+20E3): the others are converted, each in
        // its turn.
        let became = (ch_enc != cur)
            .then(|| {
                transcode_bytes_with_opts(
                    &bytes[start..stop],
                    cur,
                    ch_enc,
                    &TranscodeOpts::default(),
                    &globals.store,
                )
                .ok()
            })
            .flatten()
            .filter(|became| *became != ch);
        let Some(became) = became else {
            w.refused(vm, globals, bad, &ch, ch_enc)?;
            continue;
        };
        let mut at = 0;
        while at < became.len() {
            let next = cut_points(ch_enc, &became, at, 1)[0];
            let one = &became[at..next];
            at = next;
            match transcode_bytes_with_opts(one, ch_enc, work_dst, &piece_opts, &globals.store) {
                Ok(b) => w.converted(vm, globals, &b)?,
                Err(e) if is_undefined_conversion_error(&globals.store, &e) => {
                    let (ch, ch_enc) =
                        error_char_of(e.message()).unwrap_or_else(|| (one.to_vec(), ch_enc));
                    w.refused(vm, globals, e, &ch, ch_enc)?;
                }
                Err(e) => return Err(whole(e)),
            }
        }
    }
    if cur == work_dst {
        // Nothing to cut: the only hop left is the encoder's.
        w.converted(vm, globals, &bytes[pos..])?;
    }
    w.decorate();
    let mut out = w.out;
    if matches!(xml, Some(XmlMode::Attr)) {
        out.push(b'"');
    }
    if work_dst == dst_enc {
        return Ok(out);
    }
    transcode_bytes_with_opts(&out, work_dst, dst_enc, &last_opts, &globals.store).map_err(whole)
}

/// What [`transcode_with_fallback`] has written, and how it writes
/// what does not come out of the conversion itself.
struct Insertions<'a> {
    /// The result so far, in `work_dst`.
    out: Vec<u8>,
    /// What the conversion wrote since the last insertion, not
    /// decorated yet.
    run: Vec<u8>,
    opts: &'a TranscodeOpts,
    xml: Option<XmlMode>,
    /// The `fallback:` object, when it answers `[]`.
    fallback: Option<Value>,
    /// The encoding the text is assembled in.
    work_dst: crate::value::Encoding,
    /// The receiver and the length it had when the walk began.
    source: Value,
    source_len: usize,
    /// The conversion asked for, which an error is worded for.
    conversion: (crate::value::Encoding, crate::value::Encoding),
    /// The options a piece converts with.
    piece_opts: &'a TranscodeOpts,
    /// Whether the encoder from `work_dst` to the destination refuses
    /// bytes of its own.
    encoder_refuses_controls: bool,
}

impl Insertions<'_> {
    /// Moves `run` behind `out` through the decorators: the `xml:`
    /// escapes, then the newline conversion.
    fn decorate(&mut self) {
        if self.run.is_empty() {
            return;
        }
        let escaped;
        let text: &[u8] = match self.xml {
            Some(mode) => {
                escaped = xml_escape_bytes(&self.run, mode);
                &escaped
            }
            None => &self.run,
        };
        if self.opts.has_newline() {
            self.out
                .extend(crate::value::apply_newline_bytes(text, self.opts));
        } else {
            self.out.extend_from_slice(text);
        }
        self.run.clear();
    }

    /// Writes `text` (in `work_dst`) behind the decorators, as
    /// `rb_econv_insert_output` does.
    fn insert(&mut self, text: &[u8]) {
        self.decorate();
        self.out.extend_from_slice(text);
    }

    /// Text the conversion wrote, in `work_dst`. A byte in it the
    /// encoder refuses is settled where it stands, as the character of
    /// `work_dst` it is: CRuby's last transcoder is that encoder, and
    /// it stops there.
    fn converted(&mut self, vm: &mut Executor, globals: &mut Globals, text: &[u8]) -> Result<()> {
        let mut rest = text;
        while self.encoder_refuses_controls
            && let Some(at) = jis_refused_control(rest)
            && let Some(refusal) = self.encoder_refusal(rest[at], &globals.store)
        {
            self.run.extend_from_slice(&rest[..at]);
            self.refused(vm, globals, refusal, &rest[at..=at], self.work_dst)?;
            rest = &rest[at + 1..];
        }
        self.run.extend_from_slice(rest);
        Ok(())
    }

    /// The error of the encoder for `byte` of `work_dst`, if it
    /// refuses the byte.
    fn encoder_refusal(&self, byte: u8, store: &Store) -> Option<MonorubyErr> {
        transcode_bytes_with_opts(
            &[byte],
            self.work_dst,
            self.conversion.1,
            self.piece_opts,
            store,
        )
        .err()
        .filter(|e| is_undefined_conversion_error(store, e))
    }

    /// Settles the character `ch` (in `ch_enc`) that a hop refused
    /// with the error `bad`, the error of a piece, and writes what
    /// stands for it behind the decorators. The encoder reads that
    /// like the rest of the text, so a byte in it that the encoder
    /// refuses is settled in turn — for as long as the fallback
    /// answers with one, as on CRuby.
    fn refused(
        &mut self,
        vm: &mut Executor,
        globals: &mut Globals,
        bad: MonorubyErr,
        ch: &[u8],
        ch_enc: crate::value::Encoding,
    ) -> Result<()> {
        let mut answer = self.settle(vm, globals, bad, ch, ch_enc)?;
        self.decorate();
        let mut from = 0;
        while self.encoder_refuses_controls
            && let Some(at) = jis_refused_control(&answer[from..]).map(|at| from + at)
            && let Some(refusal) = self.encoder_refusal(answer[at], &globals.store)
        {
            let again = self.settle(vm, globals, refusal, &answer[at..=at], self.work_dst)?;
            answer.splice(at..=at, again);
            from = at;
        }
        self.out.extend(answer);
        Ok(())
    }

    /// What stands for the refused character `ch` (in `ch_enc`), in
    /// `work_dst`: its numeric reference under `xml:` when it has one,
    /// else the fallback's answer, else the error `bad`, worded for
    /// the whole conversion.
    fn settle(
        &self,
        vm: &mut Executor,
        globals: &mut Globals,
        mut bad: MonorubyErr,
        ch: &[u8],
        ch_enc: crate::value::Encoding,
    ) -> Result<Vec<u8>> {
        if self.xml.is_some()
            && let Some(refs) = hex_charrefs(ch, ch_enc, &globals.store)
        {
            return Ok(refs);
        }
        let (src_enc, dst_enc) = self.conversion;
        if let Some(msg) = name_whole_chain(bad.message(), src_enc, dst_enc) {
            bad.set_msg(msg);
        }
        let Some(fallback) = self.fallback else {
            return Err(bad);
        };
        let ch = Value::string_from_inner(crate::value::RStringInner::from_encoding(ch, ch_enc));
        let index_id = IdentId::get_id("[]");
        let rep = vm.invoke_method_inner(globals, index_id, fallback, &[ch], None, None)?;
        crate::value::rvalue::check_string_not_modified(self.source, self.source_len)?;
        if rep.is_nil() {
            return Err(bad);
        }
        let rep_str = if rep.is_rstring_inner().is_some() {
            rep
        } else if let Some(converted) =
            crate::coerce::check_funcall(vm, globals, rep, IdentId::TO_STR)?
        {
            if converted.is_rstring_inner().is_none() {
                return Err(MonorubyErr::cant_convert_error(
                    globals,
                    rep,
                    converted,
                    "String",
                    IdentId::TO_STR,
                ));
            }
            converted
        } else {
            return Err(MonorubyErr::typeerr(format!(
                "no implicit conversion of {} into String",
                rep.builtin_class_name(globals)
            )));
        };
        let inner = rep_str.as_rstring_inner();
        if inner.encoding() == self.work_dst {
            // `rb_econv_insert_output` converts only between two
            // encodings: bytes already in the one it writes go in as
            // they are.
            return Ok(inner.as_bytes().to_vec());
        }
        transcode_bytes_with_opts(
            inner.as_bytes(),
            inner.encoding(),
            self.work_dst,
            &TranscodeOpts::default(),
            &globals.store,
        )
        .map_err(|_| MonorubyErr::argumenterr("too big fallback string"))
    }
}

/// The numeric character references of a character refused under
/// `xml:`: `ch`, in the encoding `enc` the hop that refused it read it
/// in, as `&#xHEX;` per code point. `None` when the character has no
/// Unicode meaning (a cell without a character, a carrier's emoji
/// outside Unicode): CRuby's `output_hex_charref` fails to convert it
/// to UTF-32BE then, and the undefined conversion stands.
fn hex_charrefs(ch: &[u8], enc: crate::value::Encoding, store: &Store) -> Option<Vec<u8>> {
    let utf8 = crate::value::Encoding::UTF8;
    let converted;
    let text = if enc == utf8 {
        std::str::from_utf8(ch).ok()?
    } else {
        converted =
            transcode_bytes_with_opts(ch, enc, utf8, &TranscodeOpts::DEFAULT, store).ok()?;
        std::str::from_utf8(&converted).ok()?
    };
    let mut refs = Vec::with_capacity(10);
    for c in text.chars() {
        push_hex_charref(&mut refs, c);
    }
    Some(refs)
}

/// `&#xHEX;` of `c`, in upper-case digits, behind `out`.
fn push_hex_charref(out: &mut Vec<u8>, c: char) {
    use std::io::Write;
    // Writing to a Vec does not fail.
    let _ = write!(out, "&#x{:X};", c as u32);
}

/// The characters of UTF-8 a hop into `dst` has a cell for, where
/// that can be said without running the hop: none above ASCII for
/// US-ASCII and ASCII-8BIT, and the table for a single-byte code page.
enum Holds {
    Ascii,
    Table(&'static [Option<char>; 128]),
}

impl Holds {
    /// The answer for the hop from `src` to `dst`, when `src` is UTF-8
    /// and the hop is a single one.
    fn of(src: crate::value::Encoding, dst: crate::value::Encoding) -> Option<Self> {
        use crate::value::Encoding as E;
        if src != E::UTF8 || econv_path(src, dst).is_none_or(|p| p.len() != 2) {
            return None;
        }
        if matches!(dst, E::UsAscii | E::Ascii8) {
            return Some(Holds::Ascii);
        }
        single_byte_table(dst).map(Holds::Table)
    }

    fn holds(&self, c: char) -> bool {
        c.is_ascii()
            || match self {
                Holds::Ascii => false,
                Holds::Table(table) => table_holds(table, c),
            }
    }
}

/// The text `rb_econv_insert_output` writes into, which is where the
/// decorators have already run: the destination, or what its encoder
/// reads when the last transcoder is one (`asciicompat_encoder`: the
/// UTF-16 / UTF-32 forms, the escape-sequence encodings, and IBM037,
/// which CRuby reaches from ISO-8859-1).
fn fallback_text_encoding(dst: crate::value::Encoding) -> crate::value::Encoding {
    if dst.name() == "IBM037" {
        return crate::value::Encoding::Iso8859(1);
    }
    crate::value::insert_text_encoding(dst).unwrap_or(dst)
}

/// Whether a reader of `enc` carries something from one character to
/// the next, so that its text cannot be converted in pieces: the
/// designation an escape sequence left, the byte order a mark gave,
/// the base character UTF8-MAC may still compose a mark onto.
fn reads_across_characters(enc: crate::value::Encoding) -> bool {
    jis_wrapper(enc).is_some()
        || dummy_wide_target(enc).is_some()
        || enc == crate::value::Encoding::Utf8(crate::value::UTF8_MAC)
}

/// The places `bytes` of `enc` may be cut at behind `from`, in order,
/// ending with one at least `span` characters on (or with the end of
/// the text). A cut is between two characters, and never inside a run
/// of bytes that are no character: how such a run is divided is the
/// reader's business.
fn cut_points(enc: crate::value::Encoding, bytes: &[u8], from: usize, span: usize) -> Vec<usize> {
    use crate::value::PreciseLen;
    // The converter's own idea of a character, which is wider than the
    // encoding's for the Big5 family and narrower for CP51932.
    let walker = conversion_walker(enc);
    let unit = |at: usize| match walker.map_or_else(
        || crate::value::precise_mbclen(enc, bytes, at),
        |(_, precise)| precise(bytes, at),
    ) {
        PreciseLen::Char(n) => (n, true),
        _ => (enc.unit_width().min(bytes.len() - at), false),
    };
    let mut cuts = Vec::with_capacity(span.min(bytes.len() - from) + 1);
    let mut at = from;
    let mut walked = 0;
    let mut before = true;
    while at < bytes.len() {
        let (len, valid) = unit(at);
        if at > from && (before || valid) {
            cuts.push(at);
            if walked >= span {
                return cuts;
            }
        }
        before = valid;
        at += len;
        walked += 1;
    }
    cuts.push(bytes.len());
    cuts
}

/// The character an `UndefinedConversionError`'s message names, in
/// the encoding the hop that refused it read it in: `U+XXXX` is a
/// character of UTF-8; a hop that does not read UTF-8 quotes the
/// character's bytes instead (`"\x8F\xAB\xB1" to stateless-ISO-2022-JP
/// in conversion from …`), and the character is those bytes in the
/// encoding the hop reads (#2668).
fn error_char_of(msg: &str) -> Option<(Vec<u8>, crate::value::Encoding)> {
    if let Some(rest) = msg.strip_prefix("U+") {
        let hex_end = rest
            .find(|c: char| !c.is_ascii_hexdigit())
            .unwrap_or(rest.len());
        let c = char::from_u32(u32::from_str_radix(&rest[..hex_end], 16).ok()?)?;
        return Some((c.to_string().into_bytes(), crate::value::Encoding::UTF8));
    }
    let bytes = unquote_error_bytes(msg)?;
    let enc = parse_enc_err_pair(msg)
        .and_then(|(src, _)| crate::value::Encoding::try_from_str(&src).ok())
        .unwrap_or(crate::value::Encoding::Ascii8);
    Some((bytes, enc))
}

///
/// ### String#encoding
///
/// - encoding -> Encoding
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/encoding.html]
#[monoruby_builtin]
pub(super) fn str_encoding(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let enc = self_.as_rstring_inner().encoding();
    // The `Encoding::<NAME>` object for `enc` is the same every time;
    // resolve it through the constant table once and answer from the
    // memo after that (a call used to intern the constant's name and
    // walk two constant lookups).
    if let Some(obj) = globals.cached_encoding_object(enc) {
        return Ok(obj);
    }
    let enc_class = vm
        .get_constant_checked(globals, OBJECT_CLASS, IdentId::ENCODING)?
        .expect_class(globals)?
        .id();
    let const_name = encoding_constant_name(enc);
    let res = vm.get_constant_checked(globals, enc_class, IdentId::get_id(const_name))?;
    globals.cache_encoding_object(enc, res);
    Ok(res)
}

/// Map an `Encoding` to the corresponding `Encoding::<NAME>` Ruby
/// constant name registered by `init_encoding`.
pub(crate) fn encoding_constant_name(enc: Encoding) -> &'static str {
    match enc {
        Encoding::Ascii8 => "ASCII_8BIT",
        Encoding::Utf8(i) => crate::value::utf8_const_name(i),
        Encoding::UsAscii => "US_ASCII",
        Encoding::Utf16Le => "UTF_16LE",
        Encoding::Utf16Be => "UTF_16BE",
        Encoding::Utf32Le => "UTF_32LE",
        Encoding::Utf32Be => "UTF_32BE",
        Encoding::Iso8859(1) => "ISO_8859_1",
        Encoding::Iso8859(2) => "ISO_8859_2",
        Encoding::Iso8859(3) => "ISO_8859_3",
        Encoding::Iso8859(4) => "ISO_8859_4",
        Encoding::Iso8859(5) => "ISO_8859_5",
        Encoding::Iso8859(6) => "ISO_8859_6",
        Encoding::Iso8859(7) => "ISO_8859_7",
        Encoding::Iso8859(8) => "ISO_8859_8",
        Encoding::Iso8859(9) => "ISO_8859_9",
        Encoding::Iso8859(10) => "ISO_8859_10",
        Encoding::Iso8859(11) => "ISO_8859_11",
        Encoding::Iso8859(13) => "ISO_8859_13",
        Encoding::Iso8859(14) => "ISO_8859_14",
        Encoding::Iso8859(15) => "ISO_8859_15",
        Encoding::Iso8859(16) => "ISO_8859_16",
        Encoding::Iso8859(_) => "ISO_8859_1",
        Encoding::EucJp(i) => crate::value::euc_jp_const_name(i),
        Encoding::Sjis(i) => crate::value::sjis_const_name(i),
        Encoding::Iso2022Jp => "ISO_2022_JP",
        // Name-preserving byte encodings: map the canonical display
        // name back to its registered `Encoding::<CONST>` identifier.
        Encoding::Other(i) => match i {
            0 => "UTF_7",
            1 => "CP50220",
            2 => "CP50221",
            3 => "UTF_16",
            4 => "UTF_32",
            5 => "EBCDIC_CP_US",
            6 => "ISO_2022_JP_2",
            7 => "ISO_2022_JP_KDDI",
            // Every index in `OTHER_ENC_NAMES` needs an arm above: the
            // fallback renders the encoding as ASCII-8BIT, which is
            // how an addition to that table goes wrong quietly.
            _ => "ASCII_8BIT",
        },
        Encoding::NamedByte(i) => crate::value::named_byte_const_name(i),
    }
}

///
/// ### String#b
///
/// - b -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/b.html]
#[monoruby_builtin]
pub(super) fn b(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let mut res = lfp.self_val().dup();
    res.as_rstring_inner_mut().set_encoding(Encoding::Ascii8);
    Ok(res)
}

///
/// ### String#force_encoding
///
/// - force_encoding(encoding) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/force_encoding.html]
#[monoruby_builtin]
pub(super) fn force_encoding(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    lfp.self_val().ensure_string_mutable(vm, globals)?;
    let enc = value_to_encoding(vm, globals, lfp.arg(0))?;
    lfp.self_val().as_rstring_inner_mut().set_encoding(enc);
    Ok(lfp.self_val())
}

/// The four names that do not name a fixed encoding: `"internal"`,
/// `"external"`, `"locale"` and `"filesystem"` resolve against the
/// running interpreter's defaults. `"internal"` with no default
/// internal encoding set is BINARY (CRuby's `rb_to_encoding` falls
/// back to ASCII-8BIT there, unlike `Encoding.find`, which answers
/// nil). Returns `None` for every other name.
fn special_encoding_name(globals: &mut Globals, name: &str) -> Option<Encoding> {
    match dynamic_alias_object(globals, name) {
        Some(value) => globals.encoding_of_object(value).or(Some(Encoding::UTF8)),
        // The one place the four are not resolved alike: an unset
        // `"internal"` names no encoding, and `rb_to_encoding` answers
        // BINARY for it where `Encoding.find` answers nil and the
        // converters call the name unknown.
        None if name.eq_ignore_ascii_case("internal") => Some(Encoding::Ascii8),
        None => None,
    }
}

/// Resolve an encoding operand — an `Encoding` object, a String name, or
/// anything `#to_str`-coercible — to a monoruby `Encoding` (the argument
/// convention shared by `String#force_encoding` and
/// `String.new(encoding:)`).
pub(super) fn value_to_encoding(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Value,
) -> Result<Encoding> {
    // An `Encoding::<NAME>` constant object is by far the most common
    // operand (`force_encoding(Encoding::UTF_8)`): one table read, no
    // name is read or parsed.
    if let Some(enc) = globals.encoding_of_object(arg0) {
        return Ok(enc);
    }
    let name = encoding_name_arg(vm, globals, arg0)?;
    let name = name.to_str()?;
    if let Some(enc) = special_encoding_name(globals, &name) {
        return Ok(enc);
    }
    // `try_from_str` folds separators and case, so it is the name's
    // presence in `Encoding.name_list` that decides whether the
    // name is one at all ("utf8" is not).
    match known_encoding_name(globals, &name) {
        Some(canonical) => Encoding::try_from_str(&canonical),
        None => Err(unknown_encoding_name(vm, globals, arg0)?),
    }
}

/// The encoding name `arg` holds: a String by `to_str`, of an
/// ASCII-compatible encoding (`str_find_encindex_0` rejects a UTF-16 one
/// before it is read as a C string) and without a NUL.
pub(super) fn encoding_name_arg(
    vm: &mut Executor,
    globals: &mut Globals,
    arg: Value,
) -> Result<RString> {
    let name = arg.coerce_to_rstring(vm, globals)?;
    if !name.encoding().is_ascii_compatible() {
        return Err(MonorubyErr::argumenterr(
            "invalid encoding name (non ASCII)",
        ));
    }
    if name.as_bytes().contains(&0) {
        return Err(MonorubyErr::argumenterr("invalid encoding name (NUL byte)"));
    }
    Ok(name)
}

/// The error for a name that is no encoding's, which shows the argument
/// as it was given (`rb_to_encoding`: its `to_s`, not what `to_str`
/// answered).
pub(super) fn unknown_encoding_name(
    vm: &mut Executor,
    globals: &mut Globals,
    arg: Value,
) -> Result<MonorubyErr> {
    let shown = vm.obj_as_string(globals, arg)?;
    Ok(MonorubyErr::argumenterr(format!(
        "unknown encoding name - {}",
        shown.as_rstring_inner().to_str()?
    )))
}

///
/// ### String#valid_encoding?
///
/// - valid_encoding? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/valid_encoding=3f.html]
#[monoruby_builtin]
pub(super) fn valid_encoding(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(Value::bool(lfp.self_val().as_rstring_inner().valid()))
}

///
/// ### String#ascii_only?
///
/// - ascii_only? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/String/i/ascii_only=3f.html]
#[monoruby_builtin]
pub(super) fn ascii_only(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    Ok(Value::bool(str_ascii_only(self_.as_rstring_inner())))
}

/// `String#ascii_only?` of `inner`.
pub(super) fn str_ascii_only(inner: &RStringInner) -> bool {
    // Use the cr-cached `is_ascii_only`, not the slice's `is_ascii`,
    // so that repeated calls on a long-but-already-classified string
    // are O(1) instead of O(n) per call.
    //
    // A string in an encoding that is not ASCII-compatible is never
    // ascii_only?, whatever its bytes say — an empty UTF-16 string
    // answers `false`, because `\0` there is not the ASCII NUL
    // (CRuby's `rb_enc_str_asciionly_p` asks the encoding first).
    inner.encoding().is_ascii_compatible() && inner.is_ascii_only()
}

// -------------------------------------------------------
// Encoding class methods
// -------------------------------------------------------

///
/// ### Encoding.default_external
/// - default_external -> Encoding
///
/// [https://docs.ruby-lang.org/ja/latest/method/Encoding/s/default_external.html]
#[monoruby_builtin]
fn enc_default_external(
    _vm: &mut Executor,
    globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    if let Some(v) = globals.get_gvar(IdentId::GVAR_DEFAULT_EXTERNAL) {
        if !v.is_nil() {
            return Ok(v);
        }
    }
    let enc_class = encoding_class(globals);
    let utf8 = globals
        .store
        .get_constant_noautoload(enc_class, IdentId::UTF_8)
        .unwrap_or(Value::nil());
    Ok(utf8)
}

///
/// The `Encoding` object an `Encoding.default_external=` /
/// `default_internal=` argument names.
///
/// An `Encoding` is taken as it is; anything else must be a String or
/// convertible to one with `#to_str`, and is then resolved through
/// `Encoding.find`. No `#to_str`, or one that answers a non-String, is
/// the `TypeError` CRuby raises — the previous code stored any such
/// object verbatim, so `Encoding.default_internal` could answer
/// something that is not an encoding at all.
///
fn resolve_default_encoding_arg(
    vm: &mut Executor,
    globals: &mut Globals,
    enc_class: Value,
    val: Value,
) -> Result<Value> {
    enc_class.expect_class_or_module(&globals.store)?;
    if is_encoding_object(globals, val) {
        return Ok(val);
    }
    let name = if val.is_str().is_some() {
        val
    } else {
        let converted = match crate::coerce::check_funcall(vm, globals, val, IdentId::TO_STR)? {
            Some(converted) => converted,
            None => {
                return Err(MonorubyErr::no_implicit_conversion(
                    &globals.store,
                    val,
                    STRING_CLASS,
                ));
            }
        };
        if converted.is_str().is_none() {
            // A `#to_str` that ran and answered the wrong type is
            // CRuby's "can't convert X to String (X#to_str gives Y)",
            // not the "no implicit conversion" of a missing one.
            return Err(MonorubyErr::cant_convert_error(
                &globals.store,
                val,
                converted,
                "String",
                IdentId::TO_STR,
            ));
        }
        converted
    };
    let find_id = IdentId::get_id("find");
    vm.invoke_method_inner(globals, find_id, enc_class, &[name], None, None)
}

///
/// ### Encoding.default_external=
/// - default_external = enc -> enc
///
/// [https://docs.ruby-lang.org/ja/latest/method/Encoding/s/default_external=3d.html]
#[monoruby_builtin]
fn enc_set_default_external(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    val: Value,
) -> Result<Value> {
    if val.is_nil() {
        return Err(MonorubyErr::argumenterr("default external can not be nil"));
    }
    let enc_val = resolve_default_encoding_arg(vm, globals, lfp.self_val(), val)?;
    globals.set_gvar(IdentId::GVAR_DEFAULT_EXTERNAL, enc_val);
    refresh_inspect_escape(globals);
    Ok(enc_val)
}

/// The encoding `#inspect` renders into, when that is not UTF-8.
///
/// CRuby escapes every character its *result encoding* cannot show and
/// tags the rendering with that encoding — `rb_str_inspect`'s `resenc`,
/// which is `Encoding.default_internal` when one is set and
/// `default_external` otherwise, with US-ASCII standing in for an
/// encoding that is not ASCII-compatible. monoruby's strings are UTF-8,
/// so that comes down to: escape unless the result encoding is UTF-8,
/// which with the locale-derived default is the difference between
/// `p "い"` under a `C` locale and under a UTF-8 one.
/// The encoding an `#inspect` answer will be read in: what
/// `Encoding.default_internal` or `.default_external` says, UTF-8 when
/// neither does. CRuby's `rb_reg_desc` compares a pattern against it
/// to decide what to escape (#1516).
pub(crate) fn inspect_result_encoding(globals: &mut Globals) -> Encoding {
    inspect_escape_encoding(globals).unwrap_or(Encoding::UTF8)
}

fn inspect_escape_encoding(globals: &mut Globals) -> Option<Encoding> {
    let resenc = globals
        .get_gvar(IdentId::GVAR_DEFAULT_INTERNAL)
        .filter(|v| !v.is_nil())
        .or_else(|| {
            globals
                .get_gvar(IdentId::GVAR_DEFAULT_EXTERNAL)
                .filter(|v| !v.is_nil())
        })?;
    let enc = globals.encoding_of_object(resenc)?;
    match enc {
        Encoding::Utf8(_) => None,
        e if !e.is_ascii_compatible() => Some(Encoding::UsAscii),
        e => Some(e),
    }
}

/// [`inspect_result`] for a rendering CRuby builds with `rb_sprintf`
/// instead of a string buffer of its own: the `#<…>` form an object
/// falls back on when it has nothing better to say about itself.
/// `rb_sprintf` starts its buffer with *no* encoding, so a result that
/// came out all-ASCII is tagged ASCII-8BIT rather than the result
/// encoding, and one carrying a non-ASCII name or message keeps that
/// text's own encoding (#1494).
///
/// The escaping is still `inspect_result`'s: CRuby escapes the values
/// such a rendering embeds, through `rb_inspect`, and monoruby escapes
/// the rendering as a whole, which for an embedded value comes to the
/// same text.
pub(crate) fn sprintf_result(globals: &mut Globals, s: String) -> Value {
    let text = if globals.store.inspect_escape() && !s.is_ascii() {
        crate::value::escape_nonascii_to_u(&s)
    } else {
        s
    };
    Value::string_sprintf(text)
}

/// `rb_inspect`: `obj.inspect`, as `rb_obj_as_string` turns its answer
/// into a String, and escaped by [`str_escape`] when the result
/// encoding — `default_internal`, else `default_external` — cannot show
/// it: when that encoding is ASCII-incompatible and the text is not
/// ASCII, or when the text is in another encoding and is not ASCII.
/// Otherwise the very string `#inspect` answered comes back, encoding
/// and all (so a UTF-8 answer passes untouched under a UTF-8 locale,
/// broken bytes included).
///
/// Unlike [`inspect_embedded`], this dispatches `#inspect`, so a
/// user-defined one is what gets embedded.
pub(crate) fn rb_inspect(vm: &mut Executor, globals: &mut Globals, obj: Value) -> Result<Value> {
    let res = inspect_as_string(vm, globals, obj)?;
    // ASCII text shows in every result encoding: the common answer
    // does not have to look that encoding up.
    if is_ascii_text(res.as_rstring_inner()) {
        return Ok(res);
    }
    let resenc = inspect_resenc(globals);
    Ok(escape_for_resenc(res, resenc))
}

/// `rb_inspect`'s result encoding, as [`rb_inspect_in`] takes it:
/// `default_internal`, else `default_external`, UTF-8 when neither is
/// set. A container looks it up once rather than once per element.
pub(crate) fn inspect_resenc(globals: &mut Globals) -> Encoding {
    default_internal_or_external(globals).unwrap_or(Encoding::UTF8)
}

/// [`rb_inspect`] against a result encoding the caller has already
/// looked up ([`inspect_resenc`]).
pub(crate) fn rb_inspect_in(
    vm: &mut Executor,
    globals: &mut Globals,
    obj: Value,
    resenc: Encoding,
) -> Result<Value> {
    let res = inspect_as_string(vm, globals, obj)?;
    Ok(escape_for_resenc(res, resenc))
}

/// [`rb_inspect_in`] for an element of an Array or a Hash that the
/// builtin `inspect` is rendering.
///
/// A nested Array / Hash whose `inspect` is still the builtin is
/// rendered from here (see [`Walker`]): one Rust call per nesting level,
/// which is why this is inlined into the walk.
#[inline(always)]
pub(crate) fn rb_inspect_deep(
    vm: &mut Executor,
    globals: &mut Globals,
    obj: Value,
    resenc: Encoding,
) -> Result<Value> {
    if let Some(rv) = obj.try_rvalue() {
        let walker = match rv.ty() {
            ObjTy::ARRAY => Some(Walker::ArrayInspect),
            ObjTy::HASH => Some(Walker::HashInspect),
            _ => None,
        };
        if let Some(walker) = walker
            && globals
                .store
                .is_walker(rv.class(), IdentId::INSPECT, walker)
        {
            crate::machine_stack::check()?;
            // A nested Array / Hash is reachable only through what holds
            // it, which an element's `inspect` may change: it is held
            // while it is rendered.
            let held = vm.temp_len();
            vm.temp_push(obj);
            let res = if walker == Walker::ArrayInspect {
                crate::builtins::array::inspect_array(vm, globals, obj)
            } else {
                crate::builtins::hash::inspect_hash(vm, globals, obj)
            };
            vm.temp_clear(held);
            return match res {
                Ok(res) => Ok(escape_for_resenc(res, resenc)),
                Err(mut err) => {
                    globals.store.trace_walker_frame(&mut err, walker, obj);
                    Err(err)
                }
            };
        }
    }
    inspect_by_call(vm, globals, obj, resenc)
}

/// The call of [`rb_inspect_deep`], out of line: its frame is gone before
/// the walk goes on.
#[inline(never)]
fn inspect_by_call(
    vm: &mut Executor,
    globals: &mut Globals,
    obj: Value,
    resenc: Encoding,
) -> Result<Value> {
    rb_inspect_in(vm, globals, obj, resenc)
}

/// `obj.inspect`, as `rb_obj_as_string` turns its answer into a String.
fn inspect_as_string(vm: &mut Executor, globals: &mut Globals, obj: Value) -> Result<Value> {
    let res = vm.invoke_method_inner(globals, IdentId::INSPECT, obj, &[], None, None)?;
    if res.is_rstring_inner().is_some() {
        Ok(res)
    } else {
        rb_obj_as_string(vm, globals, res)
    }
}

/// The code range is cached on the piece, so the container appending
/// it does not scan it again.
fn is_ascii_text(inner: &RStringInner) -> bool {
    inner.encoding().is_ascii_compatible() && inner.is_ascii_only()
}

/// The String `res` that `#inspect` answered, escaped when `resenc`
/// cannot show it.
#[inline(never)]
fn escape_for_resenc(res: Value, resenc: Encoding) -> Value {
    let inner = res.as_rstring_inner();
    let enc = inner.encoding();
    let escape = !is_ascii_text(inner) && (!resenc.is_ascii_compatible() || enc != resenc);
    if !escape {
        return res;
    }
    Value::string_from_inner(RStringInner::from_encoding(
        str_escape(inner).as_bytes(),
        Encoding::UsAscii,
    ))
}

/// `rb_str_inspect`: what `String#inspect` answers for `s`, without
/// dispatching the method — CRuby's own renderings that embed a string
/// (`match_inspect`'s captures) call the C function, so a redefined
/// `String#inspect` does not show in them.
pub(crate) fn str_inspect(globals: &mut Globals, s: &RStringInner) -> Value {
    // A String of the result encoding's own multibyte encoding keeps
    // its printable characters as they are — bytes, not UTF-8 text.
    if globals.store.inspect_escape()
        && crate::value::rvalue::may_be_native_mbc(globals.store.inspect_escape_encoding())
        && let Some(body) = s.inspect_in(globals.store.inspect_escape_encoding())
    {
        let mut out = Vec::with_capacity(body.len() + 2);
        out.push(b'"');
        out.extend(body);
        out.push(b'"');
        return Value::string_from_inner(RStringInner::from_encoding(&out, s.encoding()));
    }
    // Printable ASCII with nothing to escape, in an encoding where a
    // byte below 0x80 is that character: the quoted bytes are the
    // answer, in the result encoding.
    let bytes = s.as_bytes();
    if matches!(
        s.encoding(),
        Encoding::Utf8(_) | Encoding::UsAscii | Encoding::Ascii8
    ) && bytes
        .iter()
        .all(|&b| (0x20..0x7f).contains(&b) && !matches!(b, b'"' | b'\\' | b'#'))
    {
        let mut out = smallvec::SmallVec::<[u8; 32]>::with_capacity(bytes.len() + 2);
        out.push(b'"');
        out.extend_from_slice(bytes);
        out.push(b'"');
        let enc = if globals.store.inspect_escape() {
            globals.store.inspect_escape_encoding()
        } else {
            Encoding::UTF8
        };
        return Value::string_from_inner(RStringInner::from_ascii_bytes(out, enc));
    }
    let text = crate::value::inspect_string(s, globals.store.inspect_escape());
    inspect_result(globals, text)
}

/// `rb_obj_as_string`: a String as it is, anything else through its
/// `#to_s` — and, when that is no String either, `rb_any_to_s`'s
/// `#<Class:0x…>`.
pub(crate) fn rb_obj_as_string(
    vm: &mut Executor,
    globals: &mut Globals,
    v: Value,
) -> Result<Value> {
    vm.obj_as_string(globals, v)
}

/// A rendering built the way CRuby's container `#inspect`s build theirs
/// (`inspect_ary`, `inspect_hash`, `inspect_range`), so that it ends up
/// in the encoding CRuby's does: the buffer starts out ASCII-8BIT
/// (`rb_str_buf_new2`), takes the encoding of the first piece
/// (`rb_enc_copy`), and every piece is then appended under
/// `rb_str_buf_append`'s negotiation — an all-ASCII piece leaves the
/// encoding alone, a non-ASCII one takes over an all-ASCII buffer. So
/// `[1, "a"].inspect` is US-ASCII (`1.inspect` is) and `["a", 1].inspect`
/// follows `"a".inspect`, which is in `default_external` (#1841).
///
/// The separators are ASCII and appended as bytes (`rb_str_buf_cat2`),
/// which never changes the encoding.
pub(crate) struct InspectBuf(crate::value::rvalue::EncBuf);

impl InspectBuf {
    /// `rb_str_buf_new2(open)`.
    pub(crate) fn new(open: &str) -> Self {
        let mut buf = crate::value::rvalue::EncBuf::with_capacity(Encoding::Ascii8, 32);
        buf.push_ascii(open.as_bytes());
        Self(buf)
    }

    /// `rb_str_dup(piece)`: a buffer that starts as a copy of `piece`.
    pub(crate) fn from_piece(store: &Store, piece: &RStringInner) -> Result<Self> {
        let mut buf = crate::value::rvalue::EncBuf::new(piece.encoding());
        buf.append_inner(store, piece)?;
        Ok(Self(buf))
    }

    /// `rb_str_buf_cat2`: ASCII bytes, the encoding untouched.
    pub(crate) fn cat(&mut self, s: &str) {
        self.0.push_ascii(s.as_bytes());
    }

    /// `rb_str_buf_cat`: bytes copied as they are — a regexp group name
    /// in its pattern's encoding — the encoding untouched.
    pub(crate) fn cat_bytes(&mut self, s: &[u8]) {
        self.0.push_bytes(s);
    }

    /// `rb_enc_copy(buf, piece)`.
    pub(crate) fn copy_encoding(&mut self, piece: &RStringInner) {
        self.0.set_encoding(piece.encoding());
    }

    /// `rb_str_buf_append`: raises `Encoding::CompatibilityError` for two
    /// non-ASCII pieces in different encodings, as CRuby does.
    pub(crate) fn append(&mut self, store: &Store, piece: &RStringInner) -> Result<()> {
        self.0.append_inner(store, piece)
    }

    /// [`append`](Self::append) of a rendering monoruby made as a Rust
    /// `String` (always UTF-8), such as a Hash's symbol label.
    pub(crate) fn append_str(&mut self, store: &Store, s: &str) -> Result<()> {
        self.0.append(store, s.as_bytes(), Encoding::UTF8, false)
    }

    /// [`append`](Self::append) of the String *piece* an element's
    /// `inspect` answered, out of line (for a walk that is one level of
    /// a native recursion).
    #[inline(never)]
    pub(crate) fn append_deep(&mut self, store: &Store, piece: Value) -> Result<()> {
        self.append(store, piece.as_rstring_inner())
    }

    /// [`append_deep`](Self::append_deep) of the rendering that starts
    /// an entry: after *sep*, or as the *first*, whose encoding the
    /// buffer takes.
    #[inline(never)]
    pub(crate) fn append_piece(
        &mut self,
        store: &Store,
        piece: Value,
        first: bool,
        sep: &str,
    ) -> Result<()> {
        let piece = piece.as_rstring_inner();
        if first {
            self.copy_encoding(piece);
        } else {
            self.cat(sep);
        }
        self.append(store, piece)
    }

    pub(crate) fn into_value(self) -> Value {
        Value::string_from_inner(self.0.finish())
    }
}

/// `default_internal`, else `default_external`: the encoding
/// `rb_inspect` measures a rendering against.
fn default_internal_or_external(globals: &mut Globals) -> Option<Encoding> {
    let resenc = globals
        .get_gvar(IdentId::GVAR_DEFAULT_INTERNAL)
        .filter(|v| !v.is_nil())
        .or_else(|| {
            globals
                .get_gvar(IdentId::GVAR_DEFAULT_EXTERNAL)
                .filter(|v| !v.is_nil())
        })?;
    globals.encoding_of_object(resenc)
}

/// `rb_str_escape`: `s` as ASCII text. A character that is printable
/// ASCII in an ASCII-compatible encoding stays; `\n`, `\t` and the
/// other C escapes are spelled so, and DEL is `\c?`; any other
/// character is `\uXXXX` /
/// `\u{XXXXX}` in a Unicode encoding (printable ASCII staying itself
/// there too) and `\xXX` / `\x{XXXX}` elsewhere; and a byte that
/// starts no character is `\xXX`. Unlike `String#inspect` it adds no
/// quotes and leaves `"`, `\` and `#` alone.
pub(crate) fn str_escape(s: &RStringInner) -> String {
    use crate::value::Encoding as E;
    let enc = s.encoding();
    let bytes = s.as_bytes();
    let unicode = matches!(
        enc,
        E::Utf8(_) | E::Utf16Le | E::Utf16Be | E::Utf32Le | E::Utf32Be
    ) || enc == E::NamedByte(crate::value::CESU_8);
    let asciicompat = enc.is_ascii_compatible();
    let printable = |c: u32| (0x20..0x7f).contains(&c);
    let mut out = String::new();
    let mut p = 0;
    while p < bytes.len() {
        let n = match crate::value::precise_mbclen(enc, bytes, p) {
            PreciseLen::Char(n) => n,
            _ => {
                out.push_str(&format!("\\x{:02X}", bytes[p]));
                p += 1;
                continue;
            }
        };
        let Some(c) = crate::value::enc_codepoint(enc, &bytes[p..p + n]) else {
            for b in &bytes[p..p + n] {
                out.push_str(&format!("\\x{:02X}", b));
            }
            p += n;
            continue;
        };
        p += n;
        let named = match c {
            0x0a => Some('n'),
            0x0d => Some('r'),
            0x09 => Some('t'),
            0x0c => Some('f'),
            0x0b => Some('v'),
            0x08 => Some('b'),
            0x07 => Some('a'),
            0x1b => Some('e'),
            _ => None,
        };
        if let Some(cc) = named {
            out.push('\\');
            out.push(cc);
        } else if c == 0x7f {
            out.push_str("\\c?");
        } else if asciicompat && printable(c) {
            out.push(c as u8 as char);
        } else if unicode {
            if c < 0x7f && printable(c) {
                out.push(c as u8 as char);
            } else if c < 0x10000 {
                out.push_str(&format!("\\u{:04X}", c));
            } else {
                out.push_str(&format!("\\u{{{:X}}}", c));
            }
        } else if c < 0x100 {
            out.push_str(&format!("\\x{:02X}", c));
        } else {
            out.push_str(&format!("\\x{{{:X}}}", c));
        }
    }
    out
}

/// [`inspect_result`] where only a `#<…>` rendering is one of
/// `rb_sprintf`'s: the generic `#inspect`, which sees every kind of
/// object and so meets both kinds of rendering.
pub(crate) fn inspect_or_sprintf_result(globals: &mut Globals, s: String) -> Value {
    if s.starts_with("#<") {
        sprintf_result(globals, s)
    } else {
        inspect_result(globals, s)
    }
}

/// Wrap an `#inspect` rendering in the string CRuby would hand back:
/// escaped to `\uXXXX` and tagged with the result encoding when that
/// cannot show non-ASCII ([`inspect_escape_encoding`]), the UTF-8 text
/// itself otherwise.
pub(crate) fn inspect_result(globals: &mut Globals, s: String) -> Value {
    if globals.store.inspect_escape() {
        // Tagged with the result encoding even when the rendering came
        // out ASCII anyway: CRuby associates `resenc` with what
        // `rb_str_inspect` built, so `"abc".inspect.encoding` is
        // US-ASCII under a `C` locale, EUC-JP under `-E EUC-JP`, and
        // UTF-8 under a UTF-8 locale.
        Value::string_from_inner(RStringInner::from_encoding(
            crate::value::escape_nonascii_to_u(&s).as_bytes(),
            globals.store.inspect_escape_encoding(),
        ))
    } else {
        Value::string(s)
    }
}

///
/// ### Encoding.default_internal
/// - default_internal -> Encoding | nil
///
/// Returns the current default-internal encoding (set via
/// `Encoding.default_internal=`), or `nil` if unset.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Encoding/s/default_internal.html]
#[monoruby_builtin]
fn enc_default_internal(
    _vm: &mut Executor,
    globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(globals
        .get_gvar(IdentId::GVAR_DEFAULT_INTERNAL)
        .unwrap_or(Value::nil()))
}

/// The allocator for `Encoding::Converter` and its subclasses.
///
/// `Converter.new` builds the payload from a resolved pair, so this
/// only ever runs for a bare `.allocate`. The pair it hands back is
/// the one every reader fell back to while the state lived in
/// instance variables.
extern "C" fn converter_alloc(class_id: ClassId, _globals: &mut Globals) -> Value {
    Value::new_converter(
        class_id,
        ConverterInner::new(
            crate::value::Encoding::Ascii8,
            crate::value::Encoding::Ascii8,
        ),
    )
}

/// Build the `TranscodeOpts` for a Converter instance from its
/// stored replacement string + conversion flags. Shared by
/// `#convert` and `#primitive_convert` so both honour
/// `invalid:`/`undef: :replace` and a user-set `#replacement=`.
fn converter_transcode_opts(store: &Store, conv: &mut ConverterInner) -> TranscodeOpts {
    let mut opts = TranscodeOpts::default();
    if let Some((bytes, enc)) = conv.replacement()
        // Stored as the destination spells it (#1583); the pipeline
        // wants it as characters, and reads it back the same way it
        // reads the option.
        && let Some(s) = replacement_text_bytes(bytes, enc, store)
    {
        opts.replace = Some(s);
    }
    opts.invalid_replace = conv.invalid_replace();
    opts.undef_replace = conv.undef_replace();
    // The decorators are not options of the conversion: they run over
    // what it wrote (`decorator::decorated_stream`).
    opts
}

/// Read a conversion option Hash the way CRuby's `econv_opts` does, and
/// answer the `ECONV_*` bits it asks for — or the `ArgumentError` it
/// raises for a value it does not know. `String#encode`,
/// `Encoding::Converter.new` and `.search_convpath` all read it before
/// they look at either encoding, so a bad option is reported ahead of
/// a bad name.
///
/// `newline:` names one decorator and overrides the `*_newline:`
/// flags; without it, each of those flags that is true adds its
/// decorator. More than one of them is not refused here —
/// [`econv_conflict`] refuses it when a converter is opened, as
/// `rb_econv_open` does.
fn econv_opts(hash: Option<crate::value::Hashmap>) -> Result<i64> {
    let Some(hash) = hash else {
        return Ok(0);
    };
    econv_flags(&EconvKeys::read(&hash))
}

/// The conversion options of an options Hash, read in one walk of it.
///
/// `String#encode` asks for every one of them, some more than once
/// (the flags, the replacement, the xml decorator, the fallback), and
/// asking the Hash each time was a walk of it and a lookup of the name
/// in the identifier table per question: 23 of them for one
/// `encode(enc, invalid: :replace)` (#2672).
struct EconvKeys([Option<Value>; ECONV_KEY_NAMES.len()]);

/// An option `EconvKeys` holds; the discriminant indexes
/// [`ECONV_KEY_NAMES`].
#[derive(Clone, Copy)]
enum EconvKey {
    Invalid,
    Undef,
    Replace,
    Xml,
    Newline,
    UniversalNewline,
    CrlfNewline,
    CrNewline,
    LfNewline,
    Fallback,
}

const ECONV_KEY_NAMES: [&str; 10] = [
    "invalid",
    "undef",
    "replace",
    "xml",
    "newline",
    "universal_newline",
    "crlf_newline",
    "cr_newline",
    "lf_newline",
    "fallback",
];

/// The Symbols of [`ECONV_KEY_NAMES`], interned once.
static ECONV_KEY_IDS: std::sync::LazyLock<[IdentId; ECONV_KEY_NAMES.len()]> =
    std::sync::LazyLock::new(|| ECONV_KEY_NAMES.map(IdentId::get_id));

impl EconvKeys {
    /// As `find_hash_value_for_symbol` for every name at once: the
    /// key that is a name's Symbol is that option's, and a String
    /// that spells one is not (#2669). CRuby asks with `rb_hash_aref`,
    /// so the Hash's default value answers for an option that is not
    /// there (#2682); a default proc is not called here.
    fn read(hash: &crate::value::Hashmap) -> Self {
        let ids = &*ECONV_KEY_IDS;
        let mut out = [hash.default_value(); ECONV_KEY_NAMES.len()];
        for (k, v) in hash.iter() {
            if let Some(sym) = k.try_symbol()
                && let Some(i) = ids.iter().position(|id| *id == sym)
            {
                out[i] = Some(v);
            }
        }
        Self(out)
    }

    /// The options of `String#encode`'s arguments, when a Hash was
    /// among them.
    fn of(opts_val: Option<Value>) -> Option<Self> {
        Some(Self::read(&opts_val?.try_hash_ty()?))
    }

    #[inline]
    fn get(&self, key: EconvKey) -> Option<Value> {
        self.0[key as usize]
    }

    /// The `fallback:` option, when it is not nil.
    fn fallback(&self) -> Option<Value> {
        self.get(EconvKey::Fallback).filter(|v| !v.is_nil())
    }
}

/// `v` is the Symbol `:replace`.
fn is_replace_sym(v: Value) -> bool {
    v.try_symbol() == Some(ECONV_KEY_IDS[EconvKey::Replace as usize])
}

/// `econv_opts` for options read already.
fn econv_flags(keys: &EconvKeys) -> Result<i64> {
    let get = |key: EconvKey| keys.get(key).filter(|v| !v.is_nil());
    let is_sym = |v: Value, name: &str| v.try_symbol().is_some_and(|s| s.get_name() == name);
    // `unexpected value for xml option: foo` names a Symbol it does
    // not know, and names nothing for any other value.
    let unexpected = |option: &str, v: Value| match v.try_symbol() {
        Some(sym) => MonorubyErr::argumenterr(format!(
            "unexpected value for {option} option: {}",
            sym.get_name()
        )),
        None => MonorubyErr::argumenterr(format!("unexpected value for {option} option")),
    };
    let mut flags = 0;
    if let Some(v) = get(EconvKey::Invalid) {
        if !is_replace_sym(v) {
            return Err(MonorubyErr::argumenterr(
                "unknown value for invalid character option",
            ));
        }
        flags |= ECONV_INVALID_REPLACE;
    }
    if let Some(v) = get(EconvKey::Undef) {
        if !is_replace_sym(v) {
            return Err(MonorubyErr::argumenterr(
                "unknown value for undefined character option",
            ));
        }
        flags |= ECONV_UNDEF_REPLACE;
    }
    if get(EconvKey::Replace).is_some() && flags & ECONV_INVALID_REPLACE == 0 {
        flags |= ECONV_UNDEF_REPLACE;
    }
    if let Some(v) = get(EconvKey::Xml) {
        if is_sym(v, "text") {
            flags |= ECONV_XML_TEXT;
        } else if is_sym(v, "attr") {
            flags |= ECONV_XML_ATTR_CONTENT | ECONV_XML_ATTR_QUOTE;
        } else {
            return Err(unexpected("xml", v));
        }
    }
    if let Some(v) = get(EconvKey::Newline) {
        flags |= [
            ("universal", ECONV_UNIVERSAL_NEWLINE),
            ("crlf", ECONV_CRLF_NEWLINE),
            ("cr", ECONV_CR_NEWLINE),
            ("lf", ECONV_LF_NEWLINE),
        ]
        .into_iter()
        .find(|(name, _)| is_sym(v, name))
        .map(|(_, bit)| bit)
        .ok_or_else(|| unexpected("newline", v))?;
    } else {
        for (key, bit) in [
            (EconvKey::UniversalNewline, ECONV_UNIVERSAL_NEWLINE),
            (EconvKey::CrlfNewline, ECONV_CRLF_NEWLINE),
            (EconvKey::CrNewline, ECONV_CR_NEWLINE),
            (EconvKey::LfNewline, ECONV_LF_NEWLINE),
        ] {
            if keys.get(key).is_some_and(|v| v.as_bool()) {
                flags |= bit;
            }
        }
    }
    Ok(flags)
}

/// Look up the `Encoding::<NAME>` constant whose `_ENCODING` ivar
/// holds `enc.name()`. Used by accessor methods that return an
/// `Encoding` object.
fn encoding_value(globals: &Globals, enc: crate::value::Encoding) -> Value {
    let enc_class = encoding_class(globals);
    let const_name = encoding_constant_name(enc);
    globals
        .store
        .get_constant_noautoload(enc_class, IdentId::get_id(const_name))
        .unwrap_or(Value::nil())
}

/// The encoding a chunk of this converter's source is to be read as.
///
/// The dummy `UTF-16` / `UTF-32` carry their BOM in the first chunk
/// only. That chunk stays the dummy — `stream_convert` reads the BOM
/// off it and converts the rest — and the byte order it named is
/// remembered here, so every chunk after it is read as the concrete
/// encoding (#1576). Any other source is already settled and answers
/// itself.
fn converter_resolve_src_bom(
    conv: &mut ConverterInner,
    src_enc: crate::value::Encoding,
    input: &[u8],
) -> crate::value::Encoding {
    if dummy_wide_target(src_enc).is_none() {
        return src_enc;
    }
    if let Some(enc) = conv.src_bom() {
        return enc;
    }
    if let Some((enc, _)) = dummy_wide_source(src_enc, input) {
        conv.set_src_bom(enc);
    }
    // Either way this chunk is the one the BOM is in, or the one that
    // shows there is none; the dummy is what reads it.
    src_enc
}

/// Under `invalid: :replace` the code units in front of a dummy
/// source's BOM are replaced and the stream goes on behind it, in the
/// byte order it names — once the conversion has read that far (a
/// capped destination can stop it among the refused units).
fn converter_note_late_bom(
    conv: &mut ConverterInner,
    src_enc: crate::value::Encoding,
    input: &[u8],
    consumed: usize,
) {
    if conv.src_bom().is_some() || !conv.invalid_replace() {
        return;
    }
    if let Some((at, enc)) = dummy_wide_late_bom(src_enc, input)
        && consumed > at
    {
        conv.set_src_bom(enc);
    }
}

/// The destination's own BOM. The endianness-less dummies write one
/// ahead of the first character they emit; everything else writes
/// none (#1576).
fn converter_dst_bom(dst_enc: crate::value::Encoding) -> Vec<u8> {
    match dummy_wide_target(dst_enc) {
        Some(crate::value::Encoding::Utf16Be) => vec![0xFE, 0xFF],
        Some(_) => vec![0x00, 0x00, 0xFE, 0xFF],
        None => vec![],
    }
}

/// Whether this converter still owes its destination a BOM.
fn converter_dst_bom_owed(conv: &ConverterInner, dst_enc: crate::value::Encoding) -> bool {
    dummy_wide_target(dst_enc).is_some() && !conv.dst_bom_written()
}

/// The BOM to put in front of `out`, marking it written. A call that
/// emits nothing writes no BOM either, which is how CRuby answers an
/// empty chunk and a `#finish` that had nothing held.
fn converter_take_dst_bom(conv: &mut ConverterInner, dst_enc: crate::value::Encoding) -> Vec<u8> {
    if !converter_dst_bom_owed(conv, dst_enc) {
        return vec![];
    }
    conv.set_dst_bom_written();
    converter_dst_bom(dst_enc)
}

/// Default replacement string used by `Encoding::Converter#replacement`
/// when none has been set explicitly.
///
/// CRuby keeps the replacement in the encoding it will be *inserted*
/// in, not in the destination, and for every destination that takes
/// `U+FFFD` at all that encoding is UTF-8 — so `Converter.new("UTF-8",
/// "UTF-16BE").replacement` is the three UTF-8 bytes tagged UTF-8, not
/// the two UTF-16BE ones. Everything else takes `"?"` as US-ASCII.
/// See `inserted_replacement` for which encodings take which, and
/// `insert_encoding` for which encoding is asked (#1571, #1577).
fn converter_default_replacement(insert_enc: crate::value::Encoding) -> Value {
    let text = inserted_replacement(insert_enc);
    let enc = if text == "?" {
        crate::value::Encoding::UsAscii
    } else {
        crate::value::Encoding::UTF8
    };
    let mut s = crate::value::RStringInner::from_string_scanned(text.to_string());
    s.set_encoding(enc);
    Value::string_from_inner(s)
}

///
/// ### Encoding::Converter.new
/// - Encoding::Converter.new(src, dst) -> Encoding::Converter
/// - Encoding::Converter.new(src, dst, opts) -> Encoding::Converter
/// - Encoding::Converter.new(convpath) -> Encoding::Converter
///
/// Validates the (src, dst) pair (raising
/// `Encoding::ConverterNotFoundError` if unsupported) and stashes
/// the encoding tags as instance variables so the accessor and
/// `convert` / `finish` methods can read them back. The third
/// `opts` argument (Integer flag mask or option Hash) is accepted
/// but ignored — only the basic `convert`/`finish` flow is
/// implemented.
///
#[monoruby_builtin]
fn converter_new(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // `convpath`, or the count is wrong (`econv_args` wants two). The
    // keywords are not counted.
    let given = (0..3).take_while(|i| lfp.try_arg(*i).is_some()).count();
    if given < 2 {
        if given == 1
            && lfp
                .try_arg(3)
                .and_then(|v| v.try_hash_ty())
                .is_none_or(|h| h.is_empty())
            && let Some(path) = lfp.arg(0).check_array_type(vm, globals)?
        {
            let conv = vm.with_temp_scope(|vm| converter_of_convpath(vm, globals, path))?;
            return Ok(Value::new_converter(lfp.self_val().as_class_id(), conv));
        }
        return Err(MonorubyErr::wrong_number_of_arg_range(given, 2..=3));
    }
    // The flags come first, as in `econv_args`: an Integer mask as it
    // is, or an option Hash read by `econv_opts` — so a bad option is
    // reported ahead of a bad name, and the decorators they ask for are
    // named when a converter cannot be found: `code converter not found
    // (UTF-8 to Windows-1258 with crlf_newline)` (#1591).
    let ecflags = match lfp.try_arg(2).and_then(|v| v.try_fixnum()) {
        Some(n) => n,
        None => econv_opts(
            (2..=3)
                .filter_map(|i| lfp.try_arg(i))
                .find_map(|v| v.try_hash_ty()),
        )?,
    };
    let decorators = ecflags & ECONV_DECORATORS;
    // Two empty names ask for the decorators alone (#2912).
    let bare = (0..2).all(|i| {
        lfp.arg(i)
            .is_rstring_inner()
            .is_some_and(|s| s.as_bytes().is_empty())
    }) && !econv_conflict(decorators);
    // Resolve to canonical constant names *once* (so a `#to_str`
    // mock argument is converted exactly once, per spec).
    let (src, dst) = if bare {
        (Encoding::Ascii8, Encoding::Ascii8)
    } else {
        resolve_converter_pair(
            vm,
            globals,
            ConverterSrc::Given(lfp.arg(0)),
            lfp.arg(1),
            false,
            decorators,
        )?
    };
    // CRuby raises `Encoding::ConverterNotFoundError` for identical
    // source/destination encodings — there is no "X to X" transcoder,
    // and a decorator does not make one: `(UTF-8 to UTF-8 with
    // universal_newline)` is refused with the decorator named (#1589).
    // Compare the resolved canonical *names*, not the internal
    // `Encoding`: monoruby folds aliases like `UTF8-MAC` onto
    // `Utf8`, but CRuby treats them as distinct and DOES build a
    // converter (`Converter.new(UTF_8, UTF8_MAC)` is valid).
    if src.name() == dst.name() && !bare {
        return Err(converter_not_found_named(
            &globals.store,
            src.name(),
            dst.name(),
            decorators,
        ));
    }
    validate_converter_pair(src, dst, decorators, &globals.store)?;
    // Options Hash (`replace:` kwargs / `**opts` / trailing Hash).
    // With `kw_rest=true` the collected kwargs Hash is delivered in
    // the slot after the positional args (index 3 here); a literal
    // positional Hash lands at index 2. An Integer 3rd arg is a
    // flags bitmask and carries no `replace:`. The encoding args at
    // 0/1 are never Hashes, so scanning 2..=3 is unambiguous.
    let opts_hash = (2..=3)
        .filter_map(|i| lfp.try_arg(i))
        .find_map(|v| v.try_hash_ty());
    // Conversion flags: either an Integer 3rd arg (the
    // `INVALID_REPLACE` / `UNDEF_REPLACE` bitmask) or
    // `invalid:`/`undef: :replace` kwargs.
    let mut replace_inner: Option<crate::value::RStringInner> = None;
    let mut flags = ConverterFlag::default();
    if let Some(n) = lfp.try_arg(2).and_then(|v| v.try_fixnum()) {
        if n & ECONV_INVALID_REPLACE != 0 {
            flags.set_invalid_replace();
        }
        if n & ECONV_UNDEF_REPLACE != 0 {
            flags.set_undef_replace();
        }
        if n & ECONV_UNDEF_MASK == ECONV_UNDEF_HEX_CHARREF {
            flags.set_undef_hex_charref();
        }
    } else if decorators & (ECONV_XML_TEXT | ECONV_XML_ATTR_CONTENT) != 0 {
        // `xml:` in an option Hash asks for the character reference
        // too (`econv_opts`); the decorator's own bit in an Integer
        // mask does not.
        flags.set_undef_hex_charref();
    }
    // The decorator bits pass through verbatim, whichever way they
    // were asked for.
    flags.set_raw_flag(decorators);
    if let Some(hash) = opts_hash {
        {
            if let Some(v) = find_hash_value_for_symbol(&hash, "invalid")
                && v.try_symbol().map(|s| s.get_name() == "replace") == Some(true)
            {
                flags.set_invalid_replace();
            }
            if let Some(v) = find_hash_value_for_symbol(&hash, "undef")
                && v.try_symbol().map(|s| s.get_name() == "replace") == Some(true)
            {
                flags.set_undef_replace();
            }
            if let Some(rep) = find_hash_value_for_symbol(&hash, "replace") {
                // `replace: nil` → keep the destination's default
                // replacement (handled lazily by `#replacement`).
                if !rep.is_nil() {
                    // CRuby coerces via `#to_str`; a non-String
                    // return or an object without `#to_str`
                    // (true/false/Integer) raises TypeError. This
                    // re-enters Ruby, so it runs BEFORE the converter
                    // object exists — holding the fresh object in a
                    // Rust local across `#to_str` left it invisible
                    // to the GC (caught by true `gc-stress`).
                    let given = convert_replacement(vm, globals, rep)?;
                    // A converter is always opened here, so the
                    // replacement is checked now rather than at the
                    // first substitution (#1566).
                    replace_inner = Some(
                        replacement_of(globals, given.as_rstring_inner(), src, dst, bare)
                            .ok_or_else(|| {
                                converter_not_found_named(
                                    &globals.store,
                                    src.name(),
                                    dst.name(),
                                    decorators,
                                )
                            })?,
                    );
                }
            }
        }
    }
    let class = lfp.self_val();
    // The payload is built whole and handed to the allocation, so
    // there is no window in which a half-filled converter is visible
    // — and nothing allocates after it.

    let mut conv = if bare {
        ConverterInner::new_bare()
    } else {
        ConverterInner::new(src, dst)
    };
    conv.set_flags(flags);
    if let Some(inner) = replace_inner {
        conv.set_replacement(inner.as_bytes().to_vec(), inner.encoding());
    }
    Ok(Value::new_converter(class.as_class_id(), conv))
}

/// The converter of `Encoding::Converter.new(convpath)`: `path` is an
/// Array of `[source, destination]` pairs and decorator names (#2912).
///
/// A converter here is one conversion with decorators over what it
/// writes, so the path has to amount to that: the hops CRuby itself
/// would take from the first encoding to the last, and decorators that
/// can stand together, in any place among them (they rewrite ASCII
/// characters only, which every step in between leaves alone). A path
/// that is anything else (there and back again, the same decorator
/// twice) is refused with the error CRuby has for a step it cannot add.
fn converter_of_convpath(
    vm: &mut Executor,
    globals: &mut Globals,
    path: Array,
) -> Result<ConverterInner> {
    let decoration_failed =
        |name: &str| MonorubyErr::argumenterr(format!("decoration failed: {name}"));
    let conversion_failed = |s: &str, d: &str| {
        MonorubyErr::argumenterr(format!("adding conversion failed: {s} to {d}"))
    };
    let mut steps: Vec<ConvStep> = vec![];
    let mut ends: Option<(Encoding, Encoding)> = None;
    let mut decorators = 0;
    let mut i = 0;
    // The conversions below run Ruby, which can change the Array, and
    // what `to_ary` answered is held by nothing else. (The caller has
    // the scope these are let go at the end of.)
    vm.temp_push(path.as_val());
    while let Some(elt) = path.get(i).copied() {
        i += 1;
        vm.temp_push(elt);
        let pair = elt.check_array_type(vm, globals)?;
        if let Some(pair) = pair {
            vm.temp_push(pair.as_val());
        }
        let (decorator, pair) = match pair {
            Some(pair) if pair.len() != 2 => {
                return Err(MonorubyErr::argumenterr(
                    "not a 2-element array in convpath",
                ));
            }
            Some(pair) if pair[0].is_str().is_some_and(|s| s.is_empty()) => (pair[1], None),
            Some(pair) => (Value::nil(), Some(pair)),
            None => (elt, None),
        };
        let Some(pair) = pair else {
            let name = decorator.coerce_to_str(vm, globals)?;
            if name.contains('\0') {
                return Err(MonorubyErr::argumenterr("string contains null byte"));
            }
            let bit = DECORATOR_STEPS
                .iter()
                .find(|(_, n)| *n == name)
                .map(|(bit, _)| *bit)
                .filter(|bit| {
                    // What the quotes of `xml_attr_quote` pass through
                    // afterwards would escape them.
                    decorators & bit == 0
                        && !econv_conflict(decorators | bit)
                        && !(decorators & ECONV_XML_ATTR_QUOTE != 0
                            && bit & (ECONV_XML_TEXT | ECONV_XML_ATTR_CONTENT) != 0)
                })
                .ok_or_else(|| decoration_failed(&name))?;
            decorators |= bit;
            steps.push(ConvStep::Decorator(bit));
            continue;
        };
        // Read before a `to_str` can shorten the pair.
        let labels = [pair[0], pair[1]];
        vm.temp_push(labels[1]);
        let mut names = [String::new(), String::new()];
        let mut encs = [None, None];
        for (k, label) in labels.into_iter().enumerate() {
            match resolve_enc_label(vm, globals, label)? {
                Ok(c) => {
                    names[k] = canonical_encoding_name(c).to_string();
                    encs[k] = encoding_from_canonical_name(c);
                }
                Err(given) => names[k] = given,
            }
        }
        let [Some(src), Some(dst)] = encs else {
            return Err(conversion_failed(&names[0], &names[1]));
        };
        let hops = validate_converter_pair(src, dst, 0, &globals.store)
            .ok()
            .and_then(|_| econv_path(src, dst))
            .ok_or_else(|| conversion_failed(&names[0], &names[1]))?;
        let first = ends.map_or(src, |(first, _)| first);
        ends = Some((first, dst));
        steps.extend(hops.windows(2).map(|w| ConvStep::Hop(w[0], w[1])));
        // The hops so far are the way from the first to here.
        let whole = econv_path(first, dst).unwrap_or_default();
        let walked = steps.iter().filter_map(|step| match step {
            ConvStep::Hop(s, d) => Some((*s, *d)),
            ConvStep::Decorator(_) => None,
        });
        if !walked.eq(whole.windows(2).map(|w| (w[0], w[1]))) {
            return Err(conversion_failed(&names[0], &names[1]));
        }
    }
    let mut conv = match ends {
        Some((src, dst)) => ConverterInner::new(src, dst),
        None => ConverterInner::new_bare(),
    };
    let mut flags = ConverterFlag::default();
    flags.set_raw_flag(decorators);
    conv.set_flags(flags);
    conv.set_path(steps);
    Ok(conv)
}

///
/// ### Encoding::Converter#source_encoding
/// - source_encoding -> Encoding
///
#[monoruby_builtin]
fn converter_source_encoding(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let conv = Converter::new(lfp.self_val());
    if conv.is_bare() {
        return Ok(Value::nil());
    }
    Ok(encoding_value(globals, conv.src()))
}

///
/// ### Encoding::Converter#destination_encoding
/// - destination_encoding -> Encoding
///
#[monoruby_builtin]
fn converter_destination_encoding(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let conv = Converter::new(lfp.self_val());
    if conv.is_bare() {
        return Ok(Value::nil());
    }
    Ok(encoding_value(globals, conv.dst()))
}

///
/// ### Encoding::Converter#replacement
/// - replacement -> String
///
/// Returns the configured replacement string (or the destination
/// encoding's default — `"�"` for UTF-* destinations, `"?"`
/// for everything else).
///
#[monoruby_builtin]
fn converter_replacement(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let conv = Converter::new(lfp.self_val());
    if let Some((bytes, enc)) = conv.replacement() {
        return Ok(Value::string_from_inner(
            crate::value::RStringInner::from_encoding_scanned(bytes, enc),
        ));
    }
    Ok(converter_default_replacement(insert_encoding(
        conv.src(),
        conv.dst(),
    )))
}

///
/// ### Encoding::Converter#replacement=
/// - replacement = str -> str
///
/// Sets the replacement string, a `String` by `to_str`. One with
/// characters the destination does not have raises
/// `Encoding::UndefinedConversionError`.
///
#[monoruby_builtin]
fn converter_replacement_set(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    let given = arg.coerce_to_rstring(vm, globals)?;
    let mut conv = Converter::new(lfp.self_val());
    let (src, dst, bare) = (conv.src(), conv.dst(), conv.is_bare());
    // CRuby names neither the character nor the pair here (#1566).
    let Some(inner) = replacement_of(globals, &given, src, dst, bare) else {
        return Err(MonorubyErr::undefined_conversion_error(
            &globals.store,
            "replacement character setup failed".to_string(),
        ));
    };
    conv.set_replacement(inner.as_bytes().to_vec(), inner.encoding());
    Ok(arg)
}

/// `given` as the converter from `src` to `dst` keeps its replacement
/// ([`replacement_in`]). A converter of decorators alone (`bare`) has
/// no encoding to convert it to and takes it as it is.
fn replacement_of(
    globals: &Globals,
    given: &crate::value::RStringInner,
    src: Encoding,
    dst: Encoding,
    bare: bool,
) -> Option<crate::value::RStringInner> {
    if bare {
        return Some(given.clone());
    }
    let (bytes, enc) = (given.as_bytes(), given.encoding());
    let text = replacement_text_bytes(bytes, enc, &globals.store);
    replacement_in((bytes, enc), text.as_deref(), (src, dst), &globals.store)
}

///
/// ### Encoding::Converter#convert
/// - convert(string) -> String
///
/// Transcodes `string` from the converter's source encoding to its
/// destination encoding. The argument is reinterpreted under the
/// configured source encoding (CRuby's behaviour — its `encoding`
/// tag is ignored), and the result is tagged with the destination
/// encoding. Raises
/// `Encoding::InvalidByteSequenceError` /
/// `Encoding::UndefinedConversionError` on bad / unmappable input,
/// and `ArgumentError` after `#finish` has been called on this
/// converter.
///
#[monoruby_builtin]
fn converter_convert(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    let conv = Converter::new(lfp.self_val());
    behind_inserted_output(conv, |conv| convert_chunk(vm, globals, conv, arg))
}

/// What `#convert` / `#finish` answer, behind the output
/// `#insert_output` put in front of it: the two write everything they
/// have, so what was inserted (or is still held from a capped
/// `#primitive_convert`) goes out with them — and is gone with them
/// when they raise, as the rest of what they had written is.
fn behind_inserted_output(
    mut conv: Converter,
    body: impl FnOnce(Converter) -> Result<Value>,
) -> Result<Value> {
    let held = conv.pending_out().to_vec();
    if held.is_empty() {
        return body(conv);
    }
    conv.set_pending_out(vec![]);
    let v = body(conv)?;
    let inner = v.as_rstring_inner();
    let mut bytes = held;
    bytes.extend_from_slice(inner.as_bytes());
    Ok(Value::string_from_inner(
        crate::value::RStringInner::from_encoding_scanned(&bytes, inner.encoding()),
    ))
}

/// `#convert`'s conversion of one chunk.
fn convert_chunk(
    vm: &mut Executor,
    globals: &mut Globals,
    mut conv: Converter,
    arg: Value,
) -> Result<Value> {
    // The argument is converted before the converter's state is
    // looked at, as CRuby's `StringValue` is reached first: a
    // finished converter handed a non-String still answers the
    // `TypeError` (#1537).
    let bytes = arg
        .is_rstring_inner()
        .ok_or_else(|| MonorubyErr::no_implicit_conversion(&globals.store, arg, STRING_CLASS))?
        .as_bytes()
        .to_vec();
    if conv.finished() {
        return Err(MonorubyErr::argumenterr(
            "converter already finished".to_string(),
        ));
    }
    let step = convert_step(globals, &mut conv, &bytes);
    if let Some((result, msg)) = step.error {
        return Err(converter_last_error_raise(vm, globals, conv, result, msg));
    }
    Ok(Value::string_from_inner(
        crate::value::RStringInner::from_encoding_scanned(&step.out, conv.dst()),
    ))
}

/// What one chunk came to ([`convert_step`]).
pub(super) struct ConvertStep {
    /// The text it converted to, up to the error if there was one.
    pub out: Vec<u8>,
    pub error: Option<(StreamConvertResult, String)>,
    /// The end of the chunk the converter did not take: what follows the
    /// bytes of the error.
    pub rest: Vec<u8>,
}

/// Convert `bytes`, a chunk of the input of `conv` with more to come.
fn convert_step(globals: &Globals, conv: &mut ConverterInner, bytes: &[u8]) -> ConvertStep {
    let src = conv.src();
    let dst = conv.dst();
    // Honour the configured replacement + `invalid:`/`undef:
    // :replace` flags (a user-set `#replacement=` too).
    let opts = converter_transcode_opts(&globals.store, conv);
    // The destination's stream: a dummy writes its BOM, once, and then
    // the big-endian form CRuby writes.
    let dst_stream = dummy_wide_target(dst).unwrap_or(dst);
    // Decorators run over the converted text, replacements apart
    // (#2682), and so does a converter that replaces (#2941).
    let deco = Decorators::of(conv, dst_stream);
    // Streamed conversion: prepend bytes buffered by a previous
    // partial call, convert with `partial_input` semantics (a
    // trailing incomplete character is buffered, not an error), and
    // raise — leaving `primitive_errinfo` / `last_error` /
    // `putback` observable — on invalid / undefined input.
    // The bytes an error left the decoder holding come before its
    // read-again bytes (#1617); on every other path one of the two
    // is empty.
    let mut input: Vec<u8> = conv.pending().to_vec();
    input.extend(conv.take_readagain());
    input.extend_from_slice(bytes);
    // A dummy `UTF-16` / `UTF-32` source is read in whatever
    // endianness its BOM named; until one has arrived whole there is
    // nothing to read the chunk as (#1576).
    // The encodings the conversion runs in. They differ from the
    // converter's own only for the dummies, which stay the names every
    // error message uses — CRuby reports "from UTF-16", not from
    // whichever end its BOM turned out to name.
    let src_stream = converter_resolve_src_bom(conv, src, &input);
    let mut opts = opts;
    opts.iso_state = conv.iso_state();
    let (result, consumed, out, meta) = match &deco {
        Some(deco) => decorated_stream(
            conv,
            deco,
            &input,
            src_stream,
            dst_stream,
            None,
            true,
            false,
            &opts,
            &globals.store,
        ),
        None => stream_convert(
            &input,
            src_stream,
            dst_stream,
            None,
            true,
            &opts,
            &globals.store,
        ),
    };
    conv.set_iso_state(meta.iso_state_out);
    converter_note_late_bom(conv, src, &input, consumed);
    let out = if out.is_empty() {
        out
    } else {
        let mut bom = converter_take_dst_bom(conv, dst);
        bom.extend_from_slice(&out);
        bom
    };
    match result {
        StreamConvertResult::Finished
        | StreamConvertResult::SourceBufferEmpty
        | StreamConvertResult::DestinationBufferFull => {
            // What the decoder still holds of a run it read again is
            // ahead of what it has not read (a decorated stream only).
            let mut pending = if deco.is_some() {
                meta.hold_src.clone()
            } else {
                vec![]
            };
            pending.extend_from_slice(&input[consumed..]);
            conv.set_pending(pending);
            store_conversion_outcome(
                &globals.store,
                conv,
                StreamConvertResult::SourceBufferEmpty,
                &ErrMeta::default(),
                src,
                dst,
            );
        }
        _ => {
            // What the decoder was holding when it stopped is still
            // its: the next call reads it first (#1617).
            conv.set_pending(meta.hold_src.clone());
            let msg = store_conversion_outcome(&globals.store, conv, result, &meta, src, dst)
                .unwrap_or_default();
            return ConvertStep {
                out,
                error: Some((result, msg)),
                rest: input[consumed.min(input.len())..].to_vec(),
            };
        }
    }
    ConvertStep {
        out,
        error: None,
        rest: vec![],
    }
}

///
/// ### Encoding::Converter#finish
/// - finish -> String
///
/// Marks the converter as drained and returns the trailing bytes:
/// empty for the `encoding_rs` transcoders, which are stateless, and
/// whatever a `UTF8-MAC` source held back for the composition that
/// never came (#1576). Subsequent `convert` calls raise
/// `ArgumentError`.
///
#[monoruby_builtin]
fn converter_finish(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let conv = Converter::new(lfp.self_val());
    behind_inserted_output(conv, |conv| finish_stream(vm, globals, conv))
}

///
/// ### Encoding::Converter#insert_output
/// - insert_output(string) -> nil
///
/// Puts `string`, converted from its own encoding into the
/// destination's, in front of what the converter writes next. A
/// stateful destination writes it in the state the stream is in
/// (ISO-2022-JP designates ASCII for a `"?"` after a kanji), which
/// is what makes it the tool for writing a replacement of one's own
/// after `:undefined_conversion` (#2912).
///
#[monoruby_builtin]
fn converter_insert_output(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    string: Value,
) -> Result<Value> {
    let mut conv = Converter::new(lfp.self_val());
    let text = string.coerce_to_rstring(vm, globals)?;
    let (bytes, enc) = (text.as_bytes().to_vec(), text.encoding());
    let dst = conv.dst();
    let dst_stream = dummy_wide_target(dst).unwrap_or(dst);
    let plain = TranscodeOpts::default();
    let converted = if let Some(w) = crate::value::transcode::jis_wrapper(dst_stream) {
        // In the stream's state, which it leaves as the text left it.
        let state = conv.iso_state();
        let opts = TranscodeOpts {
            // Text of its own: the source is read from its start.
            iso_state: IsoState {
                write: state.write,
                ..IsoState::ASCII
            },
            ..TranscodeOpts::default()
        };
        let (result, _, out, meta) =
            stream_convert(&bytes, enc, dst_stream, None, true, &opts, &globals.store);
        if !matches!(
            result,
            StreamConvertResult::Finished | StreamConvertResult::SourceBufferEmpty
        ) {
            // Refused: the conversion of the text alone words it,
            // into the encoding the stateful writer reads.
            transcode_bytes_with_opts(&bytes, enc, w.inner, &plain, &globals.store)?;
            return Err(MonorubyErr::argumenterr("too big string"));
        }
        conv.set_iso_state(IsoState {
            write: meta.iso_state_out.write,
            ..state
        });
        // The decorators follow the designation for themselves, and
        // what closes it at the end is theirs to write.
        let mut decorators = conv.decorators();
        decorators.designated = meta.iso_state_out.write.is_some();
        conv.set_decorators(decorators);
        out
    } else if enc == dst_stream
        || (bytes.is_ascii() && enc.is_ascii_compatible() && dst_stream.is_ascii_compatible())
    {
        bytes
    } else {
        transcode_bytes_with_opts(&bytes, enc, dst_stream, &plain, &globals.store)?
    };
    let mut held = conv.pending_out().to_vec();
    // The BOM of a dummy destination comes first, whatever is written
    // first.
    if !converted.is_empty() {
        held.extend_from_slice(&converter_take_dst_bom(&mut conv, dst));
    }
    held.extend_from_slice(&converted);
    conv.set_pending_out(held);
    Ok(Value::nil())
}

/// `#finish`'s end of the stream.
fn finish_stream(vm: &mut Executor, globals: &mut Globals, mut conv: Converter) -> Result<Value> {
    let step = finish_step(globals, &mut conv);
    if let Some((result, msg)) = step.error {
        return Err(converter_last_error_raise(vm, globals, conv, result, msg));
    }
    Ok(Value::string_from_inner(
        crate::value::RStringInner::from_encoding_scanned(&step.out, conv.dst()),
    ))
}

/// Convert what `conv` still holds, its input having ended.
fn finish_step(globals: &Globals, conv: &mut ConverterInner) -> ConvertStep {
    conv.set_finished();
    let src_enc = conv.src();
    let dst = conv.dst();
    // Input buffered by a partial `#convert` that never completed is an
    // incomplete-input error at finish time (CRuby).
    // What an error left the decoder holding is read ahead of its
    // read-again bytes (#1617).
    let mut pending: Vec<u8> = conv.pending().to_vec();
    pending.extend(conv.take_readagain());
    let src_stream = converter_resolve_src_bom(conv, src_enc, &pending);
    let dst_stream = dummy_wide_target(dst).unwrap_or(dst);
    let deco = Decorators::of(conv, dst_stream);
    let mut out: Vec<u8> = vec![];
    if !pending.is_empty() || conv.iso_state().owes_error() {
        conv.set_pending(vec![]);
        // The end of the input settles what a chunk could not: a
        // cluster a `UTF8-MAC` source was holding in case a mark
        // followed it now converts on its own — and can turn out to
        // have no cell in the destination, which is that error and not
        // an incomplete one. Only a tail that is still half a
        // character is incomplete input.
        let mut opts = converter_transcode_opts(&globals.store, conv);
        opts.iso_state = conv.iso_state();
        let (result, consumed, flushed, meta) = if let Some(deco) = &deco {
            // What the decorators end with is written below, behind
            // the escape that closes an ISO-2022-JP destination.
            decorated_stream(
                conv,
                deco,
                &pending,
                src_stream,
                dst_stream,
                None,
                false,
                false,
                &opts,
                &globals.store,
            )
        } else {
            stream_convert(
                &pending,
                src_stream,
                dst_stream,
                None,
                false,
                &opts,
                &globals.store,
            )
        };
        conv.set_iso_state(meta.iso_state_out);
        if matches!(result, StreamConvertResult::Finished) && consumed == pending.len() {
            out = flushed;
        } else {
            let (kind, meta) = match result {
                StreamConvertResult::UndefinedConversion
                | StreamConvertResult::InvalidByteSequence => (result, meta),
                // The flush names the bytes that are still half a
                // character, which is what CRuby reports — and not the
                // same thing as the whole pending buffer, since a
                // `UTF8-MAC` source can have a settled cluster held in
                // front of them. Fall back to the buffer for a flush
                // that named nothing.
                _ if !meta.error_bytes.is_empty() => (StreamConvertResult::IncompleteInput, meta),
                _ => (
                    StreamConvertResult::IncompleteInput,
                    ErrMeta {
                        error_bytes: pending,
                        readagain_bytes: vec![],
                        ..ErrMeta::default()
                    },
                ),
            };
            let msg = store_conversion_outcome(&globals.store, conv, kind, &meta, src_enc, dst)
                .unwrap_or_default();
            return ConvertStep {
                out: flushed,
                error: Some((kind, msg)),
                rest: vec![],
            };
        }
    }
    // The end of the input is where ISO-2022-JP designates ASCII
    // again, and CRuby writes that escape from `#finish` whether or
    // not anything was held back (#1609).
    let mut decorators = conv.decorators();
    if conv.iso_state().write.is_some() {
        match &deco {
            Some(deco) => deco.designate_ascii(&mut decorators, &mut out),
            None => out.extend_from_slice(b"\x1b(B"),
        }
        conv.set_iso_state(IsoState::ASCII);
    }
    // The end of the input is the decorators' too: the closing quote
    // of `xml: :attr`, the CR a newline decorator was holding (#2682).
    if let Some(deco) = &deco {
        deco.close(&mut decorators, &mut out);
        conv.set_decorators(decorators);
    }
    if !out.is_empty() {
        let mut bom = converter_take_dst_bom(conv, dst);
        bom.extend_from_slice(&out);
        out = bom;
    }
    // The end of the stream is an outcome of its own: `primitive_errinfo`
    // answers `:finished` after it, not the error a previous call
    // reported and already consumed.
    store_conversion_outcome(
        &globals.store,
        conv,
        StreamConvertResult::Finished,
        &ErrMeta::default(),
        src_enc,
        dst,
    );
    ConvertStep {
        out,
        error: None,
        rest: vec![],
    }
}

/// How many bytes at the end of `bytes`, a sequence that is not a
/// character of `src`, a converter to `dst` reads again after it has
/// called the rest malformed; `None` when it would read on first.
pub(super) fn malformed_tail(
    bytes: &[u8],
    src: Encoding,
    dst: Encoding,
    store: &Store,
) -> Option<usize> {
    use StreamConvertResult as R;
    let opts = TranscodeOpts::default();
    let (result, consumed, out, meta) = stream_convert(bytes, src, dst, None, true, &opts, store);
    match result {
        R::Finished | R::SourceBufferEmpty if out.is_empty() && consumed < bytes.len() => None,
        R::InvalidByteSequence if consumed == bytes.len() => Some(meta.source_readagain().len()),
        _ => Some(0),
    }
}

/// Whether text in `enc` cannot be converted a piece at a time without
/// what came before the piece: ISO-2022-JP and its like (the designation
/// in effect), UTF-16 and UTF-32 (the byte order their BOM named) and
/// UTF8-MAC (a character may still be composed with the next one). A
/// stream in one of them is read through one converter
/// ([`stream_step`]).
pub(super) fn has_read_state(enc: Encoding) -> bool {
    match enc {
        Encoding::Utf8(v) => v == crate::value::UTF8_MAC,
        Encoding::Iso2022Jp | Encoding::Other(_) => {
            jis_wrapper(enc).is_some() || dummy_wide_target(enc).is_some()
        }
        _ => false,
    }
}

/// The converter a stream with these encodings and options reads
/// through: CRuby's `make_readconv`.
pub(super) fn stream_converter(
    globals: &Globals,
    ext: Encoding,
    intl: Encoding,
    ecopts: &IoEcopts,
    universal_newline: bool,
) -> Result<ConverterInner> {
    let mut decorators = match ecopts.xml() {
        None | Some(XmlMode::References) => 0,
        Some(XmlMode::Text) => ECONV_XML_TEXT,
        Some(XmlMode::Attr) => ECONV_XML_ATTR_CONTENT | ECONV_XML_ATTR_QUOTE,
    };
    if universal_newline {
        decorators |= ECONV_UNIVERSAL_NEWLINE;
    }
    validate_converter_pair(ext, intl, decorators, &globals.store)?;
    let mut flags = ConverterFlag::default();
    if ecopts.flags & IO_INVALID_REPLACE != 0 {
        flags.set_invalid_replace();
    }
    if ecopts.flags & IO_UNDEF_REPLACE != 0 {
        flags.set_undef_replace();
    }
    if ecopts.xml().is_some() {
        flags.set_undef_hex_charref();
    }
    flags.set_raw_flag(decorators);
    let mut conv = ConverterInner::new(ext, intl);
    conv.set_flags(flags);
    if let Some(given) = ecopts.replace {
        let text = replacement_of(globals, given.as_rstring_inner(), ext, intl, false).ok_or_else(
            || converter_not_found_named(&globals.store, ext.name(), intl.name(), decorators),
        )?;
        conv.set_replacement(text.as_bytes().to_vec(), text.encoding());
    }
    Ok(conv)
}

/// One step of a stream's read converter: `bytes` is the next chunk, or
/// `None` at the end of the stream.
pub(super) fn stream_step(
    globals: &Globals,
    conv: &mut ConverterInner,
    bytes: Option<&[u8]>,
) -> ConvertStep {
    match bytes {
        Some(bytes) => convert_step(globals, conv, bytes),
        None => finish_step(globals, conv),
    }
}

/// The exception for the error `conv` stopped at last.
pub(super) fn stream_error(
    vm: &mut Executor,
    globals: &mut Globals,
    conv: ConverterInner,
) -> MonorubyErr {
    let (result, msg) = match conv.outcome() {
        Some(o) => (
            o.result,
            o.error
                .as_ref()
                .map(|e| e.message.clone())
                .unwrap_or_default(),
        ),
        None => (StreamConvertResult::InvalidByteSequence, String::new()),
    };
    let conv = Converter::new(Value::new_converter(OBJECT_CLASS, conv));
    converter_last_error_raise(vm, globals, conv, result, msg)
}

///
/// ### Encoding::Converter#inspect
/// - inspect -> String
///
/// CRuby renders Converters as `#<Encoding::Converter: SRC to DST>`.
///
#[monoruby_builtin]
fn converter_inspect(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let conv = Converter::new(lfp.self_val());
    let src = conv.src();
    let dst = conv.dst();
    // The converter's ends are the transcoders' names, since 4.0.9
    // (`transcoder_spelling`): `WINDOWS-1252 to EUC-JP`. Its
    // decorators follow: `UTF-8 to EUC-JP with crlf_newline`.
    let (sname, dname) = if conv.is_bare() {
        Default::default()
    } else {
        (
            transcoder_spelling(src.name()),
            transcoder_spelling(dst.name()),
        )
    };
    Ok(Value::string_sprintf(format!(
        "#<Encoding::Converter: {}>",
        econv_description(&sname, &dname, conv.open_flags() & ECONV_DECORATORS)
    )))
}

/// Build the CRuby-compatible message for a conversion error: the
/// message the stream worded with the encodings' own names, respelled
/// as CRuby 4.0.9 words it (`canonical_econv_message`).
fn conversion_error_message(
    result: StreamConvertResult,
    meta: &ErrMeta,
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
) -> String {
    let msg = canonical_econv_message(conversion_error_message_as_named(
        result, meta, src_enc, dst_enc,
    ));
    // A stage words its own hop; the converter's path is the whole
    // conversion (#2668).
    crate::value::transcode::name_whole_chain(&msg, src_enc, dst_enc).unwrap_or(msg)
}

fn conversion_error_message_as_named(
    result: StreamConvertResult,
    meta: &ErrMeta,
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
) -> String {
    if let Some(message) = &meta.message {
        return message.clone();
    }
    let (stage_src, stage_dst) = match (&meta.stage, result) {
        // The stream named the hop that gave up: a wrapper's inner
        // encoding refusing what the wrapper read (#1530).
        (Some(stage), _) => stage.clone(),
        (None, StreamConvertResult::UndefinedConversion) if !meta.decode_stage => {
            error_stage_names(src_enc, dst_enc, false)
        }
        _ => error_stage_names(src_enc, dst_enc, true),
    };
    match result {
        StreamConvertResult::UndefinedConversion if meta.decode_stage => {
            // A source byte with no Unicode meaning: there is no
            // codepoint to name, so CRuby dumps the bytes the way an
            // invalid sequence is dumped, and the failing hop is
            // source → pivot.
            let bytes = quote_error_bytes(&meta.error_bytes);
            if stage_dst == dst_enc.name() {
                format!("{} from {} to {}", bytes, stage_src, stage_dst)
            } else {
                format!(
                    "{} to {} in conversion from {} to UTF-8 to {}",
                    bytes,
                    stage_dst,
                    src_enc.name(),
                    dst_enc.name()
                )
            }
        }
        StreamConvertResult::UndefinedConversion => {
            let cp = std::str::from_utf8(&meta.error_bytes)
                .ok()
                .and_then(|s| s.chars().next())
                .map(|c| c as u32)
                .unwrap_or(0);
            if is_the_utf8_pivot(src_enc) {
                format!("U+{:04X} from {} to {}", cp, stage_src, stage_dst)
            } else {
                // Two-hop path: show the whole conversion chain.
                format!(
                    "U+{:04X} to {} in conversion from {} to UTF-8 to {}",
                    cp,
                    stage_dst,
                    src_enc.name(),
                    dst_enc.name()
                )
            }
        }
        StreamConvertResult::IncompleteInput => {
            format!(
                "incomplete {} on {}",
                quote_error_bytes(&meta.error_bytes),
                stage_src
            )
        }
        _ => {
            if meta.readagain_bytes.is_empty() {
                // CRuby names the bytes and the encoding, with no
                // leading phrase — the same text `String#encode` builds
                // in `invalid_byte_sequence_message`.
                format!("{} on {}", quote_error_bytes(&meta.error_bytes), stage_src)
            } else {
                format!(
                    "{} followed by {} on {}",
                    quote_error_bytes(&meta.error_bytes),
                    quote_error_bytes(&meta.readagain_bytes),
                    stage_src
                )
            }
        }
    }
}

/// An undefined conversion, as the conversion of that one character
/// on its own reports it.
///
/// The streams find the character and a hop; which hop of CRuby's
/// path gave up, how it spells the character (`U+00E9`, or the bytes
/// of the encoding that hop reads) and the chain are the business of
/// `String#encode`'s conversion, which words them for every pair
/// (#2668). A converter's error is the same error (#2901), so the
/// character is taken back to the source encoding and converted
/// alone, and the message, the hop and the bytes are read off what
/// that raises. `None` when it does not raise the same kind of error,
/// which leaves the stream's own answer.
fn undefined_as_the_conversion_words_it(
    store: &Store,
    stream: &ConverterError,
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
) -> Option<ConverterError> {
    use crate::value::Encoding as E;
    let plain = TranscodeOpts::default();
    // The bytes are the character in the encoding the stream says the
    // hop reads, or, where a stream names a hop of its own making, in
    // the pivot.
    let read_as = E::try_from_str(&stream.stage_src).ok()?;
    let refusal = |read_as: E| {
        let in_src = if read_as == src_enc || (read_as == E::UTF8 && src_enc.is_utf8_compatible()) {
            stream.error_bytes.clone()
        } else {
            // Half-width kana are full-width ones once CP50220 has
            // written them: not the character that was refused.
            transcode_bytes_with_opts(&stream.error_bytes, read_as, src_enc, &plain, store)
                .ok()
                .filter(|own| {
                    transcode_bytes_with_opts(own, src_enc, read_as, &plain, store)
                        .map_or(true, |back| back == stream.error_bytes)
                })?
        };
        transcode_bytes_with_opts(&in_src, src_enc, dst_enc, &plain, store)
            .err()
            .filter(|err| is_undefined_conversion_error(store, err))
    };
    let err = refusal(read_as).or_else(|| {
        (read_as != E::UTF8 && std::str::from_utf8(&stream.error_bytes).is_ok())
            .then(|| refusal(E::UTF8))
            .flatten()
    })?;
    let message = err.message().to_string();
    let (stage_src, stage_dst) = parse_enc_err_pair(&message)?;
    let error_bytes = match unquote_error_bytes(&message) {
        Some(bytes) => bytes,
        None => {
            let hex = message.strip_prefix("U+")?.split(' ').next()?;
            let c = char::from_u32(u32::from_str_radix(hex, 16).ok()?)?;
            c.to_string().into_bytes()
        }
    };
    Some(ConverterError {
        message,
        stage_src,
        stage_dst,
        error_bytes,
        readagain_bytes: vec![],
    })
}

/// Record the outcome of a conversion step on the converter object:
/// the `primitive_errinfo` tuple, the read-again buffer, and the
/// structured last-error data. Returns the error message when the
/// outcome was an error (for the raising callers).
fn store_conversion_outcome(
    store: &Store,
    recv: &mut ConverterInner,
    result: StreamConvertResult,
    meta: &ErrMeta,
    src_enc: crate::value::Encoding,
    dst_enc: crate::value::Encoding,
) -> Option<String> {
    let is_error = matches!(
        result,
        StreamConvertResult::InvalidByteSequence
            | StreamConvertResult::UndefinedConversion
            | StreamConvertResult::IncompleteInput
    );
    // The hop off a dummy UTF-16 / UTF-32 is named after the dummy, not
    // after the byte order its BOM settled.
    let renamed = match (&meta.stage, dummy_wide_target(src_enc)) {
        (Some((from, to)), Some(_))
            if from
                .strip_prefix(src_enc.name())
                .is_some_and(|order| matches!(order, "BE" | "LE")) =>
        {
            Some(ErrMeta {
                stage: Some((src_enc.name().to_string(), to.clone())),
                ..meta.clone()
            })
        }
        _ => None,
    };
    let meta = renamed.as_ref().unwrap_or(meta);
    let error = is_error.then(|| {
        let decode_stage =
            !matches!(result, StreamConvertResult::UndefinedConversion) || meta.decode_stage;
        let (stage_src, stage_dst) = meta
            .stage
            .clone()
            .unwrap_or_else(|| error_stage_names(src_enc, dst_enc, decode_stage));
        let stream = ConverterError {
            message: conversion_error_message(result, meta, src_enc, dst_enc),
            stage_src,
            stage_dst,
            error_bytes: meta.error_bytes.clone(),
            readagain_bytes: meta.readagain_bytes.clone(),
        };
        if matches!(result, StreamConvertResult::UndefinedConversion)
            && meta.decode_stage
            && let Some(((stage_src, stage_dst), message)) =
                source_cell_refusal(&meta.error_bytes, src_enc, dst_enc)
        {
            ConverterError {
                message,
                stage_src,
                stage_dst,
                ..stream
            }
        } else if matches!(result, StreamConvertResult::UndefinedConversion) {
            undefined_as_the_conversion_words_it(store, &stream, src_enc, dst_enc).unwrap_or(stream)
        } else {
            stream
        }
    });
    let msg = error.as_ref().map(|e| e.message.clone());
    // Read-again buffer, for `#putback`.
    recv.set_readagain(
        if matches!(result, StreamConvertResult::InvalidByteSequence) {
            meta.source_readagain().to_vec()
        } else {
            vec![]
        },
    );
    recv.set_outcome(ConverterOutcome { result, error });
    msg
}

/// Materialise the stored last-error data into a fresh exception
/// object with the attribute ivars set.
fn build_last_error_object(vm: &mut Executor, globals: &mut Globals, recv: Converter) -> Value {
    let Some(err) = recv
        .outcome()
        .and_then(|o| o.error.as_ref().map(|e| (o.result, e.clone())))
    else {
        return Value::nil();
    };
    let (kind, err) = err;
    let msg = err.message;
    let class_name = if matches!(kind, StreamConvertResult::UndefinedConversion) {
        "UndefinedConversionError"
    } else {
        "InvalidByteSequenceError"
    };
    let Some(enc_const) = globals
        .store
        .get_constant_noautoload(OBJECT_CLASS, IdentId::ENCODING)
    else {
        return Value::nil();
    };
    let Some(cls) = globals
        .store
        .get_constant_noautoload(enc_const.as_class_id(), IdentId::get_id(class_name))
    else {
        return Value::nil();
    };
    let obj = Value::new_exception_from(msg, cls.as_class_id());
    // Every attribute below is a freshly built String, so the object
    // has to be rooted across them: it is reachable from nothing else
    // until it is returned.
    let temp = vm.temp_len();
    vm.temp_push(obj);
    let _ = globals.store.set_ivar(
        obj,
        IdentId::get_id("/error_bytes"),
        binary_string(&err.error_bytes),
    );
    // CRuby reports "no read-again bytes" as nil, not as an empty
    // String (the `primitive_errinfo` tuple still says "").
    let readagain = if err.readagain_bytes.is_empty() {
        Value::nil()
    } else {
        binary_string(&err.readagain_bytes)
    };
    let _ = globals
        .store
        .set_ivar(obj, IdentId::get_id("/readagain_bytes"), readagain);
    let incomplete = matches!(kind, StreamConvertResult::IncompleteInput);
    let _ = globals.store.set_ivar(
        obj,
        IdentId::get_id("/incomplete_input"),
        Value::bool(incomplete),
    );
    let _ = globals.store.set_ivar(
        obj,
        IdentId::get_id("/source_encoding_name"),
        Value::string(err.stage_src.clone()),
    );
    let _ = globals.store.set_ivar(
        obj,
        IdentId::get_id("/destination_encoding_name"),
        Value::string(err.stage_dst),
    );
    // `UndefinedConversionError#error_char`: the offending character,
    // which is the error bytes in the encoding the failing hop reads
    // (`UTF8-KDDI` for a character the hop into
    // stateless-ISO-2022-JP-KDDI refused, #2668).
    if matches!(kind, StreamConvertResult::UndefinedConversion) {
        let enc = crate::value::Encoding::try_from_str(&err.stage_src)
            .unwrap_or(crate::value::Encoding::UTF8);
        let text = Value::string_from_inner(crate::value::RStringInner::from_encoding(
            &err.error_bytes,
            enc,
        ));
        let _ = globals
            .store
            .set_ivar(obj, IdentId::get_id("/error_char"), text);
    }
    vm.temp_clear(temp);
    obj
}

/// Raise the converter's stored last error as a real exception object,
/// so `#error_bytes`, `#readagain_bytes`, `#incomplete_input?` and the
/// encoding accessors are populated — CRuby raises the very object
/// `#last_error` hands back afterwards. Falls back to a plain
/// message-only error if the last-error slot could not be materialised.
fn converter_last_error_raise(
    vm: &mut Executor,
    globals: &mut Globals,
    conv: Converter,
    result: StreamConvertResult,
    msg: String,
) -> MonorubyErr {
    let obj = build_last_error_object(vm, globals, conv);
    if let Some(inner) = obj.is_exception() {
        return MonorubyErr::new_from_exception(inner).with_original(obj);
    }
    if matches!(result, StreamConvertResult::UndefinedConversion) {
        MonorubyErr::undefined_conversion_error(&globals.store, msg)
    } else {
        MonorubyErr::invalid_byte_sequence_error(&globals.store, msg)
    }
}

///
/// ### Encoding::Converter#primitive_convert
/// - primitive_convert(src, dst) -> Symbol
/// - primitive_convert(src, dst, dst_offset) -> Symbol
/// - primitive_convert(src, dst, dst_offset, dst_bytesize) -> Symbol
/// - primitive_convert(src, dst, dst_offset, dst_bytesize, opts) -> Symbol
///
/// Streamed sibling of `Encoding::Converter#convert`. Returns one
/// of `:finished`, `:source_buffer_empty`, `:destination_buffer_full`,
/// `:invalid_byte_sequence`, `:undefined_conversion`,
/// `:incomplete_input`. Mutates `src` (drains consumed bytes) and
/// `dst` (writes converted bytes starting at `dst_offset`, capped at
/// `dst_bytesize`). The `opts` hash supports `partial_input:` and
/// `after_output:` (the latter is accepted but ignored — monoruby's
/// stream loop runs to completion in one call rather than yielding
/// after each character).
///
#[monoruby_builtin]
fn converter_primitive_convert(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    mut src_arg: Value,
    mut dst_arg: Value,
    dst_offset_arg: Option<Value>,
    dst_bytesize_arg: Option<Value>,
    #[kw_rest] opts_arg: Option<Value>,
) -> Result<Value> {
    let mut conv = Converter::new(lfp.self_val());

    // dst must be a writable String — frozen / chilled strings are
    // rejected before we look at the rest of the args.
    if dst_arg.is_rstring_inner().is_none() {
        return Err(MonorubyErr::no_implicit_conversion(
            &globals.store,
            dst_arg,
            STRING_CLASS,
        ));
    }
    dst_arg.ensure_string_mutable(vm, globals)?;

    // Source is allowed to be nil (CRuby treats it as an empty
    // string, which means the call is just a "drain whatever the
    // converter has buffered" with nothing more to push). We don't
    // hold per-call decoder state across `primitive_convert`
    // invocations, so nil + empty src + last=true just yields
    // `:finished` with no output.
    // `is_rstring_inner()` (not `is_str()`) — the source may carry
    // bytes that aren't valid UTF-8 (e.g. partial EUC-JP / SJIS
    // codepoints). `is_str()` would return `None` for those and
    // the spec's `partial_input` tests would TypeError.
    let new_src_bytes: Vec<u8> = if src_arg.is_nil() {
        Vec::new()
    } else {
        src_arg
            .is_rstring_inner()
            .ok_or_else(|| {
                MonorubyErr::no_implicit_conversion(&globals.store, src_arg, STRING_CLASS)
            })?
            .as_bytes()
            .to_vec()
    };
    if !src_arg.is_nil() {
        src_arg.ensure_string_mutable(vm, globals)?;
    }
    // Once the input has ended the converter is done (see below):
    // a later call reads nothing, so it takes nothing out of the
    // converter either.
    let already_finished = conv.finished();
    // The read-again bytes of the last `:invalid_byte_sequence` come
    // first — CRuby keeps them at the head of its input buffer, so
    // `"\xf1abcd"` into ISO-8859-1 stops at `\xF1` with `"a"` read
    // again, and the next call writes `"abcd"` — then the bytes a
    // dst-bytesize cap held back last call, then the new source, so
    // multi-call streaming with `dst_bytesize` works (the spec test
    // "uses the destination byte offset" hits this path).
    // Ahead of them both is what the decoder was holding when the
    // error stopped it — a `UTF8-MAC` cluster read before the run,
    // buffered without being written (#1617). Only an error leaves
    // read-again bytes, and only an error buffers such a hold, so
    // the two never meet on any other path.
    let mut src_bytes: Vec<u8> = if already_finished {
        vec![]
    } else {
        conv.pending().to_vec()
    };
    if !already_finished {
        src_bytes.extend(conv.take_readagain());
    }
    src_bytes.extend_from_slice(&new_src_bytes);

    // Existing dst content (we'll truncate to `dst_offset` and
    // append the new bytes).
    let dst_initial: Vec<u8> = dst_arg
        .is_rstring_inner()
        .map(|s| s.as_bytes().to_vec())
        .unwrap_or_default();

    // Resolve dst_offset. nil → end-of-buffer (append). Default
    // when the arg is omitted is also "end-of-buffer" per the spec
    // (`primitive_convert(src, dst)` writes at the *end*; the
    // mocking-test "uses the destination byte offset" overrides
    // explicitly).
    let dst_offset = match dst_offset_arg {
        None => dst_initial.len(),
        Some(v) if v.is_nil() => dst_initial.len(),
        Some(v) => match v.coerce_to_integer(vm, globals)? {
            crate::value::IntegerBase::Fixnum(n) if n >= 0 => n as usize,
            _ => {
                return Err(MonorubyErr::argumenterr(
                    "negative or too-large integer".to_string(),
                ));
            }
        },
    };
    if dst_offset > dst_initial.len() {
        return Err(MonorubyErr::argumenterr(
            "destination byte offset is greater than bytesize".to_string(),
        ));
    }

    // Resolve dst_bytesize. nil → unlimited.
    let max_dst_bytes = match dst_bytesize_arg {
        None => None,
        Some(v) if v.is_nil() => None,
        Some(v) => Some(match v.coerce_to_integer(vm, globals)? {
            crate::value::IntegerBase::Fixnum(n) if n >= 0 => n as usize,
            _ => {
                return Err(MonorubyErr::argumenterr(
                    "negative or too-large integer".to_string(),
                ));
            }
        }),
    };

    // Resolve `partial_input:` from the options hash. Default false.
    let partial_input = match opts_arg {
        Some(v) if !v.is_nil() => v
            .try_hash_ty()
            .and_then(|h| find_hash_value_for_symbol(&h, "partial_input"))
            .map(|v| !v.is_nil() && v != Value::bool(false))
            .unwrap_or(false),
        _ => false,
    };

    let src_enc = conv.src();
    let dst_enc = conv.dst();
    // What is written is the destination's text; with no destination
    // encoding the String keeps its own.
    let dst_tag = match dst_arg.is_rstring_inner() {
        Some(s) if conv.is_bare() => s.encoding(),
        _ => dst_enc,
    };
    // What is left in the caller's source keeps the tag the caller
    // gave it: the converter reads the bytes as its own source
    // encoding, but never re-tags the String (#1424).
    let src_tag = match src_arg.is_rstring_inner() {
        Some(s) => s.encoding(),
        None => src_enc,
    };
    // The endianness-less dummies carry a BOM the stream shows once:
    // read off the source here and remembered, written to the
    // destination ahead of the first character it emits (#1576).
    let src_stream = converter_resolve_src_bom(&mut conv, src_enc, &src_bytes);
    let dst_stream = dummy_wide_target(dst_enc).unwrap_or(dst_enc);

    // Output the last call's cap held back mid-character goes out
    // first, before anything new is converted, and counts against
    // this call's cap (#1532). If it fills the destination on its
    // own the call stops there having read nothing — and the stream
    // is not over, so the end-of-input check below is skipped with
    // it.
    let pending_out: Vec<u8> = conv.pending_out().to_vec();
    let (held_out, still_held) = match max_dst_bytes {
        Some(max) if pending_out.len() > max => {
            (pending_out[..max].to_vec(), pending_out[max..].to_vec())
        }
        _ => (pending_out, vec![]),
    };
    if !still_held.is_empty() {
        conv.set_pending_out(still_held);
        let mut new_dst_bytes = dst_initial[..dst_offset].to_vec();
        new_dst_bytes.extend_from_slice(&held_out);
        let new_dst = crate::value::RStringInner::from_encoding_scanned(&new_dst_bytes, dst_tag);
        dst_arg.replace_with_inner(new_dst);
        let result = StreamConvertResult::DestinationBufferFull;
        store_conversion_outcome(
            &globals.store,
            &mut conv,
            result,
            &ErrMeta::default(),
            src_enc,
            dst_enc,
        );
        return Ok(Value::symbol_from_str(result.symbol_name()));
    }
    conv.set_pending_out(vec![]);
    // An error a capped destination kept back is this call's answer,
    // now that everything in front of it has been written (a
    // decorated converter only: it converts ahead of its output).
    if let Some((result, meta)) = conv.take_deferred() {
        let mut new_dst_bytes = dst_initial[..dst_offset].to_vec();
        new_dst_bytes.extend_from_slice(&held_out);
        let new_dst = crate::value::RStringInner::from_encoding_scanned(&new_dst_bytes, dst_tag);
        dst_arg.replace_with_inner(new_dst);
        store_conversion_outcome(&globals.store, &mut conv, result, &meta, src_enc, dst_enc);
        return Ok(Value::symbol_from_str(result.symbol_name()));
    }
    // Whatever it took is off this call's allowance.
    let max_dst_bytes = max_dst_bytes.map(|m| m - held_out.len());
    let wrote_held = !held_out.is_empty();
    // Decorators run over the converted text (#2682). Such a
    // converter reads all it is given and holds back the output a
    // `dst_bytesize` cap has no room for, where CRuby stops reading a
    // character or so past what it wrote: the destination and the
    // answers come out the same, what is left in `src` after a
    // `:destination_buffer_full` does not.
    let deco = Decorators::of(&conv, dst_stream);

    // A call that brings no source of its own says the input has
    // ended, unless `partial_input:` says more is merely not here
    // yet — `nil` and `""` alike, which is how CRuby's
    // `rb_econv_convert` reads an empty final chunk. Once that has
    // happened the converter is done: every later call answers
    // `:finished` having converted nothing, and `#convert` raises
    // (#1537). `#finish` sets the same flag.
    // The *caller's* source, not the pending buffer: bytes held back
    // by an earlier `dst_bytesize` cap are still converted by the
    // call that ends the stream.
    let no_more_input = src_arg.is_nil() || new_src_bytes.is_empty();

    let mut conv_opts = converter_transcode_opts(&globals.store, &mut conv);
    conv_opts.iso_state = conv.iso_state();
    let owed_error = conv.iso_state().owes_error();
    let (result, src_consumed, out_bytes, meta) = if already_finished {
        // An error ended the input before the decorators were told
        // of its end: the closing quote, a held CR, are still owed.
        let mut out = Vec::new();
        if let Some(deco) = &deco {
            let mut st = conv.decorators();
            deco.close(&mut st, &mut out);
            conv.set_decorators(st);
        }
        (StreamConvertResult::Finished, 0, out, ErrMeta::default())
    } else {
        // The destination's BOM takes its bytes out of this call's
        // allowance before anything is converted into it.
        let bom_owed = if converter_dst_bom_owed(&mut conv, dst_enc) {
            converter_dst_bom(dst_enc).len()
        } else {
            0
        };
        let stream_cap = max_dst_bytes.map(|m| m.saturating_sub(bom_owed));
        match &deco {
            Some(deco) => decorated_stream(
                &mut conv,
                deco,
                &src_bytes,
                src_stream,
                dst_stream,
                if deco.decorates() { None } else { stream_cap },
                partial_input,
                !partial_input,
                &conv_opts,
                &globals.store,
            ),
            None => stream_convert(
                &src_bytes,
                src_stream,
                dst_stream,
                stream_cap,
                partial_input,
                &conv_opts,
                &globals.store,
            ),
        }
    };
    // From here on only a converter that converted ahead of its
    // destination is different.
    let deco = deco.filter(Decorators::decorates);
    if !already_finished {
        conv.set_iso_state(meta.iso_state_out);
        converter_note_late_bom(&mut conv, src_enc, &src_bytes, src_consumed);
    }
    // An ISO-2022-JP writer that closed the stream and could not fit
    // all of it: what is held ends in its `ESC ( B`.
    let closing = b"\x1b(B";
    if deco.is_none()
        && !partial_input
        && matches!(result, StreamConvertResult::DestinationBufferFull)
        && meta.iso_state_out.write.is_none()
        && !meta.dst_full_out.is_empty()
        && [out_bytes.as_slice(), meta.dst_full_out.as_slice()]
            .concat()
            .ends_with(closing)
        && crate::value::transcode::jis_wrapper(dst_stream).is_some()
    {
        conv.set_close_held();
    }
    // The call that writes the last of it has nothing left to close:
    // the writer's "one more call" for a destination filled to the
    // byte is for a close it has not tried yet (#2901).
    let result = if matches!(result, StreamConvertResult::DestinationBufferFull)
        && wrote_held
        && out_bytes.is_empty()
        && meta.dst_full_out.is_empty()
        && src_bytes.is_empty()
        && conv.take_close_held()
    {
        StreamConvertResult::Finished
    } else {
        result
    };
    // The BOM goes in front of the first output there is, and is
    // itself output: a cap too small to hold it writes what fits and
    // holds the rest for the next call, the way a character's bytes
    // are held (#1532). Without that a cap of three bytes against a
    // four-byte BOM wrote nothing at all, and a caller looping to
    // `:finished` never got there (#1576).
    let mut bom_overflow: Vec<u8> = vec![];
    // A cap that left no room for a character left none for the BOM
    // either, and that call is still the one the BOM belongs to.
    let emits =
        !out_bytes.is_empty() || matches!(result, StreamConvertResult::DestinationBufferFull);
    let out_bytes = if !emits {
        out_bytes
    } else {
        let mut with_bom = converter_take_dst_bom(&mut conv, dst_enc);
        with_bom.extend_from_slice(&out_bytes);
        with_bom
    };
    let out_bytes = match max_dst_bytes {
        Some(max) if out_bytes.len() > max => {
            bom_overflow = out_bytes[max..].to_vec();
            out_bytes[..max].to_vec()
        }
        _ => out_bytes,
    };
    // What the conversion answered decides what becomes of `src`; a
    // decorated converter whose output did not fit answers
    // `:destination_buffer_full` in its place, and an error among it
    // waits for the call that has written everything before it.
    let converted = result;
    // So does the one stream that knows no cap (a replacement between
    // two ISO-2022-JP encodings): what it wrote past it is not lost.
    let ahead = deco.is_some() || !matches!(result, StreamConvertResult::DestinationBufferFull);
    let (result, meta) = if ahead && !bom_overflow.is_empty() {
        conv.set_pending_out(bom_overflow.clone());
        let hold_src = meta.hold_src.clone();
        if matches!(
            result,
            StreamConvertResult::InvalidByteSequence
                | StreamConvertResult::UndefinedConversion
                | StreamConvertResult::IncompleteInput
        ) {
            let meta = ErrMeta {
                hold_src: vec![],
                ..meta
            };
            conv.set_deferred(result, meta);
        }
        (
            StreamConvertResult::DestinationBufferFull,
            ErrMeta {
                hold_src,
                ..ErrMeta::default()
            },
        )
    } else {
        (result, meta)
    };
    let converted = if deco.is_some() { converted } else { result };
    // A transcoder that has something to do at the end of the input
    // (`universal_newline`, the ISO-2022-JP writers) asks for room in
    // the destination before it does it: when it then has nothing to
    // write, the call that filled the destination to the byte
    // answers `:destination_buffer_full`, and the next one
    // `:finished`.
    let result = if !partial_input
        && matches!(result, StreamConvertResult::Finished)
        && deco.is_some_and(|d| d.ends_with_a_step())
        && max_dst_bytes == Some(out_bytes.len())
        && (wrote_held || !out_bytes.is_empty())
        && !conv.decorators().close_wrote
    {
        StreamConvertResult::DestinationBufferFull
    } else {
        result
    };
    // What the call reports, and whether it closes the stream.
    //
    // `partial_input: true` never finishes: the chunk is converted
    // whole, but more may follow, so a run that reached the end of it
    // is `:source_buffer_empty` — with input of its own as much as
    // without (#1589). An error it ran into is still the answer.
    //
    // Without it the call is the last: the converter is done once
    // it has read everything it was given — whether the caller said
    // so with an empty source or the run simply finished — and every
    // later call answers `:finished` having converted nothing.
    let result = if already_finished {
        result
    } else if partial_input {
        match result {
            StreamConvertResult::Finished => StreamConvertResult::SourceBufferEmpty,
            other => other,
        }
    } else {
        if no_more_input || matches!(result, StreamConvertResult::Finished) {
            conv.set_finished();
        }
        result
    };

    // After-call mutation rules (CRuby observed behaviour):
    //
    //   - `:invalid_byte_sequence` / `:undefined_conversion`:
    //     bytes after the error point stay in the user's
    //     `src_arg`. The bytes up to and including the error are
    //     consumed (and visible via `primitive_errinfo`); they're
    //     also the offset of the user's "putback" via
    //     `Encoding::Converter#putback`, but we don't yet support
    //     that. Don't promote anything to the pending buffer —
    //     only clean transient buffer-full / partial-input
    //     interruptions are buffered.
    //   - `:destination_buffer_full`: the bytes the destination
    //     had no room for stay in `src_arg` too. CRuby reads one
    //     character further than it writes and buffers *that
    //     character's output*; we have no output buffer, so that
    //     one character's source bytes go to the pending buffer
    //     and are re-converted next call, which leaves `src_arg`
    //     holding exactly what CRuby leaves there (#1511).
    //   - everything else (`:finished`, `:source_buffer_empty`,
    //     `:incomplete_input`): `src_arg` is cleared completely,
    //     and any tail (`src_bytes[src_consumed..]`) goes into the
    //     per-converter pending buffer for the next call.
    let leave_remaining_in_src = matches!(
        converted,
        StreamConvertResult::InvalidByteSequence
            | StreamConvertResult::UndefinedConversion
            | StreamConvertResult::DestinationBufferFull
    );
    if already_finished {
        // Neither `src` nor the pending buffer is touched — this call
        // read nothing.
    } else if leave_remaining_in_src {
        // How much of the source this call took but did not write.
        // Only a capped destination has any (an error result stops
        // before the offending character rather than reading past
        // it), and it must be held for the next call or its
        // conversion is lost.
        // A `UTF8-MAC` source holds its trailing cluster for the
        // composition the next chunk may complete. Those bytes have
        // been read, so they belong with what this call buffers and
        // not in `src` — CRuby leaves nothing of them there either
        // (#1576).
        let read_ahead = if matches!(converted, StreamConvertResult::DestinationBufferFull) {
            (meta.dst_full_extra + mac_held_len(src_stream, &src_bytes[src_consumed..]))
                .min(src_bytes.len() - src_consumed)
        } else {
            0
        };
        // The character the cap stopped at has been converted and
        // what did not fit is held as *output*, so its source must
        // not also be held as input or it converts twice (#1532).
        let converted_ahead = !meta.dst_full_out.is_empty();
        if converted_ahead || !bom_overflow.is_empty() {
            let mut held = bom_overflow.clone();
            held.extend_from_slice(&meta.dst_full_out);
            conv.set_pending_out(held);
        }
        // With no `src` to leave them in (the caller passed `nil`)
        // everything a capped destination held back has to be
        // buffered instead, or it is lost. An error result buffers
        // nothing either way: the converter cannot make progress on
        // those bytes without the caller's intervention.
        //
        // What an earlier call had taken out of `src` does not go back
        // into it either: it stays the converter's.
        let split = if owed_error {
            // While a later transcoder reported what it read again, the
            // first one has read on, by a character.
            wrapper_unit_len(src_stream, &src_bytes, conv.iso_state())
                .max(src_bytes.len() - new_src_bytes.len())
        } else if !src_arg.is_nil() {
            (src_consumed + read_ahead).max(src_bytes.len() - new_src_bytes.len())
        } else if matches!(converted, StreamConvertResult::DestinationBufferFull) {
            src_bytes.len()
        } else {
            src_consumed
        };
        // Its output is held instead, so the bytes of the character
        // already converted are not buffered again — but only those.
        // The cluster a `UTF8-MAC` source is holding for a composition
        // is read ahead *without* being converted, so it belongs in
        // the buffer: skipping the whole of `split` here dropped it,
        // and `"abcd"` in `UTF8-MAC` came back through a two-byte
        // destination as `"abd"` (#1577).
        let converted_ahead_len = if converted_ahead {
            meta.dst_full_extra.min(src_bytes.len() - src_consumed)
        } else {
            0
        };
        let buffered_from = (src_consumed + converted_ahead_len).min(split);
        // What the decoder read and still holds goes first: it was
        // taken out of `src` before the error and is read again
        // ahead of the read-again bytes (#1617).
        let mut buffered: Vec<u8> = meta.hold_src.clone();
        buffered.extend_from_slice(&src_bytes[buffered_from..split]);
        // Put bytes after the error back into `src_arg`. Pending
        // buffer otherwise drops — the converter has nothing it
        // could write next call without more user input.
        let leftover: Vec<u8> = src_bytes[split..].to_vec();
        if !src_arg.is_nil() {
            let new_src = crate::value::RStringInner::from_encoding_scanned(&leftover, src_tag);
            src_arg.replace_with_inner(new_src);
        }
        if !buffered.is_empty() || meta.iso_state_out.owes_error() {
            conv.reopen();
        }
        conv.set_pending(buffered);
    } else {
        // Clear src and stash the unconverted tail (if any) in
        // pending for the next call. An `:incomplete_input` answer
        // has *reported* that tail — it is the error's bytes, and
        // CRuby drops them from its buffer with the report — so
        // nothing is held: the next `#convert` starts afresh rather
        // than gluing them onto its argument.
        let mut pending_after: Vec<u8> = meta.hold_src.clone();
        if !matches!(converted, StreamConvertResult::IncompleteInput) {
            pending_after.extend_from_slice(&src_bytes[src_consumed..]);
        }
        if !src_arg.is_nil() {
            let cleared = crate::value::RStringInner::from_encoding_scanned(b"", src_tag);
            src_arg.replace_with_inner(cleared);
        }
        conv.set_pending(pending_after);
    }

    // An ISO-2022-JP writer a cap stopped has its end still to come,
    // and one an error stopped in a designation the escape that ends
    // it.
    if !already_finished
        && (matches!(result, StreamConvertResult::DestinationBufferFull)
            || (!matches!(result, StreamConvertResult::Finished)
                && meta.iso_state_out.write.is_some()))
        && jis_wrapper(dst_stream).is_some()
    {
        conv.reopen();
    }

    // Mutate dst: truncate to dst_offset, append converted bytes,
    // tag with destination encoding (CRuby always re-tags dst on
    // a primitive_convert call, success or failure).
    let mut new_dst_bytes = dst_initial[..dst_offset].to_vec();
    new_dst_bytes.extend_from_slice(&held_out);
    new_dst_bytes.extend_from_slice(&out_bytes);
    let new_dst = crate::value::RStringInner::from_encoding_scanned(&new_dst_bytes, dst_tag);
    dst_arg.replace_with_inner(new_dst);

    // Record errinfo / read-again / last-error state.
    store_conversion_outcome(&globals.store, &mut conv, result, &meta, src_enc, dst_enc);

    Ok(Value::symbol_from_str(result.symbol_name()))
}

///
/// ### Encoding::Converter#primitive_errinfo
/// - primitive_errinfo -> [Symbol, String, String, String, String]
///
/// CRuby returns the last `primitive_convert` status as a 5-tuple
/// `[result, src_enc, dst_enc, error_bytes, readagain_bytes]`.
/// `primitive_convert` stashes the latest result here so callers
/// can read the 5-tuple back out:
///   `[result, src_enc_name, dst_enc_name, error_bytes, readagain_bytes]`
/// We default to `[:source_buffer_empty, "", "", "", ""]` (CRuby's
/// "nothing pending" form) when no `primitive_convert` has run yet.
///
#[monoruby_builtin]
fn converter_primitive_errinfo(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let recv = lfp.self_val();
    // No `primitive_convert` has run yet — CRuby's "nothing
    // pending" form is `[:source_buffer_empty, nil, nil, nil, nil]`.
    let Some(outcome) = recv.as_converter_inner().outcome() else {
        return Ok(Value::array_from_iter(
            [
                Value::symbol_from_str("source_buffer_empty"),
                Value::nil(),
                Value::nil(),
                Value::nil(),
                Value::nil(),
            ]
            .into_iter(),
        ));
    };
    let result = Value::symbol_from_str(outcome.result.symbol_name());
    let tuple = match &outcome.error {
        Some(e) => [
            result,
            Value::string(e.stage_src.clone()),
            Value::string(e.stage_dst.clone()),
            binary_string(&e.error_bytes),
            binary_string(&e.readagain_bytes),
        ],
        None => [
            result,
            Value::nil(),
            Value::nil(),
            Value::nil(),
            Value::nil(),
        ],
    };
    Ok(Value::array_from_iter(tuple.into_iter()))
}

///
/// ### Encoding::Converter#last_error
/// - last_error -> Exception | nil
///
/// Returns the most recent conversion error as a fresh exception
/// object (with `error_bytes` / `readagain_bytes` /
/// `incomplete_input?` readable), or `nil` when the last outcome was
/// not an error.
///
#[monoruby_builtin]
fn converter_last_error(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(build_last_error_object(
        vm,
        globals,
        Converter::new(lfp.self_val()),
    ))
}

///
/// ### Encoding::Converter#putback
/// - putback -> String
/// - putback(max_numbytes) -> String
///
/// Returns (and drains) the read-again bytes buffered by an
/// `:invalid_byte_sequence` outcome, tagged with the converter's
/// source encoding. With an integer argument, at most that many
/// bytes are returned.
///
#[monoruby_builtin]
fn converter_putback(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let mut conv = Converter::new(lfp.self_val());
    let buffered: Vec<u8> = conv.readagain().to_vec();
    let take = match arg0 {
        Some(v) if !v.is_nil() => {
            (v.coerce_to_int_i64(vm, globals)?.max(0) as usize).min(buffered.len())
        }
        _ => buffered.len(),
    };
    let (out, rest) = buffered.split_at(take);
    conv.set_readagain(rest.to_vec());
    let src_enc = conv.src();
    let mut s = crate::value::RStringInner::from_encoding_scanned(out, src_enc);
    s.set_encoding(src_enc);
    Ok(Value::string_from_inner(s))
}

///
/// ### Encoding::Converter#==
/// - == other -> bool
///
/// Two converters compare equal when they were opened alike: the same
/// encodings, options, replacement and steps. `nil` for anything that
/// is no converter.
///
#[monoruby_builtin]
fn converter_eq(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let lhs = Converter::new(lfp.self_val());
    if arg0.ty() != Some(ObjTy::CONVERTER) {
        return Ok(Value::nil());
    }
    let rhs = Converter::new(arg0);
    let same = lhs.src() == rhs.src()
        && lhs.dst() == rhs.dst()
        && lhs.is_bare() == rhs.is_bare()
        && lhs.open_flags() == rhs.open_flags()
        && lhs.replacement() == rhs.replacement()
        && conversion_steps(&lhs) == conversion_steps(&rhs);
    Ok(Value::bool(same))
}

/// CRuby's `rb_econv_asciicompat_encoding`: the ASCII-compatible
/// encoding a converter (and a write stream) goes through on the way to
/// `enc` — the source of the one transcoder CRuby registers as an
/// "asciicompat encoder" for it. `None` for every other encoding.
pub(crate) fn asciicompat_encoding_of(enc: crate::value::Encoding) -> Option<&'static str> {
    Some(match enc.name() {
        "UTF-16BE" | "UTF-16LE" | "UTF-32BE" | "UTF-32LE" | "UTF-16" | "UTF-32" | "CESU-8" => {
            "UTF-8"
        }
        "ISO-2022-JP" => "stateless-ISO-2022-JP",
        "ISO-2022-JP-KDDI" => "stateless-ISO-2022-JP-KDDI",
        "CP50220" | "CP50221" => "CP51932",
        "IBM037" => "ISO-8859-1",
        _ => return None,
    })
}

///
/// ### Encoding::Converter.asciicompat_encoding
/// - asciicompat_encoding(enc) -> Encoding | nil
///
/// Maps a non-ASCII-compatible / dummy encoding to its
/// ASCII-compatible counterpart (the encoding CRuby would internally
/// pivot through): [`asciicompat_encoding_of`]. `nil` for every other
/// encoding, and for a name that is no encoding's.
///
#[monoruby_builtin]
fn converter_asciicompat_encoding(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    // Encoding objects as well as names; a name is looked up as CRuby's
    // `enc_arg` does, so an alias counts.
    let Some(partner) = resolve_enc_label(vm, globals, arg)?
        .ok()
        .and_then(encoding_from_canonical_name)
        .and_then(asciicompat_encoding_of)
    else {
        return Ok(Value::nil());
    };
    vm.invoke_method_inner(
        globals,
        IdentId::get_id("find"),
        globals
            .store
            .get_constant_noautoload(OBJECT_CLASS, IdentId::ENCODING)
            .unwrap(),
        &[Value::string_from_str(partner)],
        None,
        None,
    )
}

///
/// ### Encoding::Converter.search_convpath
/// - search_convpath(src, dst) -> Array
///
/// Returns the list of encoding pairs the converter would walk
/// through. monoruby's transcoder has no such steps of its own, so the
/// answer is CRuby's path between the two (`transcode::econv_path`,
/// its search over the transcoders CRuby has). Pairs
/// `Encoding::Converter.new` would reject raise
/// `ConverterNotFoundError`, mirroring CRuby.
///
#[monoruby_builtin]
fn converter_search_convpath(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // The optional third argument / kwargs carry decorator options
    // (the kwargs hash may land in either trailing slot); they are
    // read before the encodings, as in `econv_args`.
    let ecflags = econv_opts(
        (2..=3)
            .filter_map(|i| lfp.try_arg(i))
            .find_map(|v| v.try_hash_ty()),
    )?;
    let decorators = ecflags & ECONV_DECORATORS;
    let (src, dst) = resolve_converter_pair(
        vm,
        globals,
        ConverterSrc::Given(lfp.arg(0)),
        lfp.arg(1),
        false,
        decorators,
    )?;
    // No transcoder leads from an encoding to itself, with or without
    // a decorator: the same refusal as `Converter.new`'s (#2901).
    if src.name() == dst.name() {
        return Err(converter_not_found_named(
            &globals.store,
            src.name(),
            dst.name(),
            decorators,
        ));
    }
    validate_converter_pair(src, dst, decorators, &globals.store)?;
    Ok(convpath_value(
        globals,
        &steps_between(src, dst, decorators),
    ))
}

/// The decorators as steps of a path, in the order `decorator_names`
/// lists them.
const DECORATOR_STEPS: [(i64, &str); 7] = [
    (ECONV_XML_TEXT, "xml_text_escape"),
    (ECONV_XML_ATTR_CONTENT, "xml_attr_content_escape"),
    (ECONV_XML_ATTR_QUOTE, "xml_attr_quote"),
    (ECONV_CRLF_NEWLINE, "crlf_newline"),
    (ECONV_CR_NEWLINE, "cr_newline"),
    (ECONV_LF_NEWLINE, "lf_newline"),
    (ECONV_UNIVERSAL_NEWLINE, "universal_newline"),
];

/// The steps from `src` to `dst` (none between an encoding and itself)
/// with `decorators`.
///
/// The hops are CRuby's own search over its transcoders: most pairs
/// pivot through UTF-8, the JIS family and the carriers reach it
/// through each other, and a few pairs have a transcoder that saves the
/// pivot (#1609, #1460, #2668). A pair it has no path for has been
/// refused before this.
fn steps_between(
    src: crate::value::Encoding,
    dst: crate::value::Encoding,
    decorators: i64,
) -> Vec<ConvStep> {
    let chain = econv_path(src, dst).unwrap_or_default();
    let mut steps: Vec<ConvStep> = chain
        .windows(2)
        .map(|pair| ConvStep::Hop(pair[0], pair[1]))
        .collect();
    // A decorator rewrites ASCII characters, so it has to run while the
    // text is still ASCII-compatible. CRuby puts it *before* the hop
    // that writes an ASCII-incompatible destination — the escape
    // sequences of ISO-2022-JP, the code units of UTF-16 — and after
    // everything otherwise (`rb_econv_decorate_at_last`). Its transcoder
    // to CESU-8 is declared as one of the former.
    let cesu_8 = Encoding::NamedByte(crate::value::CESU_8);
    let at = if dst.is_ascii_compatible() && dst != cesu_8 {
        steps.len()
    } else {
        steps.len().saturating_sub(1)
    };
    steps.splice(
        at..at,
        DECORATOR_STEPS
            .iter()
            .filter(|(bit, _)| decorators & bit != 0)
            .map(|(bit, _)| ConvStep::Decorator(*bit)),
    );
    steps
}

/// The steps of a converter: the path it was given, or the one its
/// encodings and decorators lead to.
fn conversion_steps(conv: &ConverterInner) -> Vec<ConvStep> {
    match conv.path() {
        Some(path) => path.to_vec(),
        None => steps_between(conv.src(), conv.dst(), conv.flags().decorators()),
    }
}

/// `steps` as CRuby reports a path: a pair of encodings per hop, the
/// name of a decorator.
fn convpath_value(globals: &Globals, steps: &[ConvStep]) -> Value {
    Value::array_from_iter(steps.iter().map(|step| {
        match step {
            ConvStep::Hop(src, dst) => {
                Value::array2(encoding_value(globals, *src), encoding_value(globals, *dst))
            }
            ConvStep::Decorator(bit) => Value::string_from_str(
                DECORATOR_STEPS
                    .iter()
                    .find(|(b, _)| b == bit)
                    .map_or("", |(_, name)| name),
            ),
        }
    }))
}

///
/// ### Encoding::Converter#convpath
/// - convpath -> Array
///
#[monoruby_builtin]
fn converter_convpath(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let recv = lfp.self_val();
    let steps = conversion_steps(recv.as_converter_inner());
    Ok(convpath_value(globals, &steps))
}

///
/// ### Encoding.default_internal=
/// - default_internal = enc -> enc
///
/// [https://docs.ruby-lang.org/ja/latest/method/Encoding/s/default_internal=3d.html]
#[monoruby_builtin]
fn enc_set_default_internal(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    val: Value,
) -> Result<Value> {
    let enc_val = if val.is_nil() {
        Value::nil()
    } else {
        resolve_default_encoding_arg(vm, globals, lfp.self_val(), val)?
    };
    globals.set_gvar(IdentId::GVAR_DEFAULT_INTERNAL, enc_val);
    refresh_inspect_escape(globals);
    Ok(enc_val)
}

/// The locale's character map — `nl_langinfo(CODESET)` under the
/// locale the environment selects, which is exactly what CRuby reports.
///
/// Derived once, because CRuby reads the codeset when it calls
/// `setlocale` at startup and never looks at `ENV` again — ruby/spec
/// checks that assigning `ENV['LC_ALL']` in a running process does
/// *not* move `Encoding.locale_charmap`. [`Globals::new`] forces that
/// one derivation at startup, before any thread or extension could be
/// running.
///
/// The system is asked rather than the variables parsed, because the
/// two disagree: a `LANG` naming a locale the machine does not have
/// generated (`en_US.UTF-8` on a container carrying only `C.UTF-8`)
/// leaves `setlocale` on `C`, and CRuby then reports `ANSI_X3.4-1968`
/// where reading the name alone says `UTF-8`. The codeset's spelling is
/// the platform's too — glibc's `ANSI_X3.4-1968` is macOS's `US-ASCII`,
/// and both name US-ASCII to [`Encoding.find`](enc_find).
pub(super) fn locale_charmap_str() -> &'static str {
    static CHARMAP: std::sync::OnceLock<String> = std::sync::OnceLock::new();
    CHARMAP.get_or_init(system_locale_charmap).as_str()
}

/// `nl_langinfo(CODESET)` for the environment's locale, without
/// touching the process's own: `newlocale` builds a throwaway
/// `LC_CTYPE` locale from the environment and `nl_langinfo_l` reads
/// the codeset out of it. CRuby installs that locale process-wide
/// (`setlocale(LC_CTYPE, "")`), which we deliberately do not — the
/// answer is the same, and the C libraries linked into the extensions
/// (libxml2, SQLite) keep the `C` locale they have always had.
///
/// A locale the system cannot provide makes `newlocale` fail, which is
/// the `setlocale` failure CRuby falls back to `C` from, so we ask for
/// `C` in turn.
#[cfg(unix)]
fn system_locale_charmap() -> String {
    // `nl_langinfo_l` is POSIX.1-2008 and present on both platforms,
    // but the `libc` crate declares it only for Linux.
    unsafe extern "C" {
        fn nl_langinfo_l(item: libc::nl_item, locale: libc::locale_t) -> *mut std::ffi::c_char;
    }

    fn codeset_of(name: &std::ffi::CStr) -> Option<String> {
        // SAFETY: `newlocale` allocates a locale object we own and
        // never install, so nothing else in the process can observe or
        // free it; the `nl_langinfo_l` result points into that object
        // and is copied before `freelocale` invalidates it.
        unsafe {
            let loc = libc::newlocale(libc::LC_CTYPE_MASK, name.as_ptr(), std::ptr::null_mut());
            if loc.is_null() {
                return None;
            }
            let codeset = nl_langinfo_l(libc::CODESET, loc);
            let s = if codeset.is_null() {
                None
            } else {
                Some(
                    std::ffi::CStr::from_ptr(codeset)
                        .to_string_lossy()
                        .into_owned(),
                )
            };
            libc::freelocale(loc);
            s.filter(|s| !s.is_empty())
        }
    }

    codeset_of(c"")
        .or_else(|| codeset_of(c"C"))
        .unwrap_or_else(|| "ANSI_X3.4-1968".to_string())
}

/// Without `nl_langinfo`, read the codeset out of the variables
/// glibc would have consulted: `LC_ALL` > `LC_CTYPE` > `LANG`, an empty
/// variable counting as unset, the codeset being the part after `.`
/// with any `@modifier` stripped, and no locale at all (or `C` /
/// `POSIX`) meaning `ANSI_X3.4-1968`.
#[cfg(not(unix))]
fn system_locale_charmap() -> String {
    let locale = ["LC_ALL", "LC_CTYPE", "LANG"]
        .iter()
        .find_map(|key| std::env::var(key).ok().filter(|v| !v.is_empty()))
        .unwrap_or_default();
    let locale = locale.split('@').next().unwrap_or("");
    match locale.split_once('.') {
        Some((_, codeset)) => {
            let normalized = codeset.replace(['-', '_'], "").to_ascii_lowercase();
            if normalized == "utf8" {
                "UTF-8".to_string()
            } else if normalized == "ascii" || normalized == "usascii" {
                "ANSI_X3.4-1968".to_string()
            } else {
                codeset.to_string()
            }
        }
        None if locale.is_empty() || locale == "C" || locale == "POSIX" => {
            "ANSI_X3.4-1968".to_string()
        }
        None => "UTF-8".to_string(),
    }
}

/// The encoding `Encoding.find("locale")` resolves to, as an
/// [`Encoding`](crate::value::Encoding): CRuby's `rb_locale_encoding()`,
/// for the strings it tags with the locale (environment variables,
/// `SystemCallError` messages). UTF-8 when the charmap names an
/// encoding monoruby does not know, as `Encoding.find("locale")` does.
pub(crate) fn locale_encoding() -> crate::value::Encoding {
    static ENC: std::sync::OnceLock<crate::value::Encoding> = std::sync::OnceLock::new();
    *ENC.get_or_init(|| {
        crate::value::Encoding::try_from_str(locale_charmap_str())
            .unwrap_or(crate::value::Encoding::UTF8)
    })
}

/// The canonical name of the encoding the locale charmap selects, or
/// `None` when it names none monoruby knows. This is the source
/// encoding CRuby gives a `-e` script: a `C` locale makes
/// `ruby -e 'p "\u3044"'` an `invalid multibyte character`, where a
/// UTF-8 one runs it. (`-E` does not move it — that sets the external
/// encoding, not the source's — but `-K` does, and a magic comment in
/// the script wins over both.)
pub fn locale_source_encoding_name() -> Option<&'static str> {
    crate::value::Encoding::try_from_str(locale_charmap_str())
        .ok()
        .map(|enc| enc.name())
}

/// A program argument (an `ARGV` element) as CRuby builds it with
/// `rb_external_str_new_cstr`: the raw bytes, tagged with the default
/// external encoding the process starts with — `external` when `-E` /
/// `-K` named one, else the locale's. Under a US-ASCII external, an
/// argument that is not 7-bit clean becomes ASCII-8BIT instead.
pub fn program_argument_string(bytes: &[u8], external: Option<&str>) -> Value {
    let enc = external
        .and_then(|name| crate::value::Encoding::try_from_str(name).ok())
        .or_else(|| crate::value::Encoding::try_from_str(locale_charmap_str()).ok())
        .unwrap_or(crate::value::Encoding::UTF8);
    let enc = if enc == crate::value::Encoding::UsAscii && !bytes.is_ascii() {
        crate::value::Encoding::Ascii8
    } else {
        enc
    };
    Value::string_from_inner(RStringInner::from_encoding(bytes, enc))
}

/// The encoding `Encoding.find("locale")` answers with: the locale
/// charmap's encoding when we recognise it, else UTF-8.
fn locale_encoding_value(globals: &Globals) -> Value {
    find_encoding_object(globals, locale_charmap_str()).unwrap_or_else(|| {
        let enc_class = encoding_class(globals);
        globals
            .store
            .get_constant_noautoload(enc_class, IdentId::UTF_8)
            .unwrap_or(Value::nil())
    })
}

/// Seed `Encoding.default_external` with the locale's encoding, as
/// CRuby does at startup: `rb_enc_set_default_external` is handed
/// `rb_locale_encoding()`, so a `C` / `POSIX` locale (or none) starts
/// the process on US-ASCII rather than UTF-8. `-E` / `-K` overwrite it
/// from the CLI prelude, and `Encoding.default_external=` from Ruby;
/// nothing can unset it again (`= nil` is an `ArgumentError`), so every
/// later read finds an encoding here and the readers' own UTF-8
/// fallbacks only cover a `Globals` this never ran on.
pub(crate) fn init_default_external(globals: &mut Globals) {
    let v = locale_encoding_value(globals);
    globals.set_gvar(IdentId::GVAR_DEFAULT_EXTERNAL, v);
    // `Encoding.find("filesystem")` needs nothing of its own: it is an
    // alias of `default_external`, which the reference CRuby confirms
    // on both CI platforms — under no locale it answers US-ASCII on
    // macOS just as it does on Linux, so the `__APPLE__` arm of
    // `rb_filesystem_encindex` is not what this Ruby ends up on.
    refresh_inspect_escape(globals);
}

/// Recompute [`Store::inspect_escape`] from the two gvars that decide
/// it. Called from every place either can move: startup, `-E` / `-K`
/// (through `Encoding.default_external=`), `default_internal=`, and the
/// test pin.
fn refresh_inspect_escape(globals: &mut Globals) {
    let enc = inspect_escape_encoding(globals);
    globals.store.set_inspect_escape(enc);
}

/// Pin `Encoding.default_external` to UTF-8 whatever the locale says.
/// Used by [`Globals::new_test`], whose differential partner is spawned
/// with `-E UTF-8` for the same reason: `cargo nextest` runs with no
/// `LANG`, and a locale-derived US-ASCII would have both sides escaping
/// every non-ASCII `#inspect` — reproducible, but not what the tests
/// are about, and it would re-record the whole snapshot oracle. The
/// locale path is covered by `tests/encoding_locale.rs`, which spawns
/// the binary with the environment it wants.
pub(crate) fn set_default_external_utf8(globals: &mut Globals) {
    let enc_class = encoding_class(globals);
    if let Some(utf8) = globals
        .store
        .get_constant_noautoload(enc_class, IdentId::UTF_8)
    {
        globals.set_gvar(IdentId::GVAR_DEFAULT_EXTERNAL, utf8);
    }
    refresh_inspect_escape(globals);
}

///
/// ### Encoding.locale_charmap
/// - locale_charmap -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Encoding/s/locale_charmap.html]
#[monoruby_builtin]
fn enc_locale_charmap(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(Value::string_from_str(locale_charmap_str()))
}

// -------------------------------------------------------
// Instance-method helpers on Encoding::*Error subclasses
// -------------------------------------------------------

/// Read the exception's message via the standard `Exception#message`
/// pipeline. Errors raised by `transcode_bytes_with_opts` have
/// canonical message shapes that the `enc_err_*` accessors below
/// pattern-match against.
fn enc_err_message(globals: &Globals, exc: Value) -> Option<String> {
    exc.is_exception()
        .map(|inner| inner.message().to_string())
        .or_else(|| {
            globals
                .store
                .get_ivar(exc, IdentId::get_id("/message"))
                .and_then(|v| v.is_str().map(|s| s.to_string()))
        })
}

/// Extract `(src_enc_name, dst_enc_name)` from the canonical
/// monoruby-format error messages:
///
/// - `"U+XXXX from SRC to DST"` (UndefinedConversionError)
/// - `"\"\\xXX\" from SRC to DST"`
///   (BINARY → ASCII-compat dest UndefinedConversionError)
/// - `"invalid byte sequence on SRC (SRC → DST)"`
///   (InvalidByteSequenceError)
fn parse_enc_err_pair(msg: &str) -> Option<(String, String)> {
    // `U+AC00 to EUC-JP in conversion from CP949 to UTF-8 to EUC-JP to
    // stateless-ISO-2022-JP`: the hop that gave up is the one whose
    // destination the message names, and its source is the hop before
    // it on the chain — `["UTF-8", "EUC-JP"]`, not the chain's first
    // pair (#1618).
    if let Some((head, chain)) = msg.split_once(" in conversion from ")
        && let Some((_, hop_dst)) = head.rsplit_once(" to ")
    {
        let hops: Vec<&str> = chain.split(" to ").map(str::trim).collect();
        if let Some(i) = hops.iter().skip(1).position(|h| *h == hop_dst.trim()) {
            // The chain spells an encoding as the transcoder *into* it
            // does; the hop's own transcoder can spell its source
            // another way, and DoCoMo's two do: `UTF8-DOCOMO` next to
            // `SJIS-DOCOMO`, `UTF8-DoCoMo` next to anything else.
            // CP5022x's writes `cp51932`, which the next reads as
            // `CP51932` (#2994).
            let src = match (hops[i], hop_dst.trim()) {
                ("cp51932", _) => "CP51932",
                ("UTF8-DoCoMo", "SJIS-DOCOMO") => "UTF8-DOCOMO",
                ("UTF8-DOCOMO", dst) if dst != "SJIS-DOCOMO" => "UTF8-DoCoMo",
                (src, _) => src,
            };
            return Some((src.to_string(), hop_dst.trim().to_string()));
        }
    }
    if let Some(rest) = msg.split_once(" from ").map(|(_, b)| b)
        && let Some((src, rest)) = rest.split_once(" to ")
    {
        // The pivot form names three encodings — `from A to UTF-8 to
        // D` — and the hop that failed is the first one, which is
        // what CRuby's accessors answer. Taking the whole remainder
        // made the destination read "UTF-8 to D".
        let dst = rest.split(" to ").next().unwrap_or(rest);
        return Some((src.trim().to_string(), dst.trim().to_string()));
    }
    if let Some(open) = msg.find('(')
        && let Some(close) = msg.find(')')
        && open < close
    {
        let inner = &msg[open + 1..close];
        if let Some((src, dst)) = inner.split_once(" → ") {
            return Some((src.trim().to_string(), dst.trim().to_string()));
        }
        if let Some((src, dst)) = inner.split_once(" -> ") {
            return Some((src.trim().to_string(), dst.trim().to_string()));
        }
    }
    None
}

#[monoruby_builtin]
fn enc_err_source_encoding_name(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    if let Some(v) = globals
        .store
        .get_ivar(lfp.self_val(), IdentId::get_id("/source_encoding_name"))
        .filter(|v| !v.is_nil())
    {
        return Ok(v);
    }
    if let Some(msg) = enc_err_message(globals, lfp.self_val())
        && let Some((src, _)) = parse_enc_err_pair(&msg)
    {
        return Ok(Value::string(src));
    }
    Ok(Value::string_from_str(""))
}

#[monoruby_builtin]
fn enc_err_destination_encoding_name(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    if let Some(v) = globals
        .store
        .get_ivar(
            lfp.self_val(),
            IdentId::get_id("/destination_encoding_name"),
        )
        .filter(|v| !v.is_nil())
    {
        return Ok(v);
    }
    if let Some(msg) = enc_err_message(globals, lfp.self_val())
        && let Some((_, dst)) = parse_enc_err_pair(&msg)
    {
        return Ok(Value::string(dst));
    }
    Ok(Value::string_from_str(""))
}

/// The `Encoding` object named by one of the `@*_encoding_name` ivars
/// a converter-raised error carries, if it is set and resolvable.
fn enc_err_named_encoding(globals: &Globals, exc: Value, ivar: &str) -> Option<Value> {
    let name = globals
        .store
        .get_ivar(exc, IdentId::get_id(ivar))
        .and_then(|v| v.is_str().map(|s| s.to_string()))?;
    find_encoding_object(globals, &name)
}

#[monoruby_builtin]
fn enc_err_source_encoding(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    if let Some(v) = enc_err_named_encoding(globals, lfp.self_val(), "/source_encoding_name") {
        return Ok(v);
    }
    if let Some(msg) = enc_err_message(globals, lfp.self_val())
        && let Some((src, _)) = parse_enc_err_pair(&msg)
        && let Ok(enc) = crate::value::Encoding::try_from_str(&src)
    {
        return Ok(encoding_value(globals, enc));
    }
    Ok(Value::nil())
}

#[monoruby_builtin]
fn enc_err_destination_encoding(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    if let Some(v) = enc_err_named_encoding(globals, lfp.self_val(), "/destination_encoding_name") {
        return Ok(v);
    }
    if let Some(msg) = enc_err_message(globals, lfp.self_val())
        && let Some((_, dst)) = parse_enc_err_pair(&msg)
        && let Ok(enc) = crate::value::Encoding::try_from_str(&dst)
    {
        return Ok(encoding_value(globals, enc));
    }
    Ok(Value::nil())
}

/// `Encoding::UndefinedConversionError#error_char` — the source
/// character that couldn't be represented in the destination.
/// Parses the leading `U+XXXX ` prefix monoruby formats into
/// `transcode_bytes_with_opts`'s message.
#[monoruby_builtin]
fn enc_err_error_char(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    if let Some(v) = globals
        .store
        .get_ivar(lfp.self_val(), IdentId::get_id("/error_char"))
        .filter(|v| !v.is_nil())
    {
        return Ok(v);
    }
    let Some(msg) = enc_err_message(globals, lfp.self_val()) else {
        return Ok(Value::string_from_str(""));
    };
    if let Some((bytes, enc)) = error_char_of(&msg) {
        return Ok(Value::string_from_inner(
            crate::value::RStringInner::from_encoding(&bytes, enc),
        ));
    }
    Ok(Value::string_from_str(""))
}

/// The bytes a message opens with when it quotes them
/// (`quote_error_bytes`'s rendering, read back).
fn unquote_error_bytes(msg: &str) -> Option<Vec<u8>> {
    let mut it = msg.strip_prefix('"')?.bytes();
    let mut out = vec![];
    loop {
        match it.next()? {
            b'"' => return Some(out),
            b'\\' => match it.next()? {
                b'x' => {
                    let hex = [it.next()?, it.next()?];
                    out.push(u8::from_str_radix(std::str::from_utf8(&hex).ok()?, 16).ok()?);
                }
                b'a' => out.push(0x07),
                b'b' => out.push(0x08),
                b't' => out.push(0x09),
                b'n' => out.push(0x0a),
                b'v' => out.push(0x0b),
                b'f' => out.push(0x0c),
                b'r' => out.push(0x0d),
                b'e' => out.push(0x1b),
                other => out.push(other),
            },
            b => out.push(b),
        }
    }
}

/// `Encoding::InvalidByteSequenceError#incomplete_input?` —
/// whether the error was caused by input ending mid-sequence
/// (a partial leading prefix of a valid sequence) rather than an
/// outright invalid byte.
#[monoruby_builtin]
fn enc_err_incomplete_input_p(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // Converter-produced errors carry the flag as an ivar. Errors
    // raised from `String#encode` &c. are plain messages; classify
    // from the transcoder-generated message shape (CRuby answers
    // false there — string input is always "complete"). A freshly
    // `.new`ed error, whose message matches neither shape, answers
    // nil like CRuby.
    if let Some(v) = globals
        .store
        .get_ivar(lfp.self_val(), IdentId::get_id("/incomplete_input"))
    {
        return Ok(v);
    }
    if let Some(msg) = enc_err_message(globals, lfp.self_val()) {
        if msg.starts_with("incomplete \"") {
            return Ok(Value::bool(true));
        }
        if msg.contains("invalid byte sequence") || msg.contains("\" followed by \"") {
            return Ok(Value::bool(false));
        }
    }
    Ok(Value::nil())
}

///
/// ### Encoding::InvalidByteSequenceError#error_bytes
/// - error_bytes -> String | nil
///
#[monoruby_builtin]
fn enc_err_error_bytes(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(globals
        .store
        .get_ivar(lfp.self_val(), IdentId::get_id("/error_bytes"))
        .unwrap_or(Value::nil()))
}

///
/// ### Encoding::InvalidByteSequenceError#readagain_bytes
/// - readagain_bytes -> String | nil
///
#[monoruby_builtin]
fn enc_err_readagain_bytes(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(globals
        .store
        .get_ivar(lfp.self_val(), IdentId::get_id("/readagain_bytes"))
        .unwrap_or(Value::nil()))
}

///
/// ### Encoding.list
/// - list -> [Encoding]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Encoding/s/list.html]
#[monoruby_builtin]
fn enc_list(_vm: &mut Executor, globals: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // In CRuby's order: an encoding's position here is its index.
    Ok(Value::array_from_iter(
        globals.encoding_list().iter().copied(),
    ))
}

/// CRuby's `ENCODING_LIST_CAPA`: no more encodings than this.
const ENCODING_LIST_CAPA: usize = 256;
/// CRuby's `ENCODING_NAMELEN_MAX`: no longer encoding name than this.
const ENCODING_NAMELEN_MAX: usize = 63;

/// CRuby's `enc_check_addable`: `name` names nothing yet (an encoding,
/// an alias, or one of the names that stand for a setting) and is a
/// valid encoding name.
fn check_encoding_addable(globals: &Globals, name: &str) -> Result<()> {
    if known_encoding_name(globals, name).is_some() || dynamic_alias_object(globals, name).is_some()
    {
        return Err(MonorubyErr::argumenterr(format!(
            "encoding {name} is already registered"
        )));
    }
    if name.len() > ENCODING_NAMELEN_MAX {
        return Err(MonorubyErr::argumenterr(format!(
            "invalid encoding name: {name}"
        )));
    }
    Ok(())
}

/// CRuby's `set_encoding_const`: the `Encoding::<NAME>` constants a new
/// name contributes. A constant that is already there stays.
fn set_encoding_consts(globals: &mut Globals, name: &str, obj: Value) {
    let enc_class = encoding_class(globals);
    for c in encoding_const_names(name) {
        if globals
            .store
            .get_constant_noautoload(enc_class, IdentId::get_id(&c))
            .is_none()
        {
            globals.set_constant_by_str(enc_class, &c, obj);
        }
    }
}

/// `rb_define_dummy_encoding`: a new dummy encoding named `name` (a
/// replica of ASCII-8BIT, flagged dummy), appended to `Encoding.list`
/// and given its constants. Answers its index.
pub(crate) fn define_dummy_encoding(globals: &mut Globals, name: &str) -> Result<usize> {
    check_encoding_addable(globals, name)?;
    let too_many = |globals: &Globals| {
        MonorubyErr::encoding_error_with_store(
            &globals.store,
            format!("too many encoding (> {ENCODING_LIST_CAPA})"),
        )
    };
    if globals.encoding_list().len() >= ENCODING_LIST_CAPA {
        return Err(too_many(globals));
    }
    let Some(enc) = crate::value::define_dynamic_dummy_encoding(name) else {
        return Err(too_many(globals));
    };
    let obj = Value::object(encoding_class(globals));
    globals
        .store
        .set_ivar(
            obj,
            IdentId::_NAME,
            Value::string_usascii_from_str(&format!("#<Encoding:{name} (dummy)>")),
        )
        .unwrap();
    globals
        .store
        .set_ivar(
            obj,
            IdentId::_ENCODING,
            Value::string_usascii_from_str(name),
        )
        .unwrap();
    globals.register_encoding_object(obj, enc);
    globals.cache_encoding_object(enc, obj);
    globals.push_encoding(obj);
    set_encoding_consts(globals, name, obj);
    Ok(globals.encoding_list().len() - 1)
}

/// `rb_enc_alias`: `alias` becomes another name of the encoding `orig`
/// names. Answers the encoding's index, or `None` when `orig` names
/// nothing.
pub(crate) fn alias_encoding(
    globals: &mut Globals,
    alias: &str,
    orig: &str,
) -> Result<Option<usize>> {
    check_encoding_addable(globals, alias)?;
    let Some(obj) = find_encoding_object(globals, orig) else {
        return Ok(None);
    };
    let Some(index) = globals
        .encoding_list()
        .iter()
        .position(|v| v.id() == obj.id())
    else {
        return Ok(None);
    };
    let canonical = encoding_object_name(globals, obj).unwrap_or_default();
    globals.add_encoding_alias(alias.to_string(), canonical);
    set_encoding_consts(globals, alias, obj);
    Ok(Some(index))
}

///
/// ### Encoding.find
/// - find(name) -> Encoding
///
/// [https://docs.ruby-lang.org/ja/latest/method/Encoding/s/find.html]
#[monoruby_builtin]
fn enc_find(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    // CRuby's `Encoding.find` accepts either a String name (subject
    // to `to_str` coercion) *or* an existing `Encoding` object,
    // returning it unchanged. Without this short-circuit a value of
    // class `Encoding` would fail `coerce_to_string`'s TypeError.
    if is_encoding_object(globals, arg0) {
        return Ok(arg0);
    }
    let name = encoding_name_arg(vm, globals, arg0)?;
    let name = name.to_str()?;
    // Special names resolved at query time: the locale encoding follows
    // the locale charmap, the filesystem/external ones follow
    // `default_external`, and "internal" may name nothing. The lookup
    // below answers all four the same way; the one thing `Encoding.find`
    // does differently is report an unset `"internal"` as nil rather
    // than as an unknown name.
    if name.eq_ignore_ascii_case("internal") {
        return Ok(dynamic_alias_object(globals, &name).unwrap_or_else(Value::nil));
    }
    match find_encoding_object(globals, &name) {
        Some(v) => Ok(v),
        None => Err(unknown_encoding_name(vm, globals, arg0)?),
    }
}

/// The `Encoding` object one of the four run-time alias names stands
/// for, or `None` for any other name.
///
/// CRuby registers these in the encoding table with
/// `enc_alias_internal` and re-points them whenever the setting behind
/// them moves: `"locale"` at startup from the locale charmap,
/// `"filesystem"` and `"external"` from `Encoding.default_external`,
/// `"internal"` only while a `default_internal` is set. That last one
/// is why `"internal"` can name nothing at all — with no default
/// internal encoding the alias was never registered, so the name is
/// simply unknown, which is what `Encoding.find` reports as nil and
/// what makes `"x".encode("internal")` a missing converter rather than
/// a conversion to BINARY.
fn dynamic_alias_object(globals: &Globals, name: &str) -> Option<Value> {
    // The names are ASCII and the comparison is case-insensitive, as
    // every encoding-name lookup is; unlike the rest of them these are
    // whole names, so the `-` / `_` folding does not apply.
    let gvar = |n: &str| globals.get_gvar(IdentId::get_id(n)).filter(|v| !v.is_nil());
    if name.eq_ignore_ascii_case("locale") {
        Some(locale_encoding_value(globals))
    } else if name.eq_ignore_ascii_case("external") || name.eq_ignore_ascii_case("filesystem") {
        // `$DEFAULT_EXTERNAL` is seeded at startup and can never be
        // unset again, so the fallback only covers a `Globals` that
        // `init_default_external` never ran on.
        Some(gvar("$DEFAULT_EXTERNAL").unwrap_or_else(|| {
            let enc_class = encoding_class(globals);
            globals
                .store
                .get_constant_noautoload(enc_class, IdentId::UTF_8)
                .unwrap_or(Value::nil())
        }))
    } else if name.eq_ignore_ascii_case("internal") {
        gvar("$DEFAULT_INTERNAL")
    } else {
        None
    }
}

/// Resolve an encoding *name* to its registered `Encoding` object,
/// preserving object identity (so e.g. `IBM866` stays `IBM866` rather
/// than collapsing to `ASCII-8BIT` the way the `Encoding` enum does).
/// Mirrors `Encoding.find` without the `to_str`/error handling.
pub(super) fn find_encoding_object(globals: &Globals, name: &str) -> Option<Value> {
    // The four names that stand for a setting rather than for an
    // encoding are answered from that setting, before any table is
    // consulted. They have to be: a fixed answer here is what made
    // `String#encode("locale")` and `File.open(f, "r:locale")` reach
    // UTF-8 whatever the locale actually was (#1575).
    if let Some(v) = dynamic_alias_object(globals, name) {
        return Some(v);
    }
    let enc_class = encoding_class(globals);
    // A name is one of the names `Encoding.name_list` lists, compared
    // without regard to case and to nothing else: "utf8" and "UTF_8"
    // are unknown names, "eucJP" is an alias. The alias resolves to
    // its canonical name, and the canonical name to its object.
    let canonical = known_encoding_name(globals, name)?;
    // The alias table names a constant directly, which answers the
    // common names ("UTF-8", "ASCII-8BIT", …) without touching the rest
    // of the table. It is only trusted here when the constant it names
    // really does carry this canonical name — the table is
    // hand-maintained and would otherwise mis-resolve a name like
    // "Big5-HKSCS" to a prefix match — so anything it gets wrong falls
    // through to the scan below, which is what decides.
    if let Some(v) = enc_name_to_const(&canonical).and_then(|c| {
        globals
            .store
            .get_constant_noautoload(enc_class, IdentId::get_id(c))
    }) && is_encoding_object(globals, v)
        && encoding_object_name_is(globals, v, &canonical)
    {
        return Some(v);
    }
    // The canonical name of every registered encoding, so
    // `Encoding.find(e.name)` round-trips for *every* encoding in
    // `Encoding.list`.
    globals
        .encoding_list()
        .iter()
        .copied()
        .find(|v| encoding_object_name_is(globals, *v, &canonical))
}

/// The canonical name `name` stands for, when `name` is one of the
/// names `Encoding.name_list` lists — a canonical name or an alias in
/// `ENCODING_NAMES`, or the canonical name of a registered encoding
/// the table does not carry — compared ASCII-case-insensitively and
/// otherwise exactly, as CRuby's encoding table does. The four
/// run-time aliases are not answered here.
fn known_encoding_name(globals: &Globals, name: &str) -> Option<String> {
    if name.is_empty() || !name.is_ascii() {
        return None;
    }
    for (canonical, aliases) in ENCODING_NAMES {
        if canonical.eq_ignore_ascii_case(name)
            || aliases.iter().any(|a| a.eq_ignore_ascii_case(name))
        {
            return Some(canonical.to_string());
        }
    }
    // An alias an extension added at run time.
    if let Some((_, canonical)) = globals
        .encoding_aliases()
        .iter()
        .find(|(alias, _)| alias.eq_ignore_ascii_case(name))
    {
        return Some(canonical.clone());
    }
    globals
        .encoding_list()
        .iter()
        .filter_map(|v| encoding_object_name(globals, *v))
        .find(|es| es.eq_ignore_ascii_case(name))
}

/// `v`'s canonical name (its `_ENCODING` ivar) is `name`, compared the
/// way `Encoding.find` compares names: ASCII case does not count,
/// everything else does.
fn encoding_object_name_is(globals: &Globals, v: Value, name: &str) -> bool {
    match globals.store.get_ivar(v, IdentId::_ENCODING) {
        Some(ev) => match ev.is_str() {
            Some(es) => es.eq_ignore_ascii_case(name),
            None => false,
        },
        None => false,
    }
}

/// The canonical name string carried by an `Encoding` object's
/// `_ENCODING` ivar (e.g. `"IBM866"`, `"UTF-8"`).
pub(super) fn encoding_object_name(globals: &Globals, v: Value) -> Option<String> {
    globals
        .store
        .get_ivar(v, IdentId::_ENCODING)
        .and_then(|ev| ev.is_str().map(|s| s.to_string()))
}

/// Map an encoding name (as given by the user) to the Encoding constant name.
/// Returns None if the name is not recognized.
fn enc_name_to_const(name: &str) -> Option<&'static str> {
    // Normalize: uppercase, replace '-' with '_'
    let normalized = name.to_uppercase().replace('-', "_");
    match normalized.as_str() {
        // `"LOCALE"`, `"EXTERNAL"`, `"FILESYSTEM"` and `"INTERNAL"` are
        // deliberately absent: they name whatever the interpreter's
        // settings currently hold, which this table cannot know.
        // `dynamic_alias_object` answers them from that state before
        // any caller reaches here (#1575).

        // UTF-8 (and aliases sharing the constant — `Encoding::CP65001`
        // is an alias of `Encoding::UTF_8`).
        "UTF_8" | "UTF8" | "CP65001" => Some("UTF_8"),

        // UTF-7 (dummy)
        "UTF_7" | "CP65000" => Some("UTF_7"),

        // Emacs-Mule and other dummy ISO-2022-JP variants
        "EMACS_MULE" => Some("Emacs_Mule"),
        "CP50220" => Some("CP50220"),
        "CP50221" => Some("CP50221"),

        // ASCII-8BIT / BINARY
        "ASCII_8BIT" | "BINARY" => Some("ASCII_8BIT"),

        // US-ASCII
        "US_ASCII" | "ASCII" | "ANSI_X3.4_1968" | "646" => Some("US_ASCII"),

        // UTF-16
        "UTF_16" => Some("UTF_16"),
        "UTF_16BE" | "UCS_2BE" => Some("UTF_16BE"),
        "UTF_16LE" => Some("UTF_16LE"),

        // UTF-32
        "UTF_32" => Some("UTF_32"),
        "UTF_32BE" | "UCS_4BE" => Some("UTF_32BE"),
        "UTF_32LE" | "UCS_4LE" => Some("UTF_32LE"),

        // ISO-8859 family
        "ISO_8859_1" | "ISO8859_1" | "LATIN1" => Some("ISO_8859_1"),
        "ISO_8859_2" | "ISO8859_2" | "LATIN2" => Some("ISO_8859_2"),
        "ISO_8859_3" | "ISO8859_3" | "LATIN3" => Some("ISO_8859_3"),
        "ISO_8859_4" | "ISO8859_4" | "LATIN4" => Some("ISO_8859_4"),
        "ISO_8859_5" | "ISO8859_5" => Some("ISO_8859_5"),
        "ISO_8859_6" | "ISO8859_6" => Some("ISO_8859_6"),
        "ISO_8859_7" | "ISO8859_7" => Some("ISO_8859_7"),
        "ISO_8859_8" | "ISO8859_8" => Some("ISO_8859_8"),
        "ISO_8859_9" | "ISO8859_9" | "LATIN5" => Some("ISO_8859_9"),
        "ISO_8859_10" | "ISO8859_10" | "LATIN6" => Some("ISO_8859_10"),
        "ISO_8859_11" | "ISO8859_11" => Some("ISO_8859_11"),
        "ISO_8859_13" | "ISO8859_13" | "LATIN7" => Some("ISO_8859_13"),
        "ISO_8859_14" | "ISO8859_14" | "LATIN8" => Some("ISO_8859_14"),
        "ISO_8859_15" | "ISO8859_15" | "LATIN9" => Some("ISO_8859_15"),
        "ISO_8859_16" | "ISO8859_16" | "LATIN10" => Some("ISO_8859_16"),

        // Japanese encodings
        "EUC_JP" | "EUCJP" => Some("EUC_JP"),
        "SHIFT_JIS" => Some("Shift_JIS"),
        "ISO_2022_JP" | "ISO2022_JP" => Some("ISO_2022_JP"),
        "WINDOWS_31J" | "CP932" | "CSWINDOWS31J" | "WINDOWS31J" | "PCK" | "SJIS" => {
            Some("Windows_31J")
        }
        "MACJAPANESE" | "MACJAPAN" => Some("MACJAPANESE"),
        // `eucJP-ms` is the canonical CRuby spelling; the lower-case
        // and partly-hyphenated user inputs (`euc-jp-ms`,
        // `eucjp-ms`, `EUCJP-MS`) all normalise to `EUC_JP_MS` /
        // `EUCJP_MS` here, so cover both.
        "EUCJP_MS" | "EUCJP_WIN" | "EUC_JP_MS" | "EUC_JP_WIN" => Some("EUCJP_MS"),
        "CP51932" => Some("CP51932"),
        "STATELESS_ISO_2022_JP" => Some("STATELESS_ISO_2022_JP"),
        "EUC_JIS_2004" | "EUC_JISX0213" => Some("EUC_JIS_2004"),
        "STATELESS_ISO_2022_JP_KDDI" => Some("STATELESS_ISO_2022_JP_KDDI"),
        // `UTF8-MAC` is CRuby's identifier for HFS+ NFD-normalised
        // UTF-8 (used on macOS filesystems); a conversion to or from
        // it applies that normalisation (#1562).
        "UTF8_MAC" | "UTF_8_MAC" | "UTF_8_HFS" => Some("UTF8_MAC"),

        // The carrier sets (#1573).
        "UTF8_DOCOMO" => Some("UTF8_DOCOMO"),
        "UTF8_KDDI" => Some("UTF8_KDDI"),
        "UTF8_SOFTBANK" => Some("UTF8_SOFTBANK"),
        "SJIS_DOCOMO" => Some("SJIS_DOCOMO"),
        "SJIS_KDDI" => Some("SJIS_KDDI"),
        "SJIS_SOFTBANK" => Some("SJIS_SOFTBANK"),
        "CESU_8" | "CESU8" => Some("CESU_8"),

        // Windows code pages
        "WINDOWS_1250" | "CP1250" => Some("Windows_1250"),
        "WINDOWS_1251" | "CP1251" => Some("Windows_1251"),
        "WINDOWS_1252" | "CP1252" => Some("Windows_1252"),
        "WINDOWS_1253" | "CP1253" => Some("Windows_1253"),
        "WINDOWS_1254" | "CP1254" => Some("Windows_1254"),
        "WINDOWS_1255" | "CP1255" => Some("Windows_1255"),
        "WINDOWS_1256" | "CP1256" => Some("Windows_1256"),
        "WINDOWS_1257" | "CP1257" => Some("Windows_1257"),
        "WINDOWS_1258" | "CP1258" => Some("Windows_1258"),

        // IBM code pages
        "IBM437" | "CP437" => Some("IBM437"),
        "IBM737" | "CP737" => Some("IBM737"),
        "IBM775" | "CP775" => Some("IBM775"),
        "IBM850" | "CP850" => Some("IBM850"),
        "IBM852" => Some("IBM852"),
        "IBM855" => Some("IBM855"),
        // CP852 / CP855 are encodings of their own, not aliases of the
        // IBM pages above (#1555).
        "CP852" => Some("CP852"),
        "CP855" => Some("CP855"),
        "IBM720" | "CP720" => Some("IBM720"),
        "IBM857" | "CP857" => Some("IBM857"),
        "IBM860" | "CP860" => Some("IBM860"),
        "IBM861" | "CP861" => Some("IBM861"),
        "IBM862" | "CP862" => Some("IBM862"),
        "IBM863" | "CP863" => Some("IBM863"),
        "IBM864" | "CP864" => Some("IBM864"),
        "IBM865" | "CP865" => Some("IBM865"),
        "IBM866" | "CP866" => Some("IBM866"),
        "IBM869" | "CP869" => Some("IBM869"),

        // KOI8
        "KOI8_R" | "CP878" => Some("KOI8_R"),
        "KOI8_U" => Some("KOI8_U"),

        // Chinese encodings
        "GB2312" | "EUC_CN" | "EUCCN" => Some("GB2312"),
        "GBK" | "CP936" => Some("GBK"),
        "GB18030" => Some("GB18030"),
        "GB12345" => Some("GB12345"),
        "BIG5" => Some("Big5"),
        "BIG5_HKSCS" | "BIG5_HKSCS:2008" => Some("Big5_HKSCS"),
        "CP950" => Some("CP950"),
        "CP951" => Some("CP951"),
        "WINDOWS_874" | "CP874" => Some("Windows_874"),
        "GB1988" => Some("GB1988"),
        "IBM037" | "EBCDIC_CP_US" => Some("EBCDIC_CP_US"),
        "ISO_2022_JP_2" | "ISO2022_JP2" => Some("ISO_2022_JP_2"),
        "ISO_2022_JP_KDDI" => Some("ISO_2022_JP_KDDI"),
        "BIG5_UAO" => Some("Big5_UAO"),

        // Korean encodings
        "EUC_KR" | "EUCKR" => Some("EUC_KR"),
        "CP949" => Some("CP949"),

        // Other
        "EUC_TW" | "EUCTW" => Some("EUC_TW"),
        "TIS_620" | "TIS620" => Some("TIS_620"),

        // Mac-family encoding aliases. CRuby exposes these with
        // the `Mac…` mixed-case prefix; the user-facing string
        // names go through this lookup with hyphens already
        // collapsed to underscores by the `normalized` step
        // above, so a single uppercase arm covers all spellings.
        "MACCYRILLIC" => Some("MacCyrillic"),
        "MACCENTEURO" => Some("MacCentEuro"),
        "MACCROATIAN" => Some("MacCroatian"),
        "MACGREEK" => Some("MacGreek"),
        "MACICELAND" => Some("MacIceland"),
        "MACROMAN" => Some("MacRoman"),
        "MACROMANIA" => Some("MacRomania"),
        "MACTHAI" => Some("MacThai"),
        "MACTURKISH" => Some("MacTurkish"),
        "MACUKRAINE" => Some("MacUkraine"),

        _ => None,
    }
}

///
/// ### Encoding.aliases
/// - aliases -> Hash
///
/// [https://docs.ruby-lang.org/ja/latest/method/Encoding/s/aliases.html]
#[monoruby_builtin]
fn enc_aliases(
    vm: &mut Executor,
    globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let mut map = RubyMap::default();
    // Derived from `ENCODING_NAMES`, the single source of truth shared with
    // `Encoding.name_list` and `Encoding#names`, so the three stay mutually
    // consistent (ruby/spec checks that every alias key appears in
    // `name_list`, and that `#names` lists every alias pointing at it).
    for (canonical, aliases) in ENCODING_NAMES {
        for alias in *aliases {
            map.insert(
                frozen_usascii(alias),
                frozen_usascii(canonical),
                vm,
                globals,
            )?;
        }
    }
    for (alias, canonical) in dynamic_encoding_aliases(globals) {
        map.insert(
            frozen_usascii(&alias),
            frozen_usascii(&canonical),
            vm,
            globals,
        )?;
    }
    Ok(Value::hash(map))
}

/// The three alias names whose target is decided at run time:
/// `"locale"` follows the locale charmap, `"external"` and
/// `"filesystem"` follow `Encoding.default_external`. Returns
/// `(alias, canonical name)` pairs so `Encoding.aliases`,
/// `Encoding#names` and `Encoding.find` all agree.
const DYNAMIC_ALIASES: &[&str] = &["locale", "external", "filesystem", "internal"];

fn dynamic_encoding_aliases(globals: &mut Globals) -> Vec<(String, String)> {
    fn canonical_of(globals: &Globals, v: Value) -> Option<String> {
        globals
            .store
            .get_ivar(v, IdentId::_ENCODING)
            .and_then(|ev| ev.is_str().map(|s| s.to_string()))
    }
    let external_val = globals
        .get_gvar(IdentId::GVAR_DEFAULT_EXTERNAL)
        .filter(|v| !v.is_nil());
    let locale_val = locale_encoding_value(globals);
    let locale = canonical_of(globals, locale_val);
    let external = external_val
        .and_then(|v| canonical_of(globals, v))
        .unwrap_or_else(|| "UTF-8".to_string());
    // `"internal"` follows `Encoding.default_internal`, which is
    // *unset* by default — so unlike the other three it usually names
    // no encoding at all, and appears in `Encoding.name_list` without
    // appearing in any encoding's `#names` (#1520).
    let internal = globals
        .get_gvar(IdentId::GVAR_DEFAULT_INTERNAL)
        .filter(|v| !v.is_nil())
        .and_then(|v| canonical_of(globals, v));
    DYNAMIC_ALIASES
        .iter()
        .filter_map(|alias| {
            let target = match *alias {
                "locale" => locale.clone().unwrap_or_else(|| external.clone()),
                "internal" => internal.clone()?,
                _ => external.clone(),
            };
            Some((alias.to_string(), target))
        })
        // And the aliases an extension added at run time.
        .chain(globals.encoding_aliases().iter().cloned())
        .collect()
}

/// The static set of canonical encoding names plus their aliases.
/// Used by `Encoding.name_list` and `Encoding#names`. Each tuple is
/// `(canonical, &[aliases])`.
const ENCODING_NAMES: &[(&str, &[&str])] = &[
    ("ASCII-8BIT", &["BINARY"]),
    ("UTF-8", &["CP65001"]),
    ("US-ASCII", &["ASCII", "ANSI_X3.4-1968", "646"]),
    ("UTF-16BE", &["UCS-2BE"]),
    ("UTF-16LE", &[]),
    ("UTF-16", &[]),
    ("UTF-32BE", &["UCS-4BE"]),
    ("UTF-32LE", &["UCS-4LE"]),
    ("UTF-32", &[]),
    ("ISO-8859-1", &["ISO8859-1"]),
    ("ISO-8859-2", &["ISO8859-2"]),
    ("ISO-8859-3", &["ISO8859-3"]),
    ("ISO-8859-4", &["ISO8859-4"]),
    ("ISO-8859-5", &["ISO8859-5"]),
    ("ISO-8859-6", &["ISO8859-6"]),
    ("ISO-8859-7", &["ISO8859-7"]),
    ("ISO-8859-8", &["ISO8859-8"]),
    ("ISO-8859-9", &["ISO8859-9"]),
    ("ISO-8859-10", &["ISO8859-10"]),
    ("ISO-8859-11", &["ISO8859-11"]),
    ("ISO-8859-13", &["ISO8859-13"]),
    ("ISO-8859-14", &["ISO8859-14"]),
    ("ISO-8859-15", &["ISO8859-15"]),
    ("ISO-8859-16", &["ISO8859-16"]),
    ("Shift_JIS", &[]),
    ("Windows-31J", &["CP932", "csWindows31J", "SJIS", "PCK"]),
    ("EUC-JP", &["eucJP"]),
    ("ISO-2022-JP", &["ISO2022-JP"]),
    // The two stateful ISO-2022-JP variants, and EBCDIC. All dummy in
    // CRuby, so raw bytes with a preserved name is all they need
    // (#1555).
    ("ISO-2022-JP-2", &["ISO2022-JP2"]),
    ("ISO-2022-JP-KDDI", &[]),
    ("IBM037", &["ebcdic-cp-us"]),
    ("Windows-1250", &["CP1250"]),
    ("Windows-1251", &["CP1251"]),
    ("Windows-1252", &["CP1252"]),
    ("Windows-1253", &["CP1253"]),
    ("Windows-1254", &["CP1254"]),
    ("Windows-1255", &["CP1255"]),
    ("Windows-1256", &["CP1256"]),
    ("Windows-1257", &["CP1257"]),
    ("Windows-1258", &["CP1258"]),
    ("KOI8-R", &["CP878"]),
    // The DOS code pages: CRuby names each one both ways (#1520).
    ("IBM437", &["CP437"]),
    ("IBM737", &["CP737"]),
    ("IBM775", &["CP775"]),
    ("CP850", &["IBM850"]),
    ("IBM852", &[]),
    ("IBM855", &[]),
    // CP852 / CP855 are encodings of their own in CRuby, each with a
    // single name — not aliases of the IBM ones, which is how they
    // resolved here (#1555).
    ("CP852", &[]),
    ("CP855", &[]),
    ("IBM720", &["CP720"]),
    ("Windows-874", &["CP874"]),
    ("GB1988", &[]),
    // Big5 variants of their own rather than aliases of Big5 /
    // Big5-HKSCS.
    ("CP950", &[]),
    ("CP951", &[]),
    ("IBM857", &["CP857"]),
    ("IBM860", &["CP860"]),
    ("IBM861", &["CP861"]),
    ("IBM862", &["CP862"]),
    ("IBM863", &["CP863"]),
    ("IBM864", &["CP864"]),
    ("IBM865", &["CP865"]),
    ("IBM866", &["CP866"]),
    ("IBM869", &["CP869"]),
    ("Big5-HKSCS", &["Big5-HKSCS:2008"]),
    ("UTF8-MAC", &["UTF-8-MAC", "UTF-8-HFS"]),
    ("KOI8-U", &[]),
    ("GB2312", &["EUC-CN", "eucCN"]),
    ("GBK", &["CP936"]),
    ("GB18030", &[]),
    ("Big5", &[]),
    ("EUC-KR", &["eucKR"]),
    ("EUC-TW", &["eucTW"]),
    ("CP949", &[]),
    ("TIS-620", &[]),
    ("MacJapanese", &["MacJapan"]),
    ("UTF8-DoCoMo", &[]),
    ("SJIS-DoCoMo", &[]),
    ("UTF8-KDDI", &[]),
    ("SJIS-KDDI", &[]),
    ("UTF8-SoftBank", &[]),
    ("SJIS-SoftBank", &[]),
    ("macRoman", &[]),
    ("macCyrillic", &[]),
    ("macCentEuro", &[]),
    ("macCroatian", &[]),
    ("macGreek", &[]),
    ("macIceland", &[]),
    ("macRomania", &[]),
    ("macThai", &[]),
    ("macTurkish", &[]),
    ("macUkraine", &[]),
    ("eucJP-ms", &["euc-jp-ms"]),
    ("CP51932", &[]),
    ("stateless-ISO-2022-JP", &[]),
    ("EUC-JIS-2004", &["EUC-JISX0213"]),
    ("stateless-ISO-2022-JP-KDDI", &[]),
    ("CESU-8", &[]),
    ("UTF-7", &["CP65000"]),
    ("Emacs-Mule", &[]),
    ("CP50220", &[]),
    ("CP50221", &[]),
];

///
/// ### Encoding.name_list
/// - name_list -> [String]
///
/// Returns the list of all encoding names plus all aliases.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Encoding/s/name_list.html]
#[monoruby_builtin]
fn enc_name_list(
    _vm: &mut Executor,
    globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let mut seen: Vec<String> = Vec::new();
    let mut names: Vec<Value> = Vec::new();
    let add = |names: &mut Vec<Value>, seen: &mut Vec<String>, s: &str| {
        if !seen.iter().any(|x| x == s) {
            seen.push(s.to_string());
            names.push(frozen_usascii(s));
        }
    };
    for (canonical, aliases) in ENCODING_NAMES {
        add(&mut names, &mut seen, canonical);
        for alias in *aliases {
            add(&mut names, &mut seen, alias);
        }
    }
    for alias in DYNAMIC_ALIASES {
        add(&mut names, &mut seen, alias);
    }
    // Also include the canonical name of every encoding exposed by
    // `Encoding.list` so `name_list` is a superset of it (spec:
    // "name_list includes all non-dummy encodings"), and the aliases
    // added at run time.
    for v in globals.encoding_list() {
        if let Some(es) = encoding_object_name(globals, *v) {
            add(&mut names, &mut seen, &es);
        }
    }
    for (alias, _) in globals.encoding_aliases() {
        add(&mut names, &mut seen, alias);
    }
    Ok(Value::array_from_iter(names.into_iter()))
}

///
/// ### Encoding#names
/// - names -> [String]
///
/// Returns the list of all canonical names and aliases that refer to
/// this encoding.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Encoding/i/names.html]
#[monoruby_builtin]
fn enc_names(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let canonical = match globals.store.get_ivar(self_, IdentId::_ENCODING) {
        Some(v) => v.as_str().to_string(),
        None => return Ok(Value::array_empty()),
    };
    // Find the matching row by canonical name and collect every
    // (canonical, alias) that points here.
    let mut names: Vec<Value> = vec![frozen_usascii(&canonical)];
    for (c, aliases) in ENCODING_NAMES {
        if c.eq_ignore_ascii_case(&canonical) {
            for alias in *aliases {
                names.push(frozen_usascii(alias));
            }
            break;
        }
    }
    for (alias, target) in dynamic_encoding_aliases(globals) {
        if target.eq_ignore_ascii_case(&canonical) {
            names.push(frozen_usascii(&alias));
        }
    }
    Ok(Value::array_from_iter(names.into_iter()))
}

///
/// ### Encoding.compatible?
/// - compatible?(obj1, obj2) -> Encoding | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Encoding/s/compatible=3f.html]
#[monoruby_builtin]
fn enc_compatible(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    a: Value,
    b: Value,
) -> Result<Value> {
    let result = compute_encoding_compatibility(globals, a, b);
    match result {
        Some(enc) => Ok(encoding_value_for(globals, enc)),
        None => Ok(Value::nil()),
    }
}

/// Resolve `Encoding.compatible?(a, b)` to either an `Encoding` or
/// `None` (meaning the spec returns `nil`). Mirrors CRuby's
/// `rb_enc_compatible` (string/symbol/regexp) plus the
/// `rb_enc_check`-style Encoding/Encoding pair handling — this is
/// the truth table that `core/encoding/compatible_spec.rb` exercises.
fn compute_encoding_compatibility(globals: &Globals, a: Value, b: Value) -> Option<Encoding> {
    // `Encoding` × `Encoding` follows a different rule set: only the
    // "second is US-ASCII" exception, no ASCII-only-content
    // accommodation (since Encoding objects carry no bytes). Dummy
    // encodings are rejected outright (except when both sides are
    // the same dummy — `compatible?(UTF_7, UTF_7) == UTF_7`).
    if is_encoding_object(globals, a) && is_encoding_object(globals, b) {
        let a_enc = pure_encoding_value(globals, a)?;
        let b_enc = pure_encoding_value(globals, b)?;
        return compatible_encoding_pair(a_enc, b_enc);
    }
    // String / Symbol / Regexp / (bare) Encoding: CRuby's
    // `rb_enc_compatible`. Anything else (Object, nil, …) → nil.
    let lhs = encoded_operand(globals, a)?;
    let rhs = encoded_operand(globals, b)?;
    rb_enc_compatible(&lhs, &rhs)
}

/// An encoding-bearing operand for `Encoding.compatible?`. `is_string`
/// distinguishes a real `String` (whose emptiness / coderange feed the
/// extra `rb_enc_compatible` rules) from `Symbol`/`Regexp`/bare
/// `Encoding`, which CRuby treats as "objects whose encoding is the
/// same as the contents" (the non-String branches).
struct EncodedOperand {
    /// The contents of a non-String operand. A String's are read in
    /// place through `string`, so its cached code range is used and a
    /// long String is neither copied nor rescanned on every call
    /// (StringScanner checks its whole subject against each String
    /// pattern).
    bytes: Vec<u8>,
    string: Option<Value>,
    encoding: Encoding,
    is_string: bool,
}

impl EncodedOperand {
    /// CRuby `rb_enc_str_asciionly_p`: ASCII-compatible encoding AND
    /// 7-bit content. Non-ASCII-compatible encodings (UTF-16/32, …)
    /// are never "ASCII only" even for `"abc"`.
    fn ascii_only(&self) -> bool {
        self.encoding.is_ascii_compatible()
            && matches!(self.code_range(), crate::value::CodeRange::SevenBit)
    }

    fn code_range(&self) -> crate::value::CodeRange {
        match self.string {
            Some(v) => v.as_rstring_inner().code_range(),
            None => RStringInner::from_encoding_scanned(&self.bytes, self.encoding).code_range(),
        }
    }

    /// Only asked of a String operand.
    fn is_empty(&self) -> bool {
        self.string.unwrap().as_rstring_inner().len() == 0
    }
}

/// CRuby's `rb_enc_compatible(str1, str2)` (encoding.c). Returns the
/// negotiated encoding, or `None` for incompatible (the caller maps
/// that to `nil`). This is the exact algorithm `compatible_spec.rb`
/// verifies — keep it byte-for-byte faithful.
fn rb_enc_compatible(a: &EncodedOperand, b: &EncodedOperand) -> Option<Encoding> {
    use crate::value::CodeRange;
    let enc1 = a.encoding;
    let enc2 = b.encoding;
    if enc1 == enc2 {
        return Some(enc1);
    }
    // An empty *String* second operand yields to the first
    // unconditionally (even when enc1 is dummy / non-ASCII-compat).
    if b.is_string && b.is_empty() {
        return Some(enc1);
    }
    // An empty *String* first operand: the second wins, unless the
    // first's encoding is ASCII-compatible and the second is ASCII
    // only (then the first's encoding is kept).
    if a.is_string && a.is_empty() {
        return Some(if enc1.is_ascii_compatible() && b.ascii_only() {
            enc1
        } else {
            enc2
        });
    }
    if !enc1.is_ascii_compatible() || !enc2.is_ascii_compatible() {
        return None;
    }
    // "objects whose encoding is the same as the contents": a
    // non-String US-ASCII operand defers to the other side.
    if !b.is_string && enc2 == Encoding::UsAscii {
        return Some(enc1);
    }
    if !a.is_string && enc1 == Encoding::UsAscii {
        return Some(enc2);
    }
    // Orient so the (only / first) String is the left operand; the
    // coderange negotiation below is written from that viewpoint.
    // `enc1` / `enc2` deliberately stay bound to the *original*
    // operands: CRuby's swap in `enc_compatible_latter` permutes the
    // encoding indices twice, so they come out unchanged while the
    // string values are exchanged. `Encoding.compatible?(regexp, str)`
    // relies on that asymmetry (it answers with the String's encoding,
    // while the reversed call answers with the Regexp's).
    let (s1, s2) = if !a.is_string { (b, a) } else { (a, b) };
    let cr1 = s1.code_range();
    if s2.is_string {
        let cr2 = s2.code_range();
        if cr1 != cr2 {
            if cr1 == CodeRange::SevenBit {
                return Some(enc2);
            }
            if cr2 == CodeRange::SevenBit {
                return Some(enc1);
            }
        }
        if cr2 == CodeRange::SevenBit {
            return Some(enc1);
        }
    }
    if cr1 == CodeRange::SevenBit {
        return Some(enc2);
    }
    None
}

fn encoded_operand(globals: &Globals, v: Value) -> Option<EncodedOperand> {
    if let Some(s) = v.is_rstring_inner() {
        return Some(EncodedOperand {
            bytes: Vec::new(),
            string: Some(v),
            encoding: s.encoding(),
            is_string: true,
        });
    }
    if let Some(sym) = v.try_symbol() {
        let ident = sym.get_ident_name_clone();
        let default_enc = match &ident {
            crate::id_table::IdentName::Utf8(s) => {
                if s.is_ascii() {
                    Encoding::UsAscii
                } else {
                    Encoding::UTF8
                }
            }
            crate::id_table::IdentName::Bytes(_) => Encoding::Ascii8,
        };
        return Some(EncodedOperand {
            bytes: ident.as_bytes().to_vec(),
            // Preserve the symbol's recorded source encoding (set by
            // the per-(bytes, encoding) interner). Without this, a
            // `force_encoding("euc-jp").to_sym` symbol would report
            // ASCII-8BIT and mis-negotiate against ASCII-only sides.
            string: None,
            encoding: sym.symbol_encoding().unwrap_or(default_enc),
            is_string: false,
        });
    }
    if let Some(re) = v.is_regex() {
        // NOTE: monoruby stores the regexp source as a Rust `String`,
        // so a non-UTF-8 source (`Regexp.new("\xa4\xa2".b)`) is lossy
        // before it reaches here — those `compatible_spec.rb` cases
        // stay failing pending lossless regexp-source storage. The
        // ASCII / UTF-8 cases are exact.
        let src = re.as_str().as_bytes().to_vec();
        return Some(EncodedOperand {
            bytes: src,
            string: None,
            encoding: re.declared_encoding(),
            is_string: false,
        });
    }
    if is_encoding_object(globals, v) {
        // Bare `Encoding` object — a non-String operand whose
        // "contents" are empty in that encoding.
        if let Some(enc) = pure_encoding_value(globals, v) {
            return Some(EncodedOperand {
                bytes: Vec::new(),
                string: None,
                encoding: enc,
                is_string: false,
            });
        }
    }
    None
}

fn pure_encoding_value(globals: &Globals, v: Value) -> Option<Encoding> {
    let name = globals.store.get_ivar(v, IdentId::_ENCODING)?;
    let s = name.is_str()?;
    Encoding::try_from_str(s).ok()
}

/// CRuby's `Encoding × Encoding` compatibility rule:
///   - identical encoding → that encoding (even if dummy);
///   - either side dummy → nil;
///   - second is US-ASCII (and first isn't) → first;
///   - otherwise (two different non-US-ASCII encodings) → nil.
///
/// Used both by the bare-`Encoding` case in
/// `Encoding.compatible?(enc1, enc2)` and by various
/// `Encoding::CompatibilityError`-raising sites that work with
/// abstract encoding pairs.
pub(crate) fn compatible_encoding_pair(a: Encoding, b: Encoding) -> Option<Encoding> {
    if a == b {
        return Some(a);
    }
    // `enc_compatible_latter` with no strings to look into: both
    // sides have to be ASCII-compatible (which no dummy is), and then
    // US-ASCII on either side yields the other — "objects whose
    // encoding is the same as their contents".
    if is_cruby_dummy(a) || is_cruby_dummy(b) {
        return None;
    }
    if !a.is_ascii_compatible() || !b.is_ascii_compatible() {
        return None;
    }
    if b == Encoding::UsAscii {
        return Some(a);
    }
    if a == Encoding::UsAscii {
        return Some(b);
    }
    None
}

/// True for the encodings CRuby flags as "dummy" (no decoder
/// available). Narrower than `Encoding::is_dummy` — the latter
/// covers any encoding monoruby doesn't decode natively, which is
/// too eager (ISO-8859 / EUC-JP / SJIS have decoders even if
/// monoruby doesn't use them in compat checks).
pub(crate) fn is_cruby_dummy(enc: Encoding) -> bool {
    matches!(enc, Encoding::Iso2022Jp) || is_cruby_dummy_name(enc.name())
}

/// Materialise an `Encoding` Value (the `Encoding::NAME` constant)
/// from an internal `Encoding`. Falls back to `nil` if the constant
/// isn't registered (shouldn't happen in practice — every encoding
/// monoruby tracks has a corresponding `Encoding::*` constant).
fn encoding_value_for(globals: &Globals, enc: Encoding) -> Value {
    let const_name = encoding_constant_name(enc);
    let enc_class = encoding_class(globals);
    globals
        .store
        .get_constant_noautoload(enc_class, IdentId::get_id(const_name))
        .unwrap_or(Value::nil())
}

///
/// ### Encoding#to_s / Encoding#name
/// - to_s -> String
/// - name -> String
///
#[monoruby_builtin]
fn enc_to_s(_vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    match globals.store.get_ivar(self_, IdentId::_ENCODING) {
        Some(v) => Ok(v),
        None => Ok(Value::string_usascii_from_str("UTF-8")),
    }
}

///
/// ### Encoding#inspect
/// - inspect -> String
///
#[monoruby_builtin]
fn enc_inspect(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    // `#<Encoding:NAME>` form for non-dummy encodings, with a
    // `(dummy)` suffix for the encodings CRuby flags as dummy.
    // Ruby 3.4+ renders ASCII-8BIT as `BINARY (ASCII-8BIT)` since
    // BINARY became the canonical name.
    let name = match globals.store.get_ivar(self_, IdentId::_ENCODING) {
        Some(v) => v.as_str().to_string(),
        None => "UTF-8".to_string(),
    };
    if name == "ASCII-8BIT" {
        return Ok(Value::string_usascii_from_str(
            "#<Encoding:BINARY (ASCII-8BIT)>",
        ));
    }
    let suffix = if is_cruby_dummy_name(&name) {
        " (dummy)"
    } else {
        ""
    };
    Ok(Value::string_usascii(format!("#<Encoding:{name}{suffix}>")))
}

///
/// ### Encoding#ascii_compatible?
/// - ascii_compatible? -> bool
///
/// Returns true for encodings whose encoded forms are a superset of ASCII.
///
#[monoruby_builtin]
fn enc_ascii_compatible_p(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(Value::bool(encoding_object_ascii_compatible(
        globals,
        lfp.self_val(),
    )))
}

///
/// ### Encoding#dummy?
/// - dummy? -> bool
///
#[monoruby_builtin]
fn enc_dummy_p(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let name = globals
        .store
        .get_ivar(self_, IdentId::_ENCODING)
        .and_then(|v| v.is_str().map(|s| s.to_string()))
        .unwrap_or_default();
    Ok(Value::bool(is_dummy_encoding(&name)))
}

/// `rb_enc_asciicompat` for an `Encoding` object.
pub(super) fn encoding_object_ascii_compatible(globals: &Globals, enc: Value) -> bool {
    // Compare the name's bytes in place — no `String` copy and no UTF-8
    // check: `cgi/escape` asks `Encoding#ascii_compatible?` for every
    // escaped string, and every open asks this of what it will read.
    match globals.store.get_ivar(enc, IdentId::_ENCODING) {
        Some(v) => match v.is_str() {
            // A dummy encoding defined at run time is a replica of
            // ASCII-8BIT flagged dummy, which `rb_enc_asciicompat` says
            // no to.
            Some(s) => {
                is_ascii_compatible_name(s.as_bytes()) && !crate::value::is_dynamic_dummy_name(s)
            }
            None => true,
        },
        None => true,
    }
}

/// `rb_enc_asciicompat` by canonical encoding name.
fn is_ascii_compatible_name(name: &[u8]) -> bool {
    !matches!(
        name,
        b"UTF-16"
            | b"UTF-32"
            | b"UTF-16BE"
            | b"UTF-16LE"
            | b"UTF-32BE"
            | b"UTF-32LE"
            | b"ISO-2022-JP"
            | b"ISO-2022-JP-2"
            | b"ISO-2022-JP-KDDI"
            | b"CP50220"
            | b"CP50221"
            | b"UTF-7"
            // EBCDIC does not even agree with ASCII on the letters.
            | b"IBM037"
    )
}

fn is_dummy_encoding(name: &str) -> bool {
    // Delegate to the canonical helper used by `Encoding#inspect`
    // so the two views agree.
    is_cruby_dummy_name(name)
}

mod decorator;
use decorator::{Decorators, decorated_stream};

#[cfg(test)]
mod tests;
