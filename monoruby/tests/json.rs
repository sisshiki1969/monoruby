extern crate monoruby;
use monoruby::tests::*;

// The json gem as CRuby 4.0.9 ships it (json 2.18.0, #1623): its Ruby
// half vendored as it is, and its two C extensions ported —
// `JSON::Ext::ParserConfig` / `JSON::Ext::Parser.parse` from parser.c,
// `JSON::Ext::Generator::State` and the `GeneratorMethods` from
// generator.c. The parser refuses what CRuby's refuses, with CRuby's
// messages at CRuby's line and column; the generator goes through a
// user's `to_json` / `to_s`, keeps a Bignum a number and writes a
// Float as `fpconv_dtoa` does.

const HELPER: &str = r#"
  require "json"
  t = ->(&b) { begin; b.call; rescue Exception => e; [e.class, e.message.gsub(/0x\h+/, "0x"), (e.is_a?(JSON::ParserError) ? [e.line, e.column] : nil)]; end }
"#;

fn run(body: &str) {
    run_test_once(&format!("{HELPER}\n{body}"));
}

/// Leading zeros, trailing input, bad escapes, raw control characters,
/// a lone surrogate: `JSON::ParserError`, the message naming a fragment
/// of the input and where it is, which the exception also carries as
/// `line` / `column`. Comments are whitespace.
#[test]
fn the_parser_refuses_what_cruby_refuses() {
    run(r##"
        srcs = ["01", "-01", "-", "1.", "1.e5", "1e", "1e+", ".5", "[1]x", "[1]\n\n  x", '["\x"]', "[\"a\nb\"]", "[\"a\tb\"]",
                "nul", "tru", "fals", "x", "[1,", "[1 2]", '{"a" 1}', '{1:2}', '{"a":1 "b":2}', '{"a":1,}', '[1,]', '{"a":1,2}',
                "\xEF\xBB\xBF[1]", '["\ud83c"]', '["\ud83c\u0041"]', '["\u12"]', '["\u12G4"]', '["abc\u12"]', '["ab\qcd"]',
                "", "   ", "/* x */ [1] // y", "[1] /* x", "[1] /", "[1] /x", "[NaN]", "[Infinity]", "[-Infinity]", "[-Inf]",
                "\"abc", "[\"abc\\", "[1]\u0000", "\u0000[1]", "[\n1,\n2\n,\n]", "{\n  \"a\": [\n    1,\n    x\n  ]\n}",
                "\"é\" x", "[\"aé\" x", "[\"ab\\\n\"]", "[1] é", "[1] xé"]
        srcs.map { |src| [src, t.() { JSON.parse(src) }] }
    "##);
}

/// An integer of any size is an Integer; a decimal is a Float, or what
/// `decimal_class` makes of its text.
#[test]
fn numbers() {
    run(r##"
        res = []
        res << t.() { JSON.parse("[123456789012345678901234567890, -123456789012345678901234567890, 99999999999999999, 999999999999999999, 1.5, -0.0, 1E3, 1e-3, 12345678901234567890.5, 1e400, -1e400]") }
        res << t.() { JSON.parse("[1.5, 2]", decimal_class: Rational) }
        res << t.() { require "bigdecimal"; v = JSON.parse('{"foo": 9.01234567890123456789}', decimal_class: BigDecimal)["foo"]; [v.class, v.to_s] }
        res << t.() { require "bigdecimal"; [BigDecimal.respond_to?(:new), (BigDecimal.new("1") rescue $!.class)] }
        res
    "##);
}

/// The parser's options, each as parser.c reads it.
#[test]
fn parser_options() {
    run(r##"
        res = []
        res << t.() { JSON.parse("[NaN, Infinity, -Infinity]", allow_nan: true).map(&:to_s) }
        res << t.() { JSON.parse("[1,2,]", allow_trailing_comma: true) }
        res << t.() { JSON.parse('{"a":1,}', allow_trailing_comma: true) }
        res << t.() { JSON.parse("[\"a\tb\"]", allow_control_characters: true) }
        res << t.() { JSON.parse("[\"a\\\tb\\nc\"]", allow_control_characters: true) }
        res << t.() { JSON.parse('{"a":{"b":1}}', symbolize_names: true) }
        res << t.() { r = JSON.parse('{"a":["x",{"b":"y"}]}', freeze: true); [r.frozen?, r["a"].frozen?, r["a"][0].frozen?, r.keys[0].frozen?, r["a"][1].frozen?, r["a"][0].equal?(-"x")] }
        res << t.() { k = JSON.parse('{"key":1}').keys[0]; [k.frozen?, k.equal?(-"key")] }
        res << t.() { l = []; JSON.parse('{"a":[1,"x"]}', on_load: ->(v) { l << v; v }); l }
        res << t.() { JSON.parse('[[[1]]]', max_nesting: 2) }
        res << t.() { JSON.parse('[[[1]]]', max_nesting: 3) }
        res << t.() { JSON.parse('[[[1]]]', max_nesting: false) }
        res << t.() { JSON.parse('{"a":1,"a":2}') }
        res << t.() { JSON.parse('{"a":1,"a":2}', allow_duplicate_key: true) }
        res << t.() { JSON.parse("{\n\"a\":1,\n\"a\":2}", allow_duplicate_key: false) }
        res << t.() { JSON.parse('{"a":1,"a":2}', symbolize_names: true, allow_duplicate_key: false) }
        res << t.() { JSON.parse('{"a":1}', object_class: Struct.new(:a) { def []=(k, v); self.a = v; end }).to_a }
        res << t.() { c = Class.new(Array); JSON.parse('[1,[2]]', array_class: c).map { |x| x.class == c } }
        res << t.() { JSON.parse('{"a":1}', symbolize_names: true, create_additions: true) }
        res << t.() { JSON.parse!("[NaN, " + "[" * 120 + "1" + "]" * 120 + "]").flatten.map(&:to_s) }
        res << t.() { JSON.load("[1] x") }
        res << t.() { JSON.load("") }
        res << t.() { JSON.load(nil) }
        res << t.() { JSON.load('[1,{"a":2}]', ->(x) { x }) }
        res << t.() { JSON.parse(nil) }
        res << t.() { JSON.parse(Class.new { def to_str = "[2]" }.new) }
        res << t.() { JSON::Ext::ParserConfig.new(symbolize_names: true).parse('{"a":1}') }
        res << t.() { JSON::Ext::ParserConfig.new(1) }
        res << t.() { JSON::Ext::ParserConfig.allocate.parse("[[1]]") }
        res << t.() { JSON::Parser.new('{"a":1}', symbolize_names: true).then { |pa| [pa.source, pa.parse] } }
        res << t.() { JSON::Coder.new(symbolize_names: true).load('{"a":1}') }
        res
    "##);
}

/// `JSON.generate` without options goes through a user's `to_json`,
/// through `to_s` for an object without one, and writes a Bignum as a
/// number; `to_json` is handed the State at its depth.
#[test]
fn the_generator_calls_to_json_and_to_s() {
    run(r##"
        class Foo; def to_json(*) = '"foo"'; end
        class Bar; def to_s = "bar"; end
        class Baz; def to_json(state) = [state.class.name, state.depth, state.indent].to_json; end
        class Bad; def to_json(*) = 1; end
        S = Struct.new(:a, :b)
        res = []
        res << t.() { JSON.generate([Foo.new, Bar.new, 2**70, -2**70, :sym, nil, true, false, 1, -1]) }
        res << t.() { JSON.generate(Foo.new) }
        res << t.() { JSON.generate(Bar.new) }
        res << t.() { JSON.generate([[Baz.new]]) }
        res << t.() { JSON.pretty_generate([[Baz.new]]) }
        res << t.() { JSON.generate([Bad.new]) }
        res << t.() { JSON.generate([S.new(1, "x")]) }
        res << t.() { [1.to_json, (2**70).to_json, 1.5.to_json, "x".to_json, nil.to_json, true.to_json, false.to_json, :a.to_json, [1].to_json, {"a" => 1}.to_json, Bar.new.to_json] }
        res << t.() { [[1, [2]].to_json(indent: "  ", array_nl: "\n"), {"a" => 1}.to_json(JSON::State.new(space: " "))] }
        res << t.() { JSON.generate([JSON::Fragment.new('{"raw": 1}')]) }
        res << t.() { JSON::Coder.new { |o| o.to_s }.dump([1, Bar.new, :s]) }
        res << t.() { JSON::Coder.new.dump([1, Bar.new]) }
        res << t.() { [JSON[[1, 2]], JSON['[1, 2]'], JSON(Bar.new)] }
        res
    "##);
}

/// `to_json` with no State generates with the default config and makes
/// a State only for a user `to_json` down the tree; a Symbol key is
/// written from its name, escaped as the options ask, and one with a
/// non-UTF-8 name goes through its String.
#[test]
fn to_json_without_a_state_and_symbol_keys() {
    run(r##"
        class Baz; def to_json(state = :none) = [state.class.name, state.depth, state.indent].to_json; end
        h = { hello: "w\u00f6rld", "s" => 1, :"\u00fc\u2028<" => [1, {a: nil}], :"q\"\\" => 2.5 }
        res = []
        res << t.() { [h.to_json, h.to_json(nil), JSON.generate(h), JSON.generate(h, ascii_only: true), JSON.generate(h, script_safe: true)] }
        res << t.() { [h.to_json(indent: " "), JSON.pretty_generate(h)] }
        res << t.() { [{x: Baz.new}.to_json, [[Baz.new]].to_json, {x: [Baz.new]}.to_json(nil)] }
        res << t.() { JSON.generate({"k".encode("UTF-16LE").to_sym => 1}) }
        res << t.() { JSON.generate({"k".b.to_sym => 1, "\xff".b.to_sym => 2}) }
        res << t.() { [{1 => 2, a: 3, "a" => 4}.to_json, {a: 1, "b" => 2}.to_json] }
        class SubStr < String; end
        class K; def to_s = SubStr.new("k\u00e9"); end
        res << t.() { [JSON.generate({K.new => 1}), {K.new => [2]}.to_json] }
        res
    "##);
}

/// A Float the way json's `fpconv_dtoa` writes it — Grisu2 digits,
/// `1e+20`, `0.00001` — and NaN or an infinity only under `allow_nan:`.
#[test]
fn floats_as_fpconv_writes_them() {
    run(r##"
        res = []
        res << [1.0, 1e20, 1e15, 1e14, 123456.789, 1e-5, 1e-6, 1e-7, 0.1, -0.0, 5e-324, 1.7976931348623157e308, 12345678901234567.0,
                0.000123456789, 1.0e-10, 123e-20, 2.0**62, 3.14159, 100.0, 1e16, 9007199254740993.0, 2.2250738585072014e-308, 1.1, 1/3.0].map { |f| JSON.generate(f) }
        res << t.() { JSON.generate([Float::NAN]) }
        res << t.() { JSON.generate([-Float::INFINITY]) }
        res << t.() { JSON.generate([Float::NAN, Float::INFINITY, -Float::INFINITY], allow_nan: true) }
        res << t.() { JSON.dump([Float::NAN]) }
        res
    "##);
}

/// Nesting, key types, the escaping modes, the layout options,
/// `strict:` / `as_json:` and the encoding of what is written.
#[test]
fn generator_options_and_errors() {
    run(r##"
        class Bar; def to_s = "bar"; end
        res = []
        res << t.() { a = []; a << a; JSON.generate(a) }
        res << t.() { h = {}; h["h"] = h; JSON.generate(h) }
        res << t.() { JSON.generate([[[1]]], max_nesting: 2) }
        res << t.() { JSON.generate([[[1]]], max_nesting: 3) }
        res << t.() { JSON.dump([[[1]]], 2) }
        res << t.() { JSON.dump([1, {"a" => nil}]) }
        res << t.() { require "stringio"; io = StringIO.new; r = JSON.dump({"a" => 1}, io); [r.equal?(io), io.string] }
        res << t.() { JSON.generate({1 => 2, nil => 3, :s => 4, 1.5 => 5}) }
        res << t.() { JSON.generate({"a" => 1, a: 2}) }
        res << t.() { JSON.generate({"a" => 1, a: 2}, allow_duplicate_key: false) }
        res << t.() { JSON.generate({"a" => 1, b: 2}, allow_duplicate_key: false) }
        res << t.() { JSON.generate("\u2028/é𝄞<\"\\\x01\x1f", script_safe: true) }
        res << t.() { JSON.generate("\u2028/é𝄞<\"\\\x01\x1f", ascii_only: true) }
        res << t.() { JSON.generate("\u2028/é𝄞", ascii_only: true, script_safe: true) }
        res << t.() { JSON.generate([1, {"a" => [2, {}], "b" => []}], indent: "\t", array_nl: "\n", object_nl: "\n", space: " ", space_before: " ") }
        res << t.() { JSON.pretty_generate({"a" => [1, 2, {"b" => nil}], "c" => {}}) }
        res << t.() { JSON.pretty_generate([]) }
        res << t.() { JSON.generate([1, Object.new], strict: true) }
        res << t.() { JSON.generate([1, :sym], strict: true) }
        res << t.() { JSON.generate({Object.new => 1}, strict: true) }
        res << t.() { JSON.generate([1, Bar.new, Float::NAN], strict: true, as_json: ->(o, is_key) { o.is_a?(Float) ? "nan" : o.to_s }) }
        res << t.() { JSON.generate({Bar.new => 1}, strict: true, as_json: ->(o, is_key) { [o.to_s, is_key].join(":") }) }
        res << t.() { JSON.generate({1 => 1}, strict: true, as_json: ->(o, is_key) { o }) }
        res << t.() { JSON.generate(["\xFF".b]) }
        res << t.() { JSON.generate(["\u3042".b]).bytes }
        res << t.() { JSON.generate(["\u3042".encode("EUC-JP")]).bytes }
        res << t.() { JSON.generate(["a\xFF"]) }
        res << t.() { e = (JSON.generate({foo: "\x82\xAC\xEF".b}) rescue $!); [e.class, e.cause.class, e.invalid_object] }
        res << t.() { class MyStr < String; end; h = {MyStr.new("k") => MyStr.new("v")}; [h.keys[0].class, JSON.generate(h)] }
        res << t.() { class MyStr2 < String; def to_s = "custom"; def to_json(*) = '"J"'; end; JSON.generate({MyStr2.new("k") => MyStr2.new("v")}) }
        res << t.() { JSON.generate({"a" => 1}, JSON::State.new(object_nl: "\n")) }
        res << t.() { JSON.generate(1 << 64, {}) }
        res
    "##);
}

/// `JSON::State`: its accessors, `to_h`, `configure`, what it refuses,
/// and a frozen one generating.
#[test]
fn the_state() {
    run(r##"
        res = []
        res << t.() { JSON::State.new(indent: "  ", max_nesting: 5, allow_nan: true, ascii_only: true, depth: 2, script_safe: true, strict: true, buffer_initial_length: 10).to_h }
        res << t.() { s = JSON::State.new; [s.indent, s.space, s.space_before, s.object_nl, s.array_nl, s.as_json, s.max_nesting, s.depth, s.buffer_initial_length, s.allow_nan?, s.ascii_only?, s.script_safe?, s.strict?, s.check_circular?, s.instance_variables, s.indent.frozen?] }
        res << t.() { s = JSON::State.new; s.indent = "x"; s.max_nesting = false; s.depth = 3; s.buffer_initial_length = -1; s.escape_slash = true; [s.indent, s.max_nesting, s.depth, s.buffer_initial_length, s.script_safe, s.check_circular?] }
        res << t.() { s = JSON::State.new; s.configure(indent: "  ", foo: 1); [s.indent, s.to_h.key?(:foo)] }
        res << t.() { JSON::State.new(indent: 1) }
        res << t.() { JSON::State.new.as_json = nil }
        res << t.() { JSON::State.new.buffer_initial_length = "x" }
        res << t.() { JSON::State.new.freeze.indent = "x" }
        res << t.() { JSON::State.new(indent: "  ").freeze.generate([1]) }
        res << t.() { s = JSON::State.new(indent: "  "); d = s.dup; d.indent = ""; [s.indent, d.indent] }
        res << t.() { [JSON::State.from_state(nil).class.name, JSON::State.from_state({indent: "  "}).indent] }
        res << t.() { JSON::State.generate([1, 2], {space: " "}, nil) }
        res << t.() { JSON::State.equal?(JSON::Ext::Generator::State) }
        res
    "##);
}

// ---------------------------------------------------------------------------
// From the former unit tests in `src/builtins/json.rs`.
// ---------------------------------------------------------------------------

#[test]
fn json_generate_writes_every_string_as_utf8() {
    // CRuby's generator: a UTF-8 string must be well-formed, a
    // BINARY string with well-formed UTF-8 bytes is taken for UTF-8,
    // everything else is transcoded and the transcoding's failure
    // is the GeneratorError's message; `invalid_object` names the
    // string, wherever it sat.
    run_test_once(
        r##"
        require "json"
        e = ->(&b) { begin; b.call; rescue JSON::GeneratorError => x; [x.class, x.message, x.invalid_object, x.detailed_message]; end }
        h = ->(s) { s.unpack1("H*") }
        [e.() { JSON.generate(["a\xFFb"]) },
         e.() { JSON.generate(["a\xE3\x81"]) },
         e.() { JSON.generate({"k" => ["a\xFFb"]}) },
         e.() { JSON.generate({"\xFF" => 1}) },
         e.() { JSON.generate("a\xFFb") },
         [h.(JSON.generate(["abc".b])), JSON.generate(["abc".b]).encoding.to_s],
         h.(JSON.generate(["\xE3\x81\x82".b])),
         e.() { JSON.generate(["\xFF".b]) },
         e.() { JSON.generate(["a\x80".force_encoding("US-ASCII")]) },
         h.(JSON.generate(["\u3042".encode("EUC-JP")])),
         h.(JSON.generate(["\u3042".encode("Shift_JIS")])),
         h.(JSON.generate(["\u3042".encode("UTF-16LE")])),
         h.(JSON.generate(["\u3042".encode("ISO-2022-JP")])),
         h.(JSON.generate({"\u3042".encode("EUC-JP") => 1})),
         e.() { JSON.generate(["a\xA4".force_encoding("EUC-JP")]) },
         e.() { JSON.generate(["a".encode("UTF-16LE").byteslice(0, 1)]) }.first(2),
         e.() { JSON.generate(["abc".force_encoding("UTF-7")]) }.first(2),
         e.() { JSON.dump(["a\xFFb"]) },
         JSON.generate(["\u3042"]).bytes]
        "##,
    );
}

#[test]
fn json_parse_reads_the_source_as_utf8() {
    // `convert_encoding`: a UTF-8 source is read as it is, ill-formed
    // bytes and all; a BINARY source is taken for UTF-8; any other
    // encoding is transcoded first, and its failure is an
    // `Encoding::*Error`. Every string in the result is UTF-8, and a
    // key is frozen.
    run_test_once(
        r##"
        require "json"
        e = ->(&b) { begin; b.call; rescue => x; [x.class, x.message]; end }
        d = ->(v) { v.map { |s| [s.unpack1("H*"), s.encoding.to_s, s.valid_encoding?] } }
        [d.(JSON.parse("[\"a\xFFb\"]")),
         d.(JSON.parse("[\"a\xE3\x81\"]")),
         d.(JSON.parse("[\"abc\"]".b)),
         d.(JSON.parse("[\"\xE3\x81\x82\"]".b)),
         d.(JSON.parse("[\"\xFF\"]".b)),
         d.(JSON.parse("[\"\u3042\"]".encode("EUC-JP"))),
         d.(JSON.parse("[\"\u3042\"]".encode("Shift_JIS"))),
         d.(JSON.parse("[\"\u3042\"]".encode("UTF-16LE"))),
         d.(JSON.parse("[\"abc\"]".force_encoding("US-ASCII"))),
         e.() { JSON.parse("[\"a\x80\"]".force_encoding("US-ASCII")) },
         e.() { JSON.parse("[\"\xA4\"]".force_encoding("EUC-JP")) },
         e.() { JSON.parse("[\"a\"]".encode("UTF-16LE").byteslice(0, 7)) },
         e.() { JSON.parse("[1]".force_encoding("UTF-7")) },
         e.() { JSON.parse("[\"\\ud83c\"]") }.first,
         d.(JSON.parse("[\"\\ud83c\\udf63\"]")),
         JSON.parse("{\"a\":1}").keys.map { |k| [k.frozen?, k.encoding.to_s] },
         d.(JSON.parse("{\"\u3042\":1}".encode("EUC-JP")).keys),
         e.() { JSON.parse("x") }.first,
         e.() { JSON.parse(nil) },
         e.() { JSON.parse(Object.new) }.first,
         JSON.parse(Class.new { def to_str = "[2]" }.new)]
        "##,
    );
}

#[test]
fn json_parse_scalars() {
    run_tests(&[
        r#"require "json"; JSON.parse("null")"#,
        r#"require "json"; JSON.parse("true")"#,
        r#"require "json"; JSON.parse("false")"#,
        r#"require "json"; JSON.parse("42")"#,
        r#"require "json"; JSON.parse("-7")"#,
        r#"require "json"; JSON.parse("0")"#,
        r#"require "json"; JSON.parse("3.14")"#,
        r#"require "json"; JSON.parse("-0.5")"#,
        r#"require "json"; JSON.parse("1e10")"#,
        r#"require "json"; JSON.parse("2.5E-3")"#,
        r#"require "json"; JSON.parse("1e+2")"#,
        r#"require "json"; JSON.parse("\"hello\"")"#,
        r#"require "json"; JSON.parse("\"\"")"#,
    ]);
}

#[test]
fn json_parse_string_escapes() {
    run_tests(&[
        r#"require "json"; JSON.parse("\"line1\\nline2\"")"#,
        r#"require "json"; JSON.parse("\"tab\\there\"")"#,
        r#"require "json"; JSON.parse("\"back\\\\slash\"")"#,
        r#"require "json"; JSON.parse("\"quote\\\"here\"")"#,
        r#"require "json"; JSON.parse("\"slash\\/ok\"")"#,
        r#"require "json"; JSON.parse("\"bs\\b\"")"#,
        r#"require "json"; JSON.parse("\"ff\\f\"")"#,
        r#"require "json"; JSON.parse("\"cr\\r\"")"#,
        r#"require "json"; JSON.parse("\"\\u0041\"") == "A""#,
        r#"require "json"; JSON.parse("\"\\u00e9\"") == "é""#,
        r#"require "json"; JSON.parse("\"\\uD83D\\uDE00\"") == "😀""#,
    ]);
}

#[test]
fn json_parse_and_generate_repeatedly() {
    // Under the JIT: the parser's value stack and the generator's
    // buffers across many calls.
    run_test(
        r#"
        require "json"
        data = JSON.parse('{"name": "Nokogiri (鋸)", "a":[1,{"b":true}],"c":null, "d": 1.5e3}')
        s = "tab\there\nnewline\r\nand\\backslash\"quote"
        [data, JSON.generate(data), JSON.parse(JSON.generate(s)) == s, JSON.pretty_generate(data)]
        "#,
    );
}

#[test]
fn json_generate_collections() {
    run_tests(&[
        r#"require "json"; JSON.generate([])"#,
        r#"require "json"; JSON.generate([1, 2, 3])"#,
        r#"require "json"; JSON.generate([[1], [2]])"#,
        r#"require "json"; JSON.generate({})"#,
        r#"require "json"; JSON.generate({"a" => 1})"#,
        r#"require "json"; JSON.generate({"a" => [true, false, nil]})"#,
        r#"require "json"; JSON.generate({"a" => {"b" => 1}})"#,
        r#"require "json"; JSON.generate("line\n\ttab\"q\\b\b\f\r")"#,
    ]);
}

/// `JSON.generate(obj, opts)` and `State.new(opts)`: the frozen copies
/// made of unfrozen `indent:` / `space:` / `object_nl:` Strings stay
/// reachable while `as_json:`'s `#to_proc` runs, which collects here.
#[test]
fn json_generator_options_survive_collection_in_to_proc() {
    run(r##"
        class JsonGcProc
          def to_proc
            GC.start
            $json_junk = Array.new(2000) { "j" * 40 }
            proc { |o, is_key| o.to_s }
          end
        end
        r = st = nil
        20.times do
          r = JSON.generate({"a" => [1, 2]}, indent: "  ".dup, object_nl: "\n".dup, as_json: JsonGcProc.new)
          st = JSON::State.new(indent: "\t".dup, space: " ".dup, as_json: JsonGcProc.new)
        end
        GC.start
        [r, st.indent, st.space]
    "##);
}

/// `ParserConfig.new(opts)` and `Parser.parse(source, opts)`: a
/// `decimal_class:` whose `respond_to?` takes `on_load:`'s proc out of
/// `opts` and collects, and whose `try_convert` collects during the
/// parse. The proc read before that stays reachable, held by nothing
/// but the config.
#[test]
fn json_parser_options_survive_collection_in_decimal_class() {
    run(r##"
        class JsonGcDecimal
          def self.respond_to?(m, priv = false)
            if m == :try_convert && $json_opts
              $json_opts.delete(:on_load)
              $json_opts = nil
              GC.start
              $json_junk = Array.new(2000) { proc { 1 } }
            end
            super
          end
          def self.try_convert(s) = (GC.start; $json_junk = Array.new(2000) { proc { 2 } }; s.to_f)
        end
        # The proc is made by `eval`, so that no frame here holds it.
        def json_gc_opts = {on_load: eval("proc { |x| x.is_a?(Float) ? x * 2 : x }"), decimal_class: JsonGcDecimal}
        r = []
        3.times do
          $json_opts = json_gc_opts
          cfg = JSON::Ext::ParserConfig.new($json_opts)
          GC.start
          r << cfg.parse("[1.5, 2]")
          $json_opts = json_gc_opts
          r << JSON::Ext::Parser.parse("[2.5, 3]", $json_opts)
        end
        r.uniq
    "##);
}

/// `ParserConfig#parse(source)`: a source whose `#to_str` initializes
/// the ParserConfig again, with an `on_load:` proc of its own, and
/// collects. The proc the config held before stays reachable for the
/// parse. Both procs double a Float, so the answer is the same whichever
/// one the parse uses.
#[test]
fn json_parser_config_parse_survives_reinitialize_in_to_str() {
    run(r##"
        class JsonGcSrc
          def to_str
            $json_cfg.send(:initialize, {on_load: eval("proc { |x| x.is_a?(Float) ? x * 2 : x }")})
            GC.start
            $json_junk = Array.new(2000) { proc { 1 } }
            "[1.5, 2]"
          end
        end
        # The proc is made by `eval`, so that no frame here holds it.
        def json_gc_cfg = JSON::Ext::ParserConfig.new({on_load: eval("proc { |x| x.is_a?(Float) ? x * 2 : x }")})
        r = []
        3.times do
          $json_cfg = json_gc_cfg
          r << $json_cfg.parse(JsonGcSrc.new)
        end
        r.uniq
    "##);
}

/// `JSON.generate` goes on with the State a `to_json` is handed, with
/// what a `to_json` leaves on that State, and with the Array or Hash it
/// is writing. Ruby it runs later can take each of them away and
/// collect: a key's `to_s` gives the State an `indent:` again after a
/// `to_json` in a nested Array gave it one (the same text, so the
/// answer is the same whichever of the two is written); a `to_json`
/// that keeps no hold of the State is followed by a collection before
/// the next one is handed it; a `to_json` takes its Array off the
/// outer one, and a key's `to_s` its Hash.
#[test]
fn json_generator_survives_collection_in_to_json_and_to_s() {
    run(r##"
        class JsonGcSetIndent
          def to_json(state, *)
            state.indent = "  ".dup
            $json_st = state
            "1"
          end
        end
        class JsonGcResetIndent
          def initialize(n) = @n = n
          def to_s
            $json_st.indent = "  ".dup
            GC.start
            $json_junk = Array.new(2000) { "j" * 40 }
            "k#{@n}"
          end
        end
        class JsonGcStateName
          def to_json(state, *) = state.class.name.inspect
        end
        class JsonGcCollectingKey
          def initialize(n) = @n = n
          def to_s
            GC.start
            $json_junk = Array.new(2000) { Object.new }
            "c#{@n}"
          end
        end
        class JsonGcTakeArray
          def to_json(*)
            $json_outer[0] = nil
            GC.start
            $json_junk = Array.new(2000) { [7, 7, 7, 7, 7, 7] }
            "1"
          end
        end
        class JsonGcTakeHash
          def initialize(n) = @n = n
          def to_s
            $json_outer[0] = nil
            GC.start
            $json_junk = Array.new(2000) { {zz: 1} }
            "k#{@n}"
          end
        end
        r = []
        3.times do
          r << JSON.generate([[JsonGcSetIndent.new], {JsonGcResetIndent.new(1) => JsonGcSetIndent.new, JsonGcResetIndent.new(2) => 2}],
                             array_nl: "\n", object_nl: "\n")
          r << JSON.generate([[JsonGcStateName.new], {JsonGcCollectingKey.new(1) => JsonGcStateName.new}])
          $json_outer = [[JsonGcTakeArray.new, "a" * 3, "b" * 3, "c" * 3]]
          r << JSON.generate($json_outer)
          $json_outer = [{JsonGcTakeHash.new(1) => 1, "s" => 2, JsonGcTakeHash.new(2) => 3}]
          r << JSON.generate($json_outer)
        end
        r.uniq
    "##);
}

/// The State a `to_json` is handed, made three Arrays down, and what a
/// `to_json` leaves on it, are held until the generation ends, where
/// Ruby cannot reach them: a key's `to_s` empties every Array holding a
/// State that `ObjectSpace.each_object` finds, drops its own reference
/// (and gives the State an `indent:` again, after a `to_json` gave it
/// one), and collects before the next `to_json` is handed the State.
#[test]
fn json_generator_roots_out_of_ruby_reach() {
    run(r##"
        class JsonEoTo
          def to_json(state, *)
            $json_st = state
            state.indent = "  ".dup if $json_set
            "1"
          end
        end
        class JsonEoKey
          def initialize(n) = @n = n
          def to_s
            $json_st.indent = "  ".dup if $json_set && $json_st
            ObjectSpace.each_object(Array) { |a| a.clear if !a.frozen? && a.any? { JSON::State === _1 } }
            $json_st = nil
            GC.start
            $json_junk = Array.new(20000) { "j" * 40 }
            "k#{@n}"
          end
        end
        r = []
        [false, true].each do |set|
          $json_set = set
          3.times do
            r << JSON.generate([[[JsonEoTo.new]], {JsonEoKey.new(1) => JsonEoTo.new, JsonEoKey.new(2) => [2]}, JsonEoTo.new],
                               array_nl: "\n", object_nl: "\n")
          end
        end
        r.uniq
    "##);
}

/// The generator walks the live Hash, as `rb_hash_foreach` does (#2958):
/// what a `to_json` or a key's `to_s` did to a pair that is still to come
/// shows, a deleted one is not written, and the pair being written may
/// itself be deleted, and collected. Up to 8 pairs, over 8, and by
/// identity.
#[test]
fn json_generator_walks_the_live_hash() {
    run_test_once(
        r##"
        require "json"
        class JsonLiveVal
          def initialize(&b) = @b = b
          def to_json(*) = (@b.call; GC.start; "0")
        end
        class JsonLiveKey
          def initialize(&b) = @b = b
          def to_s = (@b.call; GC.start; "a" * 3)
        end
        acts = [
          ->(h) { h.delete(:b) },
          ->(h) { h.delete(:p) },
          ->(h) { h.delete(h.keys[1]) },
          ->(h) { h.clear },
          ->(h) { h.delete_if { |k, _| k != :c } },
          ->(h) { h[:b] = "new" * 3 },
          ->(h) { h[:zz] = 1 },
          ->(h) { h.merge!(zz: 1) },
          ->(h) { h.merge!((1..20).to_h { [_1, _1] }) },
        ]
        res = []
        [0, 12].each do |pad|
          [false, true].each do |ident|
            acts.each do |act|
              3.times do |where|
                h = {}
                h.compare_by_identity if ident
                h[:p] = "pp"
                done = false
                once = -> { act.(h) unless done; done = true }
                case where
                when 0 then h["a"] = JsonLiveVal.new(&once)
                when 1 then h[JsonLiveKey.new(&once)] = "va" * 5
                when 2 then h["a"] = {"in" => [1, JsonLiveVal.new(&once)], "in2" => 2}
                end
                h[:b] = "b" * 9
                pad.times { h["x#{_1}"] = "x" * _1 }
                h[:c] = [3, {}]
                res << (JSON.generate(h) rescue [$!.class, $!.message])
                # The walk is over, however it ended.
                h[:later] = 1
                res << h.size
              end
            end
          end
        end
        res
        "##,
    );
}
