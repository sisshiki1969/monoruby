extern crate monoruby;
use monoruby::tests::*;

use crate::prebuild_host_extension;

// The yajl-ruby gem's own C extension (yajl.so, over the YAJL library),
// rebuilt from the host gem's sources against the C API layer
// (`prebuild_host_extension`). Every case is compared against the host
// CRuby running the same extension, error messages included.
//
// `require "rubygems"` first: the harness spawns the reference CRuby with
// `--disable=gems`, and yajl-ruby is an ordinary gem.

/// What `Yajl::Parser.parse` builds: objects, arrays and scalars,
/// `symbolize_keys`, an empty or blank input (nil), an unterminated
/// object (the part built so far — the extension ignores the status of
/// its final flush), an IO source, big integers and float overflow, UTF-8
/// results, the chunked form with `on_parse_complete`, and `check_utf8:
/// false` letting invalid bytes through.
#[test]
fn yajl_parse_values() {
    prebuild_host_extension("yajl");
    run_test_once(
        r##"
        require "rubygems"
        require "yajl"
        require "stringio"
        res = []
        res << Yajl::Parser.parse('{"a":1,"b":[1,2.5,"x",null,true,false,-0,1e3]}')
        res << Yajl::Parser.parse('{"a":{"b":1}}', symbolize_keys: true)
        res << Yajl::Parser.parse('{"a":{"b":1}}', symbolize_names: true)
        res << [Yajl::Parser.parse("3"), Yajl::Parser.parse('"x"'), Yajl::Parser.parse("true"), Yajl::Parser.parse("null")]
        res << [Yajl::Parser.parse(""), Yajl::Parser.parse("  \n")]
        res << [Yajl::Parser.parse("{"), Yajl::Parser.parse('{"a":[1,'), Yajl::Parser.parse('[1,{"a"')]
        res << Yajl::Parser.parse(StringIO.new('[1,2]'))
        r = []
        res << [Yajl::Parser.parse(StringIO.new('{"k":"v"}' * 3 + "  "), {}, 4) { |o| r << o }, r]
        res << Yajl::Parser.parse('[12345678901234567890, 1e400, -0.0, 1.5e3, 0.1]')
        res << Yajl::Parser.parse('["é😀", "\\u00e9", "\\ud83d\\ude00", "a\\/b\\n\\t\\"\\\\"]').map { |s| [s.bytes, s.encoding.name] }
        p1 = Yajl::Parser.new
        r = []
        p1.on_parse_complete = ->(o) { r << o }
        p1 << '{"a"'
        p1 << ':1}{"b"'
        p1 << ':2} [3'
        p1 << ', 4] 5 '
        res << r
        p1 << '"s"'
        res << r
        p1 = Yajl::Parser.new
        res << p1.parse('{"a":1}')
        res << Yajl::Parser.parse("[\"\xff\"]", check_utf8: false).first.bytes
        res << Yajl::Parser.parse('["a"]').first.encoding.name
        res << Yajl::Parser.parse("/* c */ [1, // line\n 2]")
        res << [Yajl::MAX_DEPTH, Yajl::Parser.parse("[" * 130 + "]" * 130).flatten]
        r = []
        Yajl::Parser.parse('{"a":1} {"a":2} 3') { |o| r << o }
        res << r
        r = []
        Yajl::Parser.new.parse("[1] [2]", 10) { |o| r << o }
        res << r
        res << [Yajl.load('{"a":1}'), Yajl.load('[1]', symbolize_keys: true)]
        res
        "##,
    );
}
