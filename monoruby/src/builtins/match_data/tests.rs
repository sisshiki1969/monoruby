use crate::tests::*;

// The haystack is snapshotted at match time (zero-copy shared
// substring + CoW): mutating the subject afterwards must not
// change the MatchData or `$~`.
#[test]
fn match_data_haystack_snapshot() {
    run_tests(&[
        r##"
        s = "hello world foo bar baz " * 10
        m = s.match(/world (\w+)/)
        before = [m[0], m[1], m.pre_match.bytesize, m.string.dup]
        s << "tail"
        s.setbyte(6, 33)
        after = [m[0], m[1], m.pre_match.bytesize, m.string]
        [before == after, m.string.include?("world"), s.getbyte(6)]
        "##,
        r##"
        big = "x" * 100 + "needle" + "y" * 100
        rest = big.byteslice(50..)
        mt = rest.match(/needle/)
        big.setbyte(150, 33)
        [mt[0], mt.pre_match.bytesize, mt.post_match.bytesize]
        "##,
        // Subjects that die before the MatchData does (the snapshot
        // must keep the haystack alive through GC).
        r##"
        mds = 20.times.map { |i| ("p#{i} " + "x" * 64 + " needle#{i}").match(/needle\d+/) }
        GC.start
        mds.each_with_index.map { |m, i| m[0] == "needle#{i}" && m.string.start_with?("p#{i}") }.all?
        "##,
    ]);
}

/// The probes of the `match_data_inspect_*` tests: `#inspect` of
/// each match under `Encoding.default_external = enc`, as bytes
/// and encoding, or the error it raises.
fn inspect_probe(enc: &str, matches: &str) -> String {
    format!(
        r##"
        $VERBOSE = nil
        sj = ->(s) {{ s.dup.force_encoding("Windows-31J") }}
        eu = ->(s) {{ s.dup.force_encoding("EUC-JP") }}
        l1 = ->(s) {{ s.dup.force_encoding("ISO-8859-1") }}
        ext = Encoding.default_external
        Encoding.default_external = "{enc}"
        res = [{matches}].map do |m|
          begin
            s = m.call.inspect
            [s.b, s.encoding.to_s]
          rescue => e
            [e.class.to_s, e.message]
          end
        end
        Encoding.default_external = ext
        res
        "##
    )
}

/// The matches every result encoding is probed with (#1907): group
/// names are copied byte for byte, captures are `String#inspect`ed.
const INSPECT_MATCHES: &str = r##"
          -> { /(?<a>x)/.match("x") },
          -> { /x/.match("x") },
          -> { /é/.match("é") },
          -> { /(x)(y)?(z)?/.match("x") },
          -> { /(é)(y)?/.match("é") },
          -> { /(?<é>x)/.match("x") },
          -> { /(?<é>é)/.match("é") },
          -> { /(?<é>é)?x/.match("x") },
          -> { /(?<é>x)(?<ü>y)/.match("xy") },
          -> { /(?<a>é)/.match("é") },
          -> { /(?<é>x)é/.match("xé") },
          # A capture outside the whole match: the name has made the
          # BINARY buffer non-ASCII by the time a non-ASCII capture comes.
          -> { /(?=(?<é>é))/.match("é") },
          -> { /(?=(?<a>é))/.match("é") },
          -> { /(?=(?<é>x)(?<ü>é))/.match("xé") },
          -> { /(?<é>foo)(?<b>bar)(?<é>BAZ)?/.match("foobar") },
          -> { Regexp.new(sj["(?<n\x87]>x)"]).match("x") },
          -> { Regexp.new(sj["(?<n\x87]>x)\x87]"]).match(sj["x\x87]"]) },
          -> { Regexp.new(sj["(?<n\x87]>\x87])"]).match(sj["\x87]"]) },
          -> { Regexp.new(sj["(?<n>\x87])"]).match(sj["\x87]"]) },
          -> { Regexp.new(eu["(?<\xA4\xA2>x)"]).match("x") },
          -> { Regexp.new(eu["(?<\xA4\xA2>\xA4\xA2)"]).match(eu["\xA4\xA2"]) },
          -> { Regexp.new(eu["(?<n>\xA4\xA2)x"]).match(eu["\xA4\xA2x"]) },
          -> { Regexp.new(l1["(?<n\xE9>\xE9)"]).match(l1["\xE9"]) },
          -> { Regexp.new(l1["(?<n\xE9>x)"]).match("x") },
          -> { /(?<a>.)/n.match("\xff".b) },
          -> { /(?<a>.)(.)?/m.match("\n") },
          -> { /(?<a>.)/.match("\"") },
          -> { "x" =~ /(?<é>x)/; $~ },
          -> { r = nil; "xéy".gsub(/(?<é>é)/) { r = $~; "" }; r },
    "##;

#[test]
fn match_data_inspect_utf8() {
    run_test(&inspect_probe("UTF-8", INSPECT_MATCHES));
}

#[test]
fn match_data_inspect_us_ascii() {
    run_test(&inspect_probe("US-ASCII", INSPECT_MATCHES));
}

#[test]
fn match_data_inspect_binary() {
    run_test(&inspect_probe("ASCII-8BIT", INSPECT_MATCHES));
}

#[test]
fn match_data_inspect_windows_31j() {
    run_test(&inspect_probe("Windows-31J", INSPECT_MATCHES));
}

#[test]
fn match_data_inspect_euc_jp() {
    run_test(&inspect_probe("EUC-JP", INSPECT_MATCHES));
}

#[test]
fn match_data_inspect_iso_8859_1() {
    run_test(&inspect_probe("ISO-8859-1", INSPECT_MATCHES));
}

/// `rb_inspect` escapes the BINARY rendering where it is embedded,
/// and the captures are not `String#inspect` dispatched.
#[test]
fn match_data_inspect_embedded() {
    run_test(
        r##"
        $VERBOSE = nil
        ext = Encoding.default_external
        res = ["UTF-8", "US-ASCII", "ASCII-8BIT"].map do |enc|
          Encoding.default_external = enc
          m = /(?<é>x)/.match("x")
          [[m], ["é", m], {a: m}, "#{m.inspect}!"].map { |o|
            s = o.is_a?(String) ? o : o.inspect
            [s.b, s.encoding.to_s]
          }
        end
        Encoding.default_external = ext
        class String
          alias_method :__inspect_1907, :inspect
          def inspect = "REDEFINED"
        end
        r = /(?<a>x)/.match("x").inspect
        class String
          alias_method :inspect, :__inspect_1907
        end
        res << r
        "##,
    );
}

/// A match found by a substring search has no Regexp until one is
/// asked for (`#regexp`, `#==`), and inspects in a form of its own.
#[test]
fn match_data_inspect_substring_match() {
    run_test(&inspect_probe(
        "UTF-8",
        r##"
          -> { "abc".sub("b", "x"); $~ },
          -> { "aéc".sub("é", "x"); $~ },
          -> { "abc".gsub("b", "x"); $~ },
          -> { "a.c".sub(".", "x"); $~ },
          -> { sj["a\x87]c"].sub(sj["\x87]"], "x"); $~ },
          -> { s = +"abc"; s.sub!("b", "x"); $~ },
          -> { "abc".sub("b", "x"); m = $~; m.regexp; m },
          -> { "aéc".sub("é", "x"); m = $~; m.regexp; m },
          -> { "abc".sub("b", "x"); m = $~; "abc".sub("b", "y"); m == $~; m },
          -> { "abc".sub("b", "x"); m = $~; "abd".sub("b", "y"); m == $~; m },
          -> { "abc".sub("b", "x"); m = $~; m.names; m.named_captures; m[0]; m.to_a; m },
            "##,
    ));
    run_test(
        r##"
        "abc".sub("b", "x")
        m = $~
        [m.regexp.equal?(m.regexp), m.regexp.source, m == m, m.inspect, m.to_s.encoding.to_s]
        "##,
    );
    // `rb_sprintf` takes a UTF-16 string for the C string its bytes
    // make.
    run_test(
        r##"
        u = ->(s) { s.encode("UTF-16LE") }
        [u["abc"], u["a\u3042\u3043c"]].zip([u["b"], u["\u3042\u3043"]]).map do |s, pat|
          s.sub(pat, u["x"])
          begin
            i = $~.inspect
            [i.b, i.encoding.to_s]
          rescue => e
            [e.class.to_s, e.message]
          end
        end
        "##,
    );
}

/// `MatchData#to_s` is in the subject's encoding.
#[test]
fn match_data_to_s_encoding() {
    run_test(
        r##"
        [
          /(?<a>x)/.match("x").to_s,
          /é/.match("é").to_s,
          /./n.match("\xff".b).to_s,
          /x/.match("x".encode("Windows-31J")).to_s,
          /x/.match("x".force_encoding("US-ASCII")).to_s,
        ].map { |s| [s.b, s.encoding.to_s] }
        "##,
    );
}

/// `Kernel#p` shows a rendering through `rb_inspect`: one in another
/// encoding than the result encoding is escaped, a BINARY one byte by
/// byte.
#[test]
fn match_data_inspect_p() {
    run_test(
        r##"
        $VERBOSE = nil
        ext = Encoding.default_external
        bin = Object.new
        def bin.inspect = "caf\xC3\xA9".b
        broken = Object.new
        def broken.inspect = "\xFF\u3042"
        sjis = Object.new
        def sjis.inspect = "\x87]".dup.force_encoding("Windows-31J")
        res = ["UTF-8", "US-ASCII", "ASCII-8BIT", "Windows-31J"].map do |enc|
          Encoding.default_external = enc
          r, w = IO.pipe
          $stdout = w
          begin
            p /(?<é>x)/.match("x"), /(?<a>é)/.match("é"), /é/.match("é")
            p bin, broken, sjis, "é", :é, nil
          ensure
            $stdout = STDOUT
          end
          w.close
          r.read.b
        end
        Encoding.default_external = ext
        res
        "##,
    );
}

#[test]
fn match_data() {
    run_tests(&[
        r##"/(foo)(bar)(BAZ)?/.match("foobarbaz").to_s"##,
        r##"/(foo)(bar)(BAZ)?/.match("foobarbaz").inspect"##,
        r##"/(?<a>foo)(?<b>bar)(?<c>BAZ)?/.match("foobarbaz").inspect"##,
        r##"/(?<a>foo)(?<b>bar)(BAZ)?/.match("foobarbaz").inspect"##,
        r##"/(?<a>foo)(?<b>bar)(?<a>BAZ)?/.match("foobarbaz").inspect"##,
        r##"/(foo)(bar)(BAZ)?/.match("foobarbaz").captures"##,
    ]);
}

#[test]
fn match_data_binary_n_byte_safe() {
    // `/n` regex matches per *byte*. On a haystack whose bytes
    // are not valid UTF-8 char boundaries (e.g. a single high
    // byte under ASCII-8BIT), `MatchDataInner::at` previously
    // sliced `&str` and aborted (`panic_nounwind` across the
    // builtin's extern "C" boundary). The byte-slice path must
    // return the matched bytes intact.
    run_tests(&[
        r##"/./n.match("\xC3\xA9".dup.force_encoding(Encoding::ASCII_8BIT)).to_a"##,
        r##"/./n.match("\xC3\xA9".dup.force_encoding(Encoding::ASCII_8BIT))[0]"##,
        r##"/./n.match("\xC3\xA9".dup.force_encoding(Encoding::ASCII_8BIT)).pre_match"##,
        r##"/./n.match("\xC3\xA9".dup.force_encoding(Encoding::ASCII_8BIT)).post_match"##,
        // Sanity: ASCII haystack still works through the same path.
        r##"/(\w)(\w)/.match("abc").to_a"##,
        r##"/(\w)(\w)/.match("abc")[0..]"##,
        r##"/(\w)(\w)/.match("abc").pre_match + /(\w)/.match("abc").post_match"##,
    ]);
}

#[test]
fn match_data_deconstruct_keys() {
    run_test(
        r##"
            m = /(?<f>foo)(?<b>bar)(?<c>baz)/.match("foobarbaz")
            [m.deconstruct_keys(nil), m.deconstruct_keys([:f]),
             m.deconstruct_keys([]), m.deconstruct_keys([:f, :a, :b]),
             m.deconstruct_keys([:f, :b, :x])]
            "##,
    );
    // No named captures -> empty hash.
    run_test(r##"/(foo)(bar)/.match("foobar").deconstruct_keys(nil)"##);
    run_test_error(r##"/(?<f>x)/.match("x").deconstruct_keys(1)"##);
    run_test_error(r##"/(?<f>x)/.match("x").deconstruct_keys("asd")"##);
    // Non-Symbol key with array length == named-capture count -> TypeError.
    run_test_error(r##"/(?<f>x)(?<g>y)/.match("xy").deconstruct_keys(['s', :g])"##);
    // Array longer than named captures -> {} (early return, no type check).
    run_test(r##"/(?<f>x)/.match("x").deconstruct_keys(['s', :f])"##);
}

#[test]
fn match_data_dup_names_eq() {
    run_tests(&[
        r##"/(?<hay>hay)(?<dot>\.)(?<hay>hay)/.match("hay.hay").names"##,
        r##"/\A(?<a>.)(?<b>.)(?<b>.)(?<a>.)?\z/.match("012").named_captures"##,
        r##"/(?<a>.)(?<b>.)?/.match("0").named_captures(symbolize_names: true)"##,
        r##"/(?<a>.)(?<b>.)?/.match("02").named_captures(symbolize_names: false)"##,
        r##"/(?<f>foo)|(?<f>bar)/.match("bar")[:f]"##,
        r##"/(?<f>foo)|(?<f>bar)/.match("foo")[:f]"##,
        r##"(/(?<a>x)/.match("x")["nope"] rescue $!.class)"##,
        r##"/(a)(b)/.match("ab") == /(a)(b)/.match("ab")"##,
        r##"/(a)(b)/.match("ab").eql?(/(a)(b)/.match("ab"))"##,
        r##"/(a)(b)/.match("ab") == /(a)(b)/.match("xab")"##,
        r##"/(a)/.match("a") == "a""##,
    ]);
}

#[test]
fn match_data_index() {
    run_tests(&[
        r##"/(foo)(bar)(BAZ)?/.match("foobarbaz")[-100]"##,
        r##"/(foo)(bar)(BAZ)?/.match("foobarbaz")[-1]"##,
        r##"/(foo)(bar)(BAZ)?/.match("foobarbaz")[0]"##,
        r##"/(foo)(bar)(BAZ)?/.match("foobarbaz")[100]"##,
        r##"/(foo)(?<abc>bar)(BAZ)?/.match("foobarbaz")["abc"]"##,
        r##"/(foo)(?<abc>xxx)?(BAZ)?/.match("foobarbaz")["abc"]"##,
    ]);
    run_test_error(r##"/(foo)(bar)(BAZ)?/.match("foobarbaz")["abc"]"##);
}

#[test]
fn match_data_begin_end_named_via_last_match_size_regexp_pre_post() {
    run_tests(&[
        r##"/(foo)(bar)/.match("foobar").begin(0)"##,
        r##"/(foo)(bar)/.match("foobar").begin(1)"##,
        r##"/(foo)(bar)/.match("foobar").begin(2)"##,
        r##"/(foo)(bar)/.match("foobar").end(0)"##,
        r##"/(foo)(bar)/.match("foobar").end(1)"##,
        r##"/(foo)(bar)/.match("foobar").end(2)"##,
        // nil group
        r##"/(foo)(bar)(BAZ)?/.match("foobar").begin(3)"##,
        r##"/(foo)(bar)(BAZ)?/.match("foobar").end(3)"##,
        r##"/(?<a>foo)(?<b>bar)/.match("foobar").named_captures"##,
        r#"
            "foobar" =~ /(foo)(bar)/
            m = Regexp.last_match
            [m.class.to_s, m[0], m[1], m[2], m.begin(0), m.end(0), m.begin(1), m.end(2)]
            "#,
        r#"
            "hello world" =~ /(\w+)\s(\w+)/
            [Regexp.last_match.begin(1), Regexp.last_match.end(2)]
            "#,
        r#"
            "abc".scan(/(b)/) { }
            [Regexp.last_match.class.to_s, Regexp.last_match[0], Regexp.last_match[1]]
            "#,
        r##"/(foo)(bar)(BAZ)?/.match("foobarbaz").size"##,
        r##"/(foo)(bar)(BAZ)?/.match("foobarbaz").length"##,
        r##"/(foo)(bar)/.match("foobarbaz").regexp.source"##,
        r##"/(foo)(bar)/.match("foobarbaz").string"##,
        r##"/bar/.match("foobarbaz").pre_match"##,
        r##"/bar/.match("foobarbaz").post_match"##,
        r##"/^foo/.match("foobar").pre_match"##,
        r##"/baz$/.match("foobaz").post_match"##,
    ]);
}

#[test]
fn match_data_offset() {
    run_tests(&[
        r##"/(foo)(bar)/.match("foobar").offset(0)"##,
        r##"/(foo)(bar)/.match("foobar").offset(1)"##,
        r##"/(foo)(bar)/.match("foobar").offset(2)"##,
        r##"/(foo)(bar)(BAZ)?/.match("foobar").offset(3)"##,
    ]);
    run_test_error(r##"/(foo)(bar)/.match("foobar").offset(10)"##);
}

#[test]
fn match_data_names_values_at_deconstruct_match_byte_offsets() {
    run_tests(&[
        r##"/(?<a>foo)(?<b>bar)/.match("foobar").names"##,
        r##"/(foo)(bar)/.match("foobar").names"##,
        r##"/(foo)(bar)(baz)/.match("foobarbaz").values_at(0,1,2,3)"##,
        r##"/(foo)(bar)(baz)/.match("foobarbaz").values_at(-1,-2,-100,100)"##,
        r##"/(foo)(bar)(BAZ)?/.match("foobarbaz").deconstruct"##,
        r##"/(foo)(bar)(BAZ)?/.match("foobarbaz").match(0)"##,
        r##"/(foo)(bar)(BAZ)?/.match("foobarbaz").match(3)"##,
        r##"/(foo)(bar)/.match("foobar").match_length(0)"##,
        r##"/(foo)(bar)/.match("foobar").match_length(1)"##,
        r##"/(foo)(bar)(BAZ)?/.match("foobar").match_length(3)"##,
        r##"/(foo)(bar)/.match("foobar").bytebegin(0)"##,
        r##"/(foo)(bar)/.match("foobar").byteend(1)"##,
        r##"/(foo)(bar)/.match("foobar").byteoffset(2)"##,
        r##"/(foo)(bar)(BAZ)?/.match("foobar").byteoffset(3)"##,
        // multibyte: UTF-8, byte offsets differ from char offsets
        r##"/い/.match("あぃい").byteoffset(0)"##,
    ]);
}

#[test]
fn match_data_begin_end_out_of_range() {
    // Index out of range -> IndexError
    run_test_error(r##"/(foo)(bar)/.match("foobar").begin(5)"##);
    run_test_error(r##"/(foo)(bar)/.match("foobar").end(5)"##);
    run_test_error(r##"/(foo)(bar)/.match("foobar").begin(-1)"##);
    run_test_error(r##"/(foo)(bar)/.match("foobar").end(-1)"##);
}

#[test]
fn match_data_allocate_undefined() {
    // CRuby `rb_undef_method`s allocate -> NoMethodError, not the
    // default "allocator undefined" TypeError.
    run_test_error(r##"MatchData.allocate"##);
}

#[test]
fn match_data_index_with_start_length_and_range() {
    run_tests(&[
        r##"/(foo)(bar)(baz)/.match("foobarbaz")[1, 2]"##,
        r##"/(foo)(bar)(baz)/.match("foobarbaz")[0, 4]"##,
        // Out-of-range start -> nil.
        r##"/(foo)(bar)(baz)/.match("foobarbaz")[10, 1]"##,
        // Negative start counts from end.
        r##"/(foo)(bar)(baz)/.match("foobarbaz")[-2, 2]"##,
        r##"/(foo)(bar)(baz)/.match("foobarbaz")[0..2]"##,
        r##"/(foo)(bar)(baz)/.match("foobarbaz")[1..]"##,
        r##"/(foo)(bar)(baz)/.match("foobarbaz")[..2]"##,
        r##"/(foo)(bar)(baz)/.match("foobarbaz")[1...3]"##,
        // Out-of-range start -> nil.
        r##"/(foo)(bar)/.match("foobar")[10..20]"##,
    ]);
}

#[test]
fn match_data_values_at_with_range_and_names() {
    run_tests(&[
        r##"/(?<x>.)(?<y>.)(?<z>.)/.match("abc").values_at(0, 1..2)"##,
        r##"/(?<x>.)(?<y>.)(?<z>.)/.match("abc").values_at(:x, :z)"##,
        // Range past the end pads with nil.
        r##"/(.)(.)(\d+)(\d)/.match("THX1138: The Movie").values_at(0..5)"##,
    ]);
    // Out-of-range Range -> RangeError with CRuby-format message.
    run_test_error(r##"/(.)(.)(\d+)(\d)/.match("THX1138: The Movie").values_at(-6..3)"##);
}

#[test]
fn match_data_position_methods_named_arg() {
    run_tests(&[
        r##"/(?<f>foo)(?<b>bar)/.match("foobar").begin(:f)"##,
        r##"/(?<f>foo)(?<b>bar)/.match("foobar").end("b")"##,
        r##"/(?<f>foo)(?<b>bar)/.match("foobar").bytebegin(:b)"##,
        r##"/(?<f>foo)(?<b>bar)/.match("foobar").byteend("f")"##,
        r##"/(?<f>foo)(?<b>bar)/.match("foobar").byteoffset(:b)"##,
        r##"/(?<f>foo)(?<b>bar)/.match("foobar").offset(:b)"##,
    ]);
    // Unknown name -> IndexError
    run_test_error(r##"/(?<f>foo)/.match("foo").begin(:nope)"##);
}

#[test]
fn match_data_position_methods_negative_arg() {
    // Negative integer arg -> IndexError (no wrap-around).
    run_test_error(r##"/(foo)/.match("foo").begin(-1)"##);
    run_test_error(r##"/(foo)/.match("foo").byteoffset(-1)"##);
    run_test_error(r##"/(foo)/.match("foo").offset(-1)"##);
}

#[test]
fn match_data_string_frozen() {
    // MatchData#string is a single frozen object, the same on every call.
    run_test(
        r##"md = /(.)(\d+)/.match("THX1138"); [md.string, md.string.frozen?, md.string.equal?(md.string)]"##,
    );
}

#[test]
fn match_data_regexp_after_gsub_string() {
    // gsub(String) attaches the (escaped) Regexp to `$~`.
    run_test(r#"'he[[o'.gsub('[', ']'); $~.regexp == /\[/"#);
}

#[test]
fn match_data_result_encoding() {
    run_tests(&[
        // Capture / pre_match / post_match strings inherit the subject's
        // encoding (not a fixed UTF-8/ASCII-8BIT auto-detection).
        r#"s = "abc".dup.force_encoding(Encoding::EUC_JP); \
               m = s.match(/b/); [m.pre_match.encoding.to_s, m.post_match.encoding.to_s]"#,
        r#"s = "abc".dup.force_encoding(Encoding::ISO_8859_1); \
               s.match(/a/).pre_match.encoding.to_s"#,
        r#"md = "haystack".dup.force_encoding("euc-jp").match(/(?<t>t(?<a>ack))/u); \
               [md[:t].encoding.to_s, md[1].encoding.to_s]"#,
        r#"s = "abc".dup.force_encoding(Encoding::EUC_JP); \
               s.match(/(b)(c)/).captures.map { |x| x.encoding.to_s }"#,
    ]);
}

#[test]
fn backref_shared_with_lambda() {
    // A match performed before a lambda is visible as `$~` inside it
    // (lambdas share their defining method frame's special variables).
    run_test(r##"/(?<t>\w+)/ =~ "TEST"; l = -> { Regexp.last_match(:t) }; l.call"##);
    run_test(r##"def m; /(\w)(\w)/ =~ "xy"; -> { $~[0] }.call; end; m"##);
    run_test(r##"/(\w+)/ =~ "abc"; [1].each { }; $1"##);
}

/// A group name is looked up and handed out by its bytes, in the
/// pattern's encoding (#1902): a Windows-31J `(?<n\x87]>…)` is
/// reachable by its symbol and string, and every listing of the
/// names gives it back in Windows-31J. ASCII names of a US-ASCII
/// pattern are US-ASCII; `Regexp#named_captures` keys are BINARY.
#[test]
fn match_data_non_utf8_group_names() {
    run_test_once(
        r##"
            src = <<~'R'.gsub("NAME", "n\x87]").force_encoding("Windows-31J")
              m = 'abbc'.match(/(?<NAME>b+)(?<x>c)/)
              r = [$~[:NAME], $~.names, Regexp.last_match(:NAME), m["NAME"], m.begin(:NAME), m.byteoffset("NAME"),
                   m.values_at(:NAME), m.named_captures, m.named_captures(symbolize_names: true),
                   m.deconstruct_keys(nil), m.deconstruct_keys([:NAME]), m.regexp.names, m.regexp.named_captures,
                   'abbc'[/(?<NAME>b+)/, :NAME], 'abbc'[/(?<NAME>b+)/, "NAME"], 'abbc'.sub(/(?<NAME>b+)/, '<\k<NAME>>'),
                   (m[:zz] rescue $!.class)]
              r << (/(?<NAME>b+)/ =~ 'abbc' && NAME)
              case m
              in {NAME: String => v} then r << v
              end
              r
            R
            show = ->(v) { v.is_a?(Array) || v.is_a?(Hash) ? v.to_a.flatten.map(&show) : (v.respond_to?(:encoding) ? [v.class, v.encoding.to_s, v.to_s.bytes] : v) }
            show.(eval(src))
            "##,
    );
    run_test_once(
        r##"
            m = /(?<a>x)(?<a>y)?(?<b>z)/.match("xz")
            u = Regexp.new("(?<ab>x)".encode("UTF-16LE"))
            r = [m.names, m.named_captures, m.regexp.names, m.regexp.named_captures, m[:a],
                 /(?<a>x)/n.names, Regexp.new("(?<a>x)".encode("EUC-JP")).names, u.names, u.named_captures,
                 "xyz".sub(/(?<a>y)/, '[\k<a>]')]
            show = ->(v) { v.is_a?(Array) || v.is_a?(Hash) ? v.to_a.flatten.map(&show) : (v.respond_to?(:encoding) ? [v.class, v.encoding.to_s, v.to_s.bytes] : v) }
            show.(r)
            "##,
    );
}

/// Every String method that matches a Regexp leaves that Regexp on
/// `$~` (#1946): `$~.regexp`, the group names and `$~[:name]` work
/// after `sub`, `scan`, `index`, `[]`, `partition`, … as they do
/// after `=~`.
#[test]
fn backref_carries_the_regexp() {
    run_test(
        r##"
        re = /(?<n>b)(c)?/
        [
          -> { "abc" =~ re },
          -> { "abc".match(re) },
          -> { "abc".match("b") },
          -> { "abc".sub(re, "x") },
          -> { (+"abc").sub!(re, "x") },
          -> { "abc".sub(re) { "x" } },
          -> { "abc".sub(re, "b" => "x") },
          -> { "abcabc".gsub(re, "x") },
          -> { (+"abcabc").gsub!(re, "x") },
          -> { "abcabc".gsub(re) { "x" } },
          -> { "abcabc".gsub(re, "b" => "x") },
          -> { "abcabc".scan(re) },
          -> { "abcabc".scan(re) { } },
          -> { "abc".index(re) },
          -> { "abcabc".index(re, 2) },
          -> { "abcabc".rindex(re) },
          -> { "abcabc".rindex(re, 3) },
          -> { "abcabc".byteindex(re, 2) },
          -> { "abcabc".byterindex(re, 3) },
          -> { "abc"[re] },
          -> { "abc"[re, 1] },
          -> { "abc"[re, "n"] },
          -> { "abc".slice(re) },
          -> { (+"abc").slice!(re) },
          -> { (+"abc").slice!(re, 1) },
          -> { s = +"abc"; s[re] = "x" },
          -> { s = +"abc"; s[re, 1] = "x" },
          -> { "abc".partition(re) },
          -> { "abcabc".rpartition(re) },
          -> { "bc".start_with?(re) },
          -> { $_ = "abc"; ~re },
          -> { :abc[re] },
          -> { :abc =~ re },
          -> { :abc.match(re) },
          -> { :bc.start_with?(re) },
          -> { re =~ "abc" },
          -> { re === "abc" },
          -> { re.match("abcabc", 2) },
          -> { case "abc" when re then 1 end },
        ].map do |f|
          f.call
          m = $~
          [m.regexp.equal?(re) || m.regexp.source, m.names, (m[:n] rescue $!.class.to_s), m.inspect]
        end
        "##,
    );
    // Inside the block, and for a subject Onigmo walks on its own
    // bytes or that is matched through a surrogate image.
    run_test(
        r##"
        re = /(?<n>b)/
        r = []
        "abcabc".gsub(re) { r << $~[:n]; "" }
        "abcabc".scan(re) { r << $~[:n] << $~.regexp.source }
        "abc".sub(re) { r << $~.names; "" }
        [
          "\x82\xA0b\x82\xA0b".dup.force_encoding("Windows-31J"),
          "\xA4\xA2b\xA4\xA2b".dup.force_encoding("EUC-JP"),
          "a\xffb\xffb".b,
          "a\xE9b\xE9b".dup.force_encoding("ISO-8859-1"),
        ].each do |s|
          [
            -> { s =~ re }, -> { s.sub(re, "x") }, -> { s.gsub(re, "x") }, -> { s.gsub(re) { "" } },
            -> { s.scan(re) }, -> { s.scan(re) { } }, -> { s.index(re) }, -> { s.rindex(re) },
            -> { s.byteindex(re) }, -> { s.byterindex(re) }, -> { s[re] }, -> { s.dup.slice!(re) },
            -> { s.partition(re) }, -> { s.rpartition(re) }, -> { s.split(re, 2) }, -> { re.match(s) },
          ].each do |f|
            f.call
            m = $~
            r << [m.regexp.equal?(re), m[:n], m.pre_match.bytes, m.pre_match.encoding.to_s, m.byteoffset(0)]
          end
        end
        r
        "##,
    );
}

/// A String pattern is a substring search, and its `$~` is the
/// match CRuby's `rb_backref_set_string` records: no Regexp until
/// one is asked for, the `#<MatchData: b>` form, and offsets and
/// `pre_match` over the receiver's own bytes whatever its encoding
/// (not over the image its bytes are matched through).
#[test]
fn backref_of_a_string_pattern() {
    run_test(
        r##"
        r = []
        probe = ->(m) {
          return nil unless m
          i = (m.inspect.b rescue $!.message)
          re = m.regexp
          [i, m.inspect.b, re.source.bytes, re.encoding.to_s, re.options, m.names, m.to_a.map(&:bytes),
           m.pre_match.bytes, m.post_match.bytes, m.pre_match.encoding.to_s, m.offset(0), m.byteoffset(0),
           m.string.bytes, m.string.encoding.to_s]
        }
        [
          ["abcab", "b"],
          ["a.*b.*", ".*"],
          ["aあbあ", "あ"],
          ["abcab".dup.force_encoding("US-ASCII"), "b"],
          ["a\xffb\xfe\xffc".b, "\xff".b],
          ["a\xE9b\xE8\xE9c".dup.force_encoding("ISO-8859-1"), "\xE9".dup.force_encoding("ISO-8859-1")],
          ["\x82\xA0b\x82\xA2\x82\xA0c".dup.force_encoding("Windows-31J"), "\x82\xA0".dup.force_encoding("Windows-31J")],
          ["\xA4\xA2b\xA4\xA4\xA4\xA2c".dup.force_encoding("EUC-JP"), "\xA4\xA2".dup.force_encoding("EUC-JP")],
          ["abcab".encode("UTF-16LE"), "b".encode("UTF-16LE")],
          ["aあbあ".encode("UTF-32BE"), "あ".encode("UTF-32BE")],
        ].each do |s, pat|
          m = nil
          s.sub(pat) { m = $~; "" };            r << probe.(m)
          s.sub(pat, {});                       r << probe.($~)
          s.sub(pat, "");                       r << probe.($~)
          s.dup.sub!(pat, "");                  r << probe.($~)
          s.gsub(pat) { m = $~; "" };           r << probe.(m) << probe.($~)
          s.gsub(pat, {});                      r << probe.($~)
          s.gsub(pat, "");                      r << probe.($~)
          s.dup.gsub!(pat) { "" };              r << probe.($~)
          s.scan(pat);                          r << probe.($~)
          s.scan(pat) { m = $~ };               r << probe.(m) << probe.($~)
          r << probe.(s.match(pat))
        end
        r
        "##,
    );
    // `==` and `hash` go through the Regexp the match stands for.
    run_test(
        r##"
        a = b = c = nil
        "abc".sub("b") { a = $~; "" }
        "abc".sub("b") { b = $~; "" }
        "abd".sub("b") { c = $~; "" }
        d = "abc".match(/b/)
        e = "abc".match(/b/i)
        h = { a => 1 }
        [a == b, a.eql?(b), a.hash == b.hash, a == c, a == d, a.hash == d.hash, d == e, h[b], h[d], h[c],
         a.regexp.equal?(a.regexp), a.dup.regexp.source, a.inspect]
        "##,
    );
}

/// `start_with?` matches at the start only, so a match further on
/// leaves `$~` nil; a wide String separator is walked by a Regexp
/// `split` builds for itself, which is not the caller's match.
#[test]
fn backref_start_with_and_split() {
    run_test(
        r##"
        r = []
        "abc" =~ /a/
        r << "abc".start_with?(/b/) << $~.inspect
        r << "abc".start_with?(/(?<n>a)b/) << $~.inspect << $~[:n]
        r << :abc.start_with?(/b/) << $~.inspect
        # A Symbol whose name is walked on its own bytes: `$~` is over a
        # String made for it.
        sym = "a\xE9b".dup.force_encoding("Windows-1252").to_sym
        r << sym.start_with?(/a./) << $~[0].bytes << $~.post_match.bytes << $~[0].encoding.to_s << $~.regexp.source
        "abc" =~ /a/
        u = ->(s) { s.encode("UTF-16LE") }
        r << u["abcab"].split(u["b"]).size << $~.inspect
        r << "abcab".split("b").size << $~.inspect
        r << "abcab".split(/(?<n>b)/, 2).size << $~.inspect << $~[:n]
        r << "abcab".split(/b/).size << $~.inspect
        r
        "##,
    );
}

/// `MatchData#values_at` gathers the captures in a rooted Array: each
/// is a fresh String, and they were held in a Rust Vec while a later
/// index's `to_int` ran a collection, which freed them.
#[test]
fn values_at_survives_gc_in_to_int() {
    run_test_once(
        r##"
            class I
              def initialize(i) = @i = i
              def to_int = (GC.start; @i)
            end
            md = /(\w+) (\w+) (\w+)/.match("alpha beta gamma")
            r = nil
            5.times { r = md.values_at(1, I.new(2), I.new(3), 0..1, I.new(-1)) }
            r
            "##,
    );
}
