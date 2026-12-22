extern crate monoruby;
use monoruby::tests::*;

// `String#encode` where there is nothing to convert, and the two things
// it read over and over on the way there: the names of its encodings
// and its options Hash.
//
// CRuby's `str_transcode0` answers a copy without opening a converter
// when no decorator is asked for and the bytes are the same in both
// encodings (the two agree, or both are ASCII-compatible and the text
// is 7-bit). monoruby resolved the target by name even when it was
// handed the `Encoding` object, and the receiver's own encoding by name
// as well (#2642); it now knows an object's encoding without a name,
// remembers the names that resolved, and takes the same early return.

/// The copy: a new, unfrozen String under the destination encoding with
/// the receiver's bytes, broken ones included, and nothing of the
/// receiver's but its class.
#[test]
fn encode_without_a_conversion_copies() {
    run_test(
        r##"
        show = ->(v) { [v.class, v.encoding.name, v.bytes, v.frozen?, v.ascii_only?, v.valid_encoding?] }
        res = []
        # To the encoding it has, by object, by name, and by default.
        x = "abc"
        [x.encode, x.encode("UTF-8"), x.encode(Encoding::UTF_8), x.encode("UTF-8", "UTF-8"),
         x.encode(Encoding::UTF_8, Encoding::UTF_8)].each do |y|
          res << show.(y) << y.equal?(x)
          y << "d"
        end
        res << x
        j = "\u3042x"
        res << show.(j.encode("UTF-8")) << show.(j.encode(Encoding::UTF_8)) << show.(j.encode)
        # A frozen receiver, and one with instance variables.
        f = "abc".freeze
        res << f.encode("UTF-8").frozen? << f.encode("UTF-8").equal?(f) << f.encode("US-ASCII").frozen?
        v = "abc".dup
        v.instance_variable_set(:@a, 1)
        res << v.encode("UTF-8").instance_variables << v.encode("US-ASCII").instance_variables
        # Broken bytes are not looked at.
        b = "\xE3\x81"
        res << show.(b.encode("UTF-8")) << show.(b.encode(Encoding::UTF_8))
        res << show.("\xff".b.encode("BINARY")) << show.("\xe9".encode("ISO-8859-1", "ISO-8859-1"))
        res << show.("\xe9".b.encode("ISO-8859-1", "ISO-8859-1"))
        res << show.("\xe9".dup.force_encoding("ISO-8859-1").encode("ISO-8859-2", "ISO-8859-2"))
        # 7-bit text between two ASCII-compatible encodings.
        a = "abc".dup.force_encoding("US-ASCII")
        y = a.encode("UTF-8")
        res << show.(y)
        y << "\u3042"
        res << show.(y) << show.(a)
        l = "abc".encode("ISO-8859-1")
        res << show.(l)
        l << "\xe9".dup.force_encoding("ISO-8859-1")
        res << show.(l) << l.length
        res << show.("abc".encode("US-ASCII")) << show.("abc".encode("Shift_JIS")) << show.("abc".encode("EUC-JP"))
        res << show.("abc".b.encode("UTF-8")) << show.("abc".encode("BINARY")) << show.("abc".encode("UTF-8", "BINARY"))
        res << show.("abc".encode("UTF-8", "ISO-8859-1")) << show.("abc".encode("ISO-8859-1", "US-ASCII"))
        # …but not text that is not 7-bit,
        res << ("\xff".b.encode("UTF-8") rescue $!.class) << ("\xe9".encode("UTF-8", "BINARY") rescue $!.class)
        res << show.("\u3042".encode("Shift_JIS")) << ("\u3042".encode("US-ASCII") rescue $!.class)
        res << ("\xE3\x81".encode("EUC-JP") rescue $!.class)
        # nor an encoding that is not ASCII-compatible.
        w = "\u3042".encode("UTF-16LE")
        res << show.(w.encode("UTF-16LE")) << show.(w.encode(Encoding::UTF_16LE)) << show.(w.encode("UTF-8"))
        res << show.("abc".encode("UTF-16LE")) << show.("abc".encode("UTF-16LE", "UTF-16LE"))
        res << show.("abc".encode("UTF-8", "UTF-16LE")) rescue res << $!.class
        res << show.("".encode("UTF-16LE")) << show.("".encode("UTF-8")) << show.("".encode("UTF-16LE", "UTF-16LE"))
        res << show.("".encode("US-ASCII")) << show.("".b.encode("UTF-8"))
        # Dummy encodings have no converter, whatever the text.
        res << ("abc".encode("UTF-7") rescue $!.class) << ("abc".encode("UTF-16") rescue $!.class)
        res << ("abc".dup.force_encoding("UTF-7").encode("UTF-8") rescue $!.class)
        res << show.("abc".dup.force_encoding("UTF-7").encode("UTF-7"))
        res << show.("abc".dup.force_encoding("UTF-16").encode("UTF-16"))
        res
        "##,
    );
}

/// `encode!` changes the receiver where it stands; with nothing to
/// convert that is a new tag at most.
#[test]
fn encode_bang_without_a_conversion_retags() {
    run_test(
        r##"
        show = ->(v) { [v.class, v.encoding.name, v.bytes, v.frozen?, v.ascii_only?, v.valid_encoding?] }
        res = []
        ["UTF-8", Encoding::UTF_8, "US-ASCII", Encoding::ISO_8859_1, "Shift_JIS", "BINARY", "UTF-16LE"].each do |e|
          x = "abc".dup
          y = x.encode!(e)
          res << y.equal?(x) << show.(x)
          x << "d".encode(x.encoding)
          res << show.(x)
        end
        x = "\u3042".dup
        res << x.encode!("UTF-8").equal?(x) << show.(x) << x.encode!(Encoding::EUC_JP).equal?(x) << show.(x)
        x = "\xE3\x81".dup
        res << show.(x.encode!("UTF-8")) << (x.encode!("EUC-JP") rescue $!.class) << show.(x)
        x = "abc".dup.force_encoding("US-ASCII")
        res << show.(x.encode!("UTF-8", "US-ASCII")) << show.(x.encode!("ISO-8859-1", "UTF-8"))
        f = "abc".freeze
        res << (f.encode!("UTF-8") rescue $!.class) << (f.encode!(Encoding::US_ASCII) rescue $!.class)
        res << (f.encode!("UTF-16LE") rescue $!.class) << (f.encode!("UTF-8", invalid: :replace) rescue $!.class)
        res << show.(f)
        res
        "##,
    );
}

/// `encode` answers in the receiver's class on every path (#2667):
/// `encoded_dup` is `rb_str_dup`, or the converted String given the
/// receiver's class.
#[test]
fn encode_keeps_the_receivers_class() {
    run_test(
        r##"
        class EncSub < String
          def initialize(*) = (super; @made = true)
          attr_reader :made
        end
        show = ->(v) { [v.class, v.encoding.name, v.bytes, v.frozen?, v.made] }
        s = EncSub.new("abc")
        j = EncSub.new("\u3042")
        br = EncSub.new("\xE3\x81")
        w = EncSub.new("\u3042".encode("UTF-16LE"))
        res = []
        # Nothing to convert.
        res << show.(s.encode) << show.(s.encode("UTF-8")) << show.(s.encode(Encoding::UTF_8))
        res << show.(s.encode("US-ASCII")) << show.(s.encode("BINARY")) << show.(j.encode("UTF-8", "UTF-8"))
        res << show.(br.encode("UTF-8")) << show.(w.encode("UTF-16LE"))
        res << show.(EncSub.new("").encode("UTF-8")) << show.(EncSub.new("").encode("UTF-16LE"))
        # A conversion.
        res << show.(s.encode("UTF-16LE")) << show.(j.encode("Shift_JIS")) << show.(w.encode("UTF-8"))
        res << show.(j.encode("EUC-JP").encode("UTF-8"))
        # Options.
        res << show.(br.encode("UTF-8", invalid: :replace))
        res << show.(br.encode("UTF-16LE", invalid: :replace, replace: "?"))
        res << show.(j.encode("US-ASCII", undef: :replace)) << show.(j.encode("US-ASCII", fallback: { "\u3042" => "a" }))
        res << show.(s.encode("UTF-8", universal_newline: true))
        res << show.(EncSub.new("a\nb").encode(crlf_newline: true))
        res << show.(s.encode(xml: :text)) << show.(EncSub.new("a<b").encode(xml: :attr))
        res << show.(EncSub.new("a<b").encode("UTF-8", xml: :text))
        res << show.(EncSub.new("a<b").encode("UTF-16LE", xml: :text))
        # `encode!` is the receiver itself.
        x = EncSub.new("abc")
        res << x.encode!("UTF-8").equal?(x) << x.encode!("US-ASCII").equal?(x) << x.encode!("UTF-16LE").equal?(x)
        res << show.(x)
        # A singleton class is not the class of the copy.
        o = "abc".dup
        def o.shout = upcase
        c = o.encode("UTF-8")
        res << c.class << c.respond_to?(:shout) << o.encode("UTF-16LE").respond_to?(:shout)
        t = EncSub.new("abc")
        def t.shout = upcase
        res << t.encode("UTF-8").class << t.encode("UTF-8").respond_to?(:shout) << t.encode("EUC-JP").class
        res << t.encode("UTF-16LE").class
        res
        "##,
    );
}

/// An encoding is the same one whether it is named by its object, by
/// its name or by any of its aliases, for a source as for a
/// destination. Which conversions exist is not this test's subject
/// (#2668), so each encoding is only compared with itself.
#[test]
fn an_encoding_is_the_same_by_object_and_by_name() {
    run_test_once(
        r##"
        t = ->(&b) { begin; v = b.call; [v.encoding, v.bytes]; rescue => e; [e.class, e.message]; end }
        bad = []
        texts = ["abc", "\u3042", "\u00e9", ""]
        Encoding.list.each do |e|
          names = e.names - %w[locale external filesystem internal]
          texts.each do |s|
            by_object = t.() { s.encode(e) }
            from_object = t.() { s.dup.force_encoding(e).encode("UTF-8", e) }
            bang = t.() { s.dup.encode!(e) }
            bad << [e, s, :bang] unless bang == by_object
            # Each name twice: the first resolves it, the second is
            # answered from what the first found.
            (names + names + names.map(&:downcase) + names.map(&:upcase)).each do |n|
              bad << [e, s, n, :dst] unless t.() { s.encode(n) } == by_object
              bad << [e, s, n, :src] unless t.() { s.dup.force_encoding(e).encode("UTF-8", n) } == from_object
              bad << [e, s, n, :both] unless t.() { s.dup.force_encoding(e).encode(n, n) } == t.() { s.dup.force_encoding(e).encode(e, e) }
            end
          end
        end
        [bad, Encoding.list.size > 90]
        "##,
    );
}

/// The names that resolved are remembered as they were spelled. A name
/// that did not resolve is not, the names that stand for a setting
/// follow the setting, and a String that only shares a remembered
/// name's bytes is still read for what it is.
#[test]
fn encoding_names_are_remembered_as_spelled() {
    run_test(
        r##"
        res = []
        3.times do
          res << "abc".encode("utf-8").encoding.name << "abc".encode("Utf-8").encoding.name
          res << "abc".encode("CP932").encoding.name << "abc".encode("sjis").encoding.name
          res << "\u3042".encode("eucJP").bytes << "\u3042".encode("euc-jp").bytes
          res << "\u3042".encode("UTF-16LE", "utf-8").bytes << "\u3042".encode("EUC-JP").encode("utf-8", "EUC-JP").bytes
          res << ("abc".encode("nope") rescue [$!.class, $!.message])
          res << ("abc".encode("UTF-8", "nope") rescue [$!.class, $!.message])
          res << ("abc".encode("nope", "UTF-8") rescue [$!.class, $!.message])
          res << ("abc".encode("") rescue [$!.class, $!.message])
          res << ("abc".encode("UTF-8\0") rescue $!.class)
          res << ("abc".encode("UTF-8", "UTF-8", crlf_newline: true, cr_newline: true) rescue [$!.class, $!.message])
          res << ("abc".encode("EUC-JP", "UTF-8", crlf_newline: true, cr_newline: true) rescue [$!.class, $!.message])
        end
        # A name in another ASCII-compatible encoding is the same name.
        res << "abc".encode("EUC-JP".dup.force_encoding("US-ASCII")).encoding.name
        res << "abc".encode("EUC-JP".b).encoding.name
        # The same bytes under UTF-16LE are not that String, and are
        # read the way they were before the name was remembered
        # (whatever that way is: CRuby's is a quirk of its own).
        wide = "Big5".dup.force_encoding("UTF-16LE")
        before = ("abc".encode("UTF-8", wide).encoding.name rescue $!.class)
        res << "\u4e2d".encode("Big5").bytes << "\u4e2d".encode("Big5").bytes
        res << (before == ("abc".encode("UTF-8", wide).encoding.name rescue $!.class))
        # A String is read each time: it can change between calls.
        n = "UTF-8".dup
        res << "\u3042".encode(n).bytes
        n.replace("EUC-JP")
        res << "\u3042".encode(n).bytes
        n.replace("UTF-8")
        res << "\u3042".encode(n).bytes
        # An object that converts to a name is asked every time.
        o = Object.new
        calls = 0
        o.define_singleton_method(:to_str) { calls += 1; "EUC-JP" }
        2.times { res << "\u3042".encode(o).bytes << "abc".encode("UTF-8", o).encoding.name }
        res << calls
        res << ("abc".encode(1) rescue $!.class) << ("abc".encode(nil) rescue $!.class) << ("abc".encode(:"UTF-8") rescue $!.class)
        res
        "##,
    );
}

/// `"external"`, `"locale"`, `"filesystem"` and `"internal"` name
/// whatever the setting is when they are read.
#[test]
fn the_setting_names_follow_the_setting() {
    run_test_once(
        r##"
        res = []
        old_ext, old_int, old_verbose = Encoding.default_external, Encoding.default_internal, $VERBOSE
        $VERBOSE = nil
        begin
          [Encoding::UTF_8, Encoding::ISO_8859_1, Encoding::Shift_JIS, Encoding::UTF_8, Encoding::EUC_JP].each do |e|
            Encoding.default_external = e
            2.times do
              res << "\u00a7".encode("external").bytes << "\u00a7".encode("EXTERNAL").bytes
              res << "\u00a7".encode("filesystem").bytes << "abc".encode("external").encoding.name
              res << "abc".dup.force_encoding(e).encode("UTF-8", "external").encoding.name
              res << "abc".encode("external", "external").encoding.name
            end
          end
          [nil, Encoding::EUC_JP, Encoding::UTF_16LE, nil, Encoding::Shift_JIS].each do |e|
            Encoding.default_internal = e
            2.times do
              res << "\u3042".encode.bytes << ("\u3042".encode("internal").bytes rescue $!.class) << "abc".encode.encoding.name
            end
          end
        ensure
          Encoding.default_external = old_ext
          Encoding.default_internal = old_int
          $VERBOSE = old_verbose
        end
        res
        "##,
    );
}

/// The options Hash is read once, into one table that every question
/// about it is answered from (#2672). Symbol keys only: what a String
/// key means is #2669.
#[test]
fn encode_options_are_read_once() {
    run_test(
        r##"
        t = ->(&b) { begin; v = b.call; v.is_a?(String) ? [v.encoding.name, v.bytes] : v; rescue => e; [e.class, e.message]; end }
        res = []
        h = { invalid: :replace, undef: :replace, replace: "?" }
        res << t.() { "a\xffb".encode("UTF-8", **h) } << t.() { "a\u3042b".encode("US-ASCII", **h) }
        res << t.() { "a\xffb".encode("UTF-16LE", invalid: :replace) } << t.() { "a\xffb".encode("UTF-8", "UTF-8", invalid: :replace) }
        res << t.() { "a\xffb".encode(Encoding::UTF_8, invalid: :replace, undef: :replace) }
        res << t.() { "a\xffb".encode(invalid: :replace) } << t.() { "abc".encode("UTF-8", invalid: :replace) }
        res << t.() { "a\xffb".encode("UTF-8", "BINARY", invalid: :replace, undef: :replace, replace: "") }
        res << t.() { "a\u3042b".encode("US-ASCII", replace: "*") } << t.() { "a\xffb".encode("EUC-JP", replace: "*") }
        res << t.() { "a\xff\u3042".encode("US-ASCII", invalid: :replace, replace: "*") }
        res << t.() { "a\xff".encode("UTF-16LE", invalid: :replace, replace: nil) }
        # `fallback:` in each of its forms, and next to `undef:`.
        res << t.() { "a\u3042b".encode("US-ASCII", fallback: { "\u3042" => "A" }) }
        res << t.() { "a\u3042b".encode("US-ASCII", fallback: ->(c) { "[#{c.ord}]" }) }
        res << t.() { "a\u3042b".encode("US-ASCII", fallback: { "\u3042" => "M" }.method(:[])) }
        res << t.() { "a\u3042b".encode("US-ASCII", undef: :replace, fallback: { "\u3042" => "A" }) }
        res << t.() { "a\u3042b".encode("US-ASCII", fallback: nil) } << t.() { "a\u3042b".encode("US-ASCII", fallback: {}) }
        # Newlines.
        res << t.() { "a\nb".encode("UTF-8", newline: :crlf) } << t.() { "a\r\nb".encode("UTF-8", newline: :universal) }
        res << t.() { "a\nb".encode("UTF-8", newline: :cr) } << t.() { "a\r\nb".encode("UTF-8", newline: :lf) }
        res << t.() { "a\nb".encode(crlf_newline: true) } << t.() { "a\nb".encode(cr_newline: true) }
        res << t.() { "a\r\nb".encode(universal_newline: true) } << t.() { "a\nb".encode(lf_newline: true) }
        res << t.() { "a\nb".encode("UTF-16LE", crlf_newline: true) } << t.() { "a\nb".encode("UTF-8", crlf_newline: false, cr_newline: true) }
        res << t.() { "a\nb".encode("UTF-8", newline: :crlf, cr_newline: true) }
        res << t.() { "a\nb".encode("UTF-8", universal_newline: nil, crlf_newline: 1) }
        res << t.() { "a".encode("UTF-8", crlf_newline: true, cr_newline: true) }
        res << t.() { "a".encode("EUC-JP", universal_newline: true, crlf_newline: true) }
        # What each option refuses.
        res << t.() { "a".encode("UTF-8", invalid: :foo) } << t.() { "a".encode("UTF-8", undef: :foo) }
        res << t.() { "a".encode("UTF-8", invalid: "replace") } << t.() { "a".encode("UTF-8", undef: 1) }
        res << t.() { "a".encode("UTF-8", newline: :foo) } << t.() { "a".encode("UTF-8", newline: 1) }
        res << t.() { "a".encode("UTF-8", xml: :foo) } << t.() { "a".encode("UTF-8", xml: "text") }
        res << t.() { "a".encode("UTF-8", invalid: :foo, undef: :foo) } << t.() { "a".encode("nope", invalid: :foo) }
        res << t.() { "a".encode("nope", invalid: :replace, crlf_newline: true) }
        # nil is an option that was not given; other keys are not read
        # (nor, here, the Hash's default: #2682).
        res << t.() { "a\xff".encode("UTF-8", invalid: nil, undef: nil, replace: nil, xml: nil, newline: nil) }
        res << t.() { "a".encode("UTF-8", foo: 1, bar: 2) } << t.() { "a".encode("UTF-8", **{}) } << t.() { "a".encode(**{}) }
        res << t.() { "a".encode("UTF-16LE", foo: 1) } << t.() { "\u3042".encode("UTF-8", 1 => 2, nil => 3, [1] => 4) }
        # A String key where reading it or not comes to the same.
        res << t.() { "abc".encode("UTF-8", "invalid" => :replace, "foo" => 1) }
        res << t.() { "abc".encode("UTF-16LE", "undef" => :replace, undef: :replace) }
        res << t.() { "a\u3042".encode("US-ASCII", undef: :replace, "undef" => :replace, "replace" => nil) }
        res << t.() { "abc".dup.encode!("EUC-JP", "invalid" => :replace) }
        # XML.
        res << t.() { "a<&>\"b".encode(xml: :text) } << t.() { "a<&>\"b".encode(xml: :attr) }
        res << t.() { "a<&>\"b".encode("UTF-16LE", xml: :attr) } << t.() { "a\u3042<".encode("US-ASCII", xml: :text) }
        res << t.() { "a\u3042<".encode("US-ASCII", xml: :attr, undef: :replace) }
        # `encode!` reads them the same way.
        res << t.() { "a\xff".dup.encode!("UTF-8", invalid: :replace) }
        res << t.() { "a\u3042".dup.encode!("US-ASCII", undef: :replace, replace: "?") }
        res << t.() { "a<".dup.encode!(xml: :text) } << t.() { "a\nb".dup.encode!("UTF-8", crlf_newline: true) }
        res << t.() { "a\u3042".dup.encode!("US-ASCII", fallback: { "\u3042" => "A" }) }
        res << t.() { "abc".dup.encode!("UTF-8", invalid: :foo) } << t.() { "abc".dup.encode!("UTF-8", foo: 1) }
        res
        "##,
    );
}

/// The same reader serves the options of `File.open` and
/// `Encoding::Converter.new`.
#[test]
fn io_and_converter_options_are_read_the_same_way() {
    run_test_once(
        r##"
        t = ->(&b) { begin; b.call; rescue => e; [e.class, e.message]; end }
        res = []
        res << t.() { File.open(IO::NULL, "r", invalid: :replace, undef: :replace, universal_newline: true) { |f| f.read } }
        res << t.() { File.open(IO::NULL, "r:UTF-8", crlf_newline: true) { |f| f.external_encoding.name } }
        res << t.() { File.open(IO::NULL, "r", newline: :foo) { } } << t.() { File.open(IO::NULL, "r", invalid: :foo) { } }
        res << t.() { File.open(IO::NULL, "r", undef: :foo) { } } << t.() { File.open(IO::NULL, "r", xml: :text) { |f| f.read } }
        ec = Encoding::Converter.new("UTF-8", "ISO-8859-1", invalid: :replace, undef: :replace, replace: "?")
        res << ec.convert("a\u3042b") << ec.replacement
        res << t.() { Encoding::Converter.new("UTF-8", "ISO-8859-1", invalid: :foo) }
        res << t.() { Encoding::Converter.new("UTF-8", "ISO-8859-1", newline: :foo) }
        res << t.() { Encoding::Converter.new("UTF-8", "nope", crlf_newline: true) }
        res << t.() { Encoding::Converter.new("utf-8", "euc-jp").convert("\u3042").bytes }
        res << t.() { Encoding::Converter.new(Encoding::UTF_8, Encoding::EUC_JP).convert("\u3042").bytes }
        res << t.() { Encoding::Converter.new("UTF-8", "UTF-8") }
        res
        "##,
    );
}
