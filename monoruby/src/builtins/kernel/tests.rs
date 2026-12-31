use crate::tests::*;

/// `Kernel.__location_node_id` answers -1 for anything it cannot
/// look up: no path, no extent, a file that cannot be read, an
/// extent no node has. (What it answers for a real location is in
/// tests/error_highlight.rs, which needs a script on disk.)
#[test]
fn location_node_id_without_a_node() {
    let v = run_test_no_result_check(
        r#"
            [Kernel.__location_node_id("/nonexistent/x.rb", 5),
             Kernel.__location_node_id(nil, 5),
             Kernel.__location_node_id("/nonexistent/x.rb", nil),
             Kernel.__location_node_id("/nonexistent/x.rb", -1),
             Kernel.__location_node_id("/nonexistent/x.rb", 2**70),
             Kernel.__location_node_id("/dev/null", 5)] == [-1] * 6
            "#,
    );
    assert_eq!(v, crate::Value::bool(true));
}

/// The extent of a node is one Fixnum; a source too large for that
/// has none.
#[test]
fn node_extent_packing() {
    use super::node_extent_value;
    use crate::ast::Loc;
    assert_eq!(node_extent_value(&Loc(0, 0)), crate::Value::integer(0));
    assert_eq!(
        node_extent_value(&Loc(3, 9)),
        crate::Value::integer((3 << 31) | 9)
    );
    assert_eq!(node_extent_value(&Loc(0, 1 << 31)), crate::Value::nil());
    assert_eq!(node_extent_value(&Loc(9, 3)), crate::Value::nil());
}

/// macOS only: CRuby's `rb_str_encode_ospath` turns a feature
/// String that is neither BINARY nor UTF-8 into a UTF-8 one before
/// `require` / `load` look at it. Checked here as a function of the
/// platform, since the differential tests can only show the
/// platform they run on.
#[test]
fn feature_string_encoding_goes_through_the_ospath_rule() {
    use super::encode_ospath;
    use crate::value::Encoding;
    let globals = crate::Globals::new_test();
    let store = &globals.store;
    // "\u65E5" in EUC-JP and in UTF-8.
    let (euc, utf8) = (&b"\xC6\xFC.rb"[..], "\u{65E5}.rb".as_bytes());
    for enc in [Encoding::UsAscii, Encoding::EUC_JP, Encoding::Iso8859(1)] {
        // Linux: the name as it is, in its own encoding.
        assert_eq!(
            encode_ospath(store, b"a.rb", enc, false),
            (b"a.rb"[..].into(), enc)
        );
        assert_eq!(encode_ospath(store, euc, enc, false), (euc.into(), enc));
        // macOS: UTF-8.
        assert_eq!(
            encode_ospath(store, b"a.rb", enc, true),
            (b"a.rb"[..].into(), Encoding::UTF8)
        );
    }
    // ... transcoded when the name is not ASCII only (#2235),
    assert_eq!(
        encode_ospath(store, euc, Encoding::EUC_JP, true),
        (utf8.into(), Encoding::UTF8)
    );
    // and left alone when it cannot be.
    assert_eq!(
        encode_ospath(store, b"\xC6.rb", Encoding::EUC_JP, true),
        (b"\xC6.rb"[..].into(), Encoding::EUC_JP)
    );
    assert_eq!(
        encode_ospath(store, euc, Encoding::UsAscii, true),
        (euc.into(), Encoding::UsAscii)
    );
    for enc in [Encoding::Ascii8, Encoding::UTF8] {
        for name in [&b"a.rb"[..], euc] {
            for utf8_ospath in [true, false] {
                assert_eq!(
                    encode_ospath(store, name, enc, utf8_ospath),
                    (name.into(), enc)
                );
            }
        }
    }
}

#[test]
fn sprintf_renderings_are_ascii_8bit() {
    // The `#<…>` form an object falls back on when it has no
    // better `#to_s` comes from `rb_sprintf`, whose buffer starts
    // with no encoding — so an all-ASCII rendering comes back
    // ASCII-8BIT, where a *name* (`rb_usascii_str_new`) is
    // US-ASCII (#1494).
    run_test_once(
        r#"
              class Zt; end
              St = Struct.new(:a)
              Et = Class.new(StandardError)
              o = Zt.new
              o.instance_variable_set(:@a, 1)
              [
                Class.new.to_s.encoding.name,
                Class.new.inspect.encoding.name,
                Module.new.to_s.encoding.name,
                Zt.to_s.encoding.name,
                Zt.singleton_class.to_s.encoding.name,
                Zt.new.to_s.encoding.name,
                Zt.new.inspect.encoding.name,
                o.inspect.encoding.name,
                St.to_s.encoding.name,
                St.new(1).inspect.encoding.name,
                Data.define(:a).new(a: 1).inspect.encoding.name,
                Et.new("x").inspect.encoding.name,
                1.method(:to_s).inspect.encoding.name,
                Integer.instance_method(:to_s).inspect.encoding.name,
                binding.inspect.encoding.name,
                /a/.match("a").inspect.encoding.name,
                Set[1].inspect.encoding.name,
                [1].each.inspect.encoding.name,
                [1].lazy.map { |x| x }.inspect.encoding.name,
                (1..10).step(2).inspect.encoding.name,
                Fiber.new {}.inspect.encoding.name,
                ObjectSpace::WeakMap.new.inspect.encoding.name,
                Module.new { refine(String) {} }.refinements[0].inspect.encoding.name,
                Encoding::UTF_8.inspect.encoding.name,
                Encoding::Converter.new("UTF-8", "EUC-JP").inspect.encoding.name,
              ]
            "#,
    );
}

#[test]
fn sprintf_rendering_keeps_a_wider_name() {
    // A non-ASCII argument appended along the way gives the
    // rendering *its* encoding instead of ASCII-8BIT — and the
    // rendering itself is never escaped, only the values it
    // embeds (#1494).
    run_test_once(
        r#"
              class Zあt; end
              [
                Zあt.new.to_s.encoding.name,
                Zあt.new.inspect.encoding.name,
                Zあt.new.inspect.sub(/0x\h+/, "0xX"),
                RuntimeError.new("あ").inspect.encoding.name,
                RuntimeError.new("あ").inspect,
                RuntimeError.new("あ".encode("EUC-JP")).inspect.encoding.name,
              ]
            "#,
    );
}

#[test]
fn sprintf_rendering_escapes_only_what_it_embeds() {
    // Under a result encoding that cannot show non-ASCII, CRuby
    // escapes the values a `#<…>` rendering embeds — through
    // `rb_inspect` — and leaves the rendering itself alone. So the
    // class name stays as it is (and keeps the rendering UTF-8)
    // while the ivar beside it is escaped (#1494).
    run_test_once(
        r#"
              class Zえ; end
              class Zお; end
              o = Zえ.new
              o.instance_variable_set(:@a, "あ")
              n = Zえ.new
              n.instance_variable_set(:@a, Zお.new)
              Encoding.default_external = Encoding::US_ASCII
              [
                Zえ.new.inspect.sub(/0x\h+/, "0xX"),
                Zえ.new.inspect.encoding.name,
                o.inspect.sub(/0x\h+/, "0xX"),
                o.inspect.encoding.name,
                # The *nested* rendering is a value, so it is escaped
                # where the one around it is not.
                n.inspect.gsub(/0x\h+/, "0xX"),
                n.inspect.encoding.name,
                /あ/.match("あ").inspect,
                /あ/.match("あ").inspect.encoding.name,
                [1, "あ"].each.inspect,
                RuntimeError.new("あ").inspect,
                RuntimeError.new("あ").inspect.encoding.name,
              ]
            "#,
    );
}

#[test]
fn regexp_renders_a_non_utf8_pattern_by_value() {
    // `rb_reg_desc` escapes what the result encoding cannot show,
    // and the value it escapes is the character's *bytes*: one
    // `\x{…}` per multi-byte character of the pattern's own
    // encoding, `\xNN` for a byte that is a character on its own or
    // starts none. Rendering the bytes through UTF-8 instead put
    // replacement characters there (#1516).
    run_test_once(
        r#"
              pats = [
                ["euc",       "\xa4\xa2".dup.force_encoding("EUC-JP")],
                ["sjis",      "\x82\xa0".dup.force_encoding("Shift_JIS")],
                ["bin",       "\xff\xfe".dup.force_encoding("ASCII-8BIT")],
                ["binascii",  "ab".dup.force_encoding("ASCII-8BIT")],
                ["utf8",      "あ"],
                ["us",        "ab"],
                ["euc-mixed", "a\xa4\xa2b".dup.force_encoding("EUC-JP")],
                ["euc-3byte", "\x8f\xa2\xaf".dup.force_encoding("EUC-JP")],
                ["bin-mixed", "a\xffb".dup.force_encoding("ASCII-8BIT")],
              ]
              pats.map do |name, pt|
                r = Regexp.new(pt)
                [name, r.encoding.name, r.inspect.bytes, r.inspect.encoding.name,
                 r.to_s.bytes, r.to_s.encoding.name, r.source.bytes, r.fixed_encoding?, r.options]
              end
            "#,
    );
}

#[test]
fn regexp_rendering_follows_the_result_encoding() {
    // Which characters are escaped is the result encoding's
    // business, so a pattern in *that* encoding comes back as its
    // own bytes and every other is escaped — a UTF-8 pattern
    // included, once the result encoding cannot show it (#1516).
    run_test_once(
        r#"
              r = Regexp.new("\xa4\xa2".dup.force_encoding("EUC-JP"))
              u = Regexp.new("あ")
              before = [r.inspect, r.inspect.encoding.name, u.inspect, u.inspect.encoding.name]
              Encoding.default_external = Encoding::EUC_JP
              euc = [r.inspect.bytes, r.inspect.encoding.name, u.inspect.bytes, u.inspect.encoding.name]
              Encoding.default_external = Encoding::US_ASCII
              us = [r.inspect.bytes, r.inspect.encoding.name, u.inspect.bytes, u.inspect.encoding.name]
              [before, euc, us]
            "#,
    );
}

#[test]
fn regexp_n_flag_is_the_modifier_not_the_encoding() {
    // CRuby's `ARG_ENCODING_NONE` records that the `n` modifier was
    // *written*. It is not a property of the encoding the regexp
    // settled on: a pattern built from a BINARY string is
    // ASCII-8BIT without it, and `Regexp::NOENCODING` carries it
    // while the regexp stays US-ASCII (#1516).
    run_test_once(
        r#"
              [
                [/\xff/n, /a/, /a/u, /a/e,
                 Regexp.new("\xff\xfe".dup.force_encoding("ASCII-8BIT")),
                 Regexp.new("ab".dup.force_encoding("ASCII-8BIT")),
                 Regexp.new("\xa4\xa2".dup.force_encoding("EUC-JP")),
                 Regexp.new("あ"),
                 Regexp.new("ab", Regexp::NOENCODING),
                ].map { |r| [r.options, r.encoding.name, r.fixed_encoding?, r.inspect] },
                [/a/.to_s.encoding.name, /あ/.to_s.encoding.name, /\xff/n.to_s.encoding.name],
              ]
            "#,
    );
}

#[test]
fn regexp_union_keeps_a_members_bytes() {
    // A union's source is built from its members' `#to_s`, so a
    // member whose pattern is not UTF-8 used to arrive as
    // replacement characters — which the union then failed to
    // match with. And pinning the result to BINARY because a member
    // was is not the `n` modifier, so the union carries no `n`
    // (#1516).
    run_test_once(
        r#"
              e = "\xa4\xa2".dup.force_encoding("EUC-JP")
              subj = "x\xa4\xa2y".dup.force_encoding("EUC-JP")
              u = Regexp.union(Regexp.new(e), /b/)
              bin = Regexp.union(/a/, "b/c", /\xff/n)
              str = Regexp.union("\xff\xfe".dup.force_encoding("ASCII-8BIT"), /b/)
              [
                [u.encoding.name, u.source.bytes, u.inspect, !!(u =~ subj)],
                [bin.inspect, bin.options, bin.encoding.name, bin.fixed_encoding?],
                [str.inspect, str.options, str.encoding.name],
                [!!(bin =~ "\xff".dup.force_encoding("ASCII-8BIT")), !!(bin =~ "a")],
              ]
            "#,
    );
}

#[test]
fn regexp_inspect_carries_the_patterns_encoding() {
    // `rb_reg_desc` escapes what the result encoding cannot show,
    // as any `#inspect` does, but associates the *pattern's*
    // encoding rather than the result's — so the answer does not
    // depend on the locale (#1494).
    run_test_once(
        r#"
              [
                /ab/.inspect.encoding.name,
                /あ/.inspect.encoding.name,
                /ab/u.inspect.encoding.name,
                /\xff/n.inspect.encoding.name,
                /あ/.inspect,
                /ab/.inspect,
              ]
            "#,
    );
}

#[test]
fn clone_freeze_coverage() {
    // Kernel#clone `freeze:` keyword: forced frozen state, ArgumentError on
    // a bad value, and `freeze: nil` inheriting the original's state.
    run_test_once(
        r##"(o=Object.new; a=o.clone(freeze: true).frozen?; b=(x="s".freeze; x.clone(freeze: false).frozen?); c=(begin; o.clone(freeze: 1); rescue => e; e.class; end); d=o.clone(freeze: nil).frozen?; e2=("f".freeze.clone(freeze: nil).frozen?); [a,b,c,d,e2])"##,
    );
    // `freeze:` is forwarded to #initialize_clone as a keyword argument.
    run_test_once(
        r##"(class KC; def initialize_clone(orig, **kw); $rec=kw; super(orig); end; end; obj=KC.new; obj.clone(freeze: true); r1=($rec == {freeze: true}); class KC2; def initialize_clone(orig); super; end; end; r2=(begin; KC2.new.clone(freeze: true); rescue => e; e.class; end); [r1, r2])"##,
    );
}

#[test]
fn method_callee_coverage() {
    // __method__/__callee__ inside a define_method body, through send, and
    // in a normal method; nil outside any method.
    run_test_once(
        r##"(class MC; define_method(:dm){ [__method__, __callee__] }; def from_send; send "__method__"; end; def normal; __method__; end; end; o=MC.new; [o.dm, o.from_send, o.normal, (__method__)])"##,
    );
}

#[test]
fn callee_reports_the_alias() {
    // `__callee__` names the alias the call site dispatched, while
    // `__method__` stays on the definition name — including from a
    // block, from a `define_method` body, and through an alias of one.
    run_test_once(
        r##"
            class CA
              def f; [__method__, __callee__]; end
              alias_method :g, :f
              alias h f
              def blk; (1..2).map { [__method__, __callee__] }; end
              alias blk2 blk
              define_method(:dm) { [__method__, __callee__] }
              alias dm2 dm
              def plain; helper; end
              private def helper; [__method__, __callee__]; end
            end
            # Dispatched from a native frame (`send`) or from `super`,
            # the call site names something other than this frame's
            # method, so the definition name stands.
            class CB < CA
              def f; super; end
              alias sup f
            end
            o = CA.new
            [o.f, o.g, o.h, o.blk, o.blk2, o.dm, o.dm2, o.plain,
             CB.new.sup, [__method__, __callee__]]
            "##,
    );
    // `method_missing` keeps its own name: the call site named a
    // method that does not resolve to this frame's body.
    run_test_once(
        r##"
            class CM
              def method_missing(name, *) = [__method__, __callee__]
              def respond_to_missing?(*) = true
            end
            CM.new.no_such_method
            "##,
    );
}

#[test]
fn regexp_match_crosses_ruby_level_builtins() {
    // A `$~` set by a native method under a core builtin that
    // monoruby happens to implement in Ruby (`Enumerable#map`,
    // `#each_with_index`, …) must still be visible to the user
    // block — CRuby implements those in C, and a C frame owns no
    // `$~` scope.
    run_test(
        r##"
            a = "wawa".to_enum(:scan, /./).map { $& }
            b = []
            "wawa".to_enum(:scan, /./).each { b << $& }
            c = ["abc", "xyz"].grep(/b/)
            d = $&
            [a, b, c, d]
            "##,
    );
}

#[test]
fn sprintf_char_uses_the_format_encoding() {
    // `%c` is CRuby's `rb_enc_uint_chr`: a Unicode scalar for a
    // Unicode format string, the raw byte image of the character
    // for every other encoding (9415601 == 0x8FABB1 is EUC-JP `é`).
    run_test_once(
        r##"
            euc = "%c".dup.force_encoding("euc-jp")
            r1 = sprintf(euc, 9415601)
            r2 = euc % 9415601
            r3 = sprintf("%c", 1286)
            r4 = sprintf("%c", "ش")
            e = begin; sprintf("%c".encode("ASCII"), 1286); rescue => ex; [ex.class, ex.message]; end
            [r1.encoding.name, r1.bytes, r2.encoding.name, r2.bytes, r3.bytes, r4.bytes, e]
            "##,
    );
}

#[test]
fn sprintf_keeps_invalid_bytes() {
    // CRuby does not substitute U+FFFD: the argument's bytes reach
    // the result verbatim, which simply reports
    // `valid_encoding? == false`.
    run_test_once(
        r##"
            a = sprintf("good day %{invalid}", invalid: "\x80")
            b = sprintf("good day %s", "\x80")
            c = "good day %s" % "\x80"
            [a.bytes, a.encoding.name, a.valid_encoding?,
             b.bytes, b.valid_encoding?, c.bytes, c.valid_encoding?]
            "##,
    );
}

#[test]
fn sprintf_char_across_encodings() {
    // Every non-Unicode `%c` reads its Integer as the character's
    // own byte image; the two error kinds follow CRuby (a
    // single-byte encoding's code space overflows with RangeError,
    // an ill-formed byte image is an `ArgumentError`).
    run_test_once(
        r##"
            def c(enc, v)
              begin
                ("%c".dup.force_encoding(enc) % v).bytes
              rescue => e
                [e.class, e.message]
              end
            end
            [
              # single-byte encodings: the character *is* the byte
              c("ASCII-8BIT", 0xFF), c("ISO-8859-1", 0xE9), c("Windows-1252", 0x80),
              c("US-ASCII", 0x41), c("US-ASCII", 0x80),
              c("ASCII-8BIT", 0x100), c("ISO-8859-1", 0x100), c("US-ASCII", 1286),
              # Shift_JIS: bare byte, half-width kana, two-byte char
              c("Shift_JIS", 0x41), c("Shift_JIS", 0xB1), c("Shift_JIS", 0x82A0),
              c("Shift_JIS", 0xE0), c("Shift_JIS", 0x1234), c("Shift_JIS", 0x10000),
              # EUC-JP: ASCII, SS2 kana, JIS X 0208, SS3 (JIS X 0212)
              c("EUC-JP", 0x41), c("EUC-JP", 0x8EB1), c("EUC-JP", 0xA4A2),
              c("EUC-JP", 0x8FA1A1), c("EUC-JP", 0x80), c("EUC-JP", 0x12345678),
              # negative is never a character, in any encoding
              c("UTF-8", -1), c("ASCII-8BIT", -1), c("UTF-8", 0x110000),
              # a String argument gives its whole leading character
              ("%c".dup.force_encoding("Shift_JIS") % "\x82\xA0".dup.force_encoding("Shift_JIS")).bytes,
              ("%c".dup.force_encoding("EUC-JP") % "\xA4\xA2".dup.force_encoding("EUC-JP")).bytes,
              # non-Integer, non-String goes through #to_int
              sprintf("%c", 65.9), sprintf("%c", ""),
            ]
            "##,
    );
}

#[test]
fn sprintf_rejects_ascii_incompatible_format() {
    // The directives themselves cannot be spelled in an
    // ASCII-incompatible encoding, so CRuby rejects the format
    // String before reading any specifier.
    run_test_once(
        r##"
            ["UTF-16BE", "UTF-16LE", "UTF-32BE", "ISO-2022-JP", "UTF-7"].map do |enc|
              begin
                "%s".dup.force_encoding(enc) % "x"
              rescue => e
                e.class.to_s
              end
            end
            "##,
    );
}

#[test]
fn format_and_printf_accept_a_to_str_format() {
    // A format object that is not a String is converted with
    // #to_str and formatted as plain UTF-8 — for `Kernel#format`
    // and for `IO#printf`, which writes the negotiated bytes.
    run_test_once(
        r##"
            class Fmt
              def to_str = "to_str: %i/%c"
            end
            path = "/tmp/monoruby_printf_to_str_#{Process.pid}"
            begin
              File.open(path, "w") { |f| f.printf(Fmt.new, 42, 0x41) }
              [format(Fmt.new, 42, 0x41), File.binread(path)]
            ensure
              File.unlink(path) if File.exist?(path)
            end
            "##,
    );
}

#[test]
fn loop_coverage() {
    // No-block Enumerator (infinite size) and rescue of StopIteration
    // subclasses / a finished iterator.
    run_test_once(
        r##"(a=loop.instance_of?(Enumerator); b=(loop.size == Float::INFINITY); sub=Class.new(StopIteration); c=(loop{ raise sub }; :done); e=[1,2].each; d=(loop{ e.next }; :finished); [a,b,c,d])"##,
    );
}

#[test]
fn format_alias_coverage() {
    // format/sprintf alias identity (instance + module method) and the
    // private default respond_to_missing?.
    run_test_once(
        r##"(a=Kernel.instance_method(:format)==Kernel.instance_method(:sprintf); b=Kernel.method(:format)==Kernel.method(:sprintf); c=Kernel.private_method_defined?(:respond_to_missing?); e2=format("%03d", 7); [a,b,c,e2])"##,
    );
}

#[test]
fn native_frame_in_backtrace() {
    // An exception raised inside a builtin carries the C frame,
    // rendered at its call site, as the innermost backtrace entry
    // (CRuby: `-e:1:in 'Array#fetch'`); the raise machinery itself
    // never appears — neither for a fresh raise nor a re-raise.
    run_test(
        r#"
            res = []
            begin
              [1].fetch(5)
            rescue => e
              res << e.backtrace.first.include?("in 'Array#fetch'")
              res << e.backtrace.any? { |f| f.include?("Kernel#raise") }
            end
            begin
              begin
                raise ArgumentError, "x"
              rescue => e2
                raise e2
              end
            rescue => e3
              res << e3.backtrace.any? { |f| f.include?("Kernel#raise") }
            end
            begin
              [3, 1].sort { |a, b| raise "s" }
            rescue => e4
              res << e4.backtrace.any? { |f| f.include?("Array#sort") }
            end
            res
            "#,
    );
}

#[test]
fn exit_kills_threads_with_current_fiber_ensure() {
    // At interpreter exit the remaining threads are killed: the
    // ensure of each thread's *current* fiber chain runs (to
    // stderr, invisible to the differential comparison), suspended
    // fibers are never resumed, and the process still finishes
    // normally.
    run_test_once(
        r#"
            r = false
            t = Thread.new do
              f = Fiber.new do
                begin
                  Fiber.yield
                ensure
                  STDERR.puts "suspended fiber ensure"
                end
              end
              f.resume
              begin
                r = true
                sleep
              ensure
                STDERR.puts "current fiber ensure"
              end
            end
            Thread.pass until r && t.stop?
            :done
            "#,
    );
}

#[test]
fn top_level_report_cause_chain_and_custom_backtrace() {
    // Uncaught exceptions at top level are materialized (running
    // the implicit `$!` cause chaining) and reported with the
    // whole #cause chain, each entry with its own backtrace.
    run_test_error(
        r#"
            def raise_cause
              raise "the cause"
            end
            def raise_wrapped
              raise "wrapped"
            end
            begin
              raise_cause
            rescue
              raise_wrapped
            end
            "#,
    );
    // A stored string backtrace becomes the report's header and
    // `\tfrom` lines.
    run_test_error(
        r#"raise RuntimeError, "foo", ["/dir/foo.rb:10:in 'f'", "/dir/bar.rb:20:in 'g'"]"#,
    );
    // A cause carrying its own stored string backtrace.
    run_test_error(
        r#"
            c = RuntimeError.new("the cause")
            c.set_backtrace(["/dir/cause.rb:1:in 'c'"])
            raise "wrapped", cause: c
            "#,
    );
}

#[test]
fn thread_report_prints_cause_and_custom_backtrace() {
    // The uncaught-exception report (exercised here through
    // report_on_exception) prints the #cause chain and honours a
    // stored string backtrace. Output goes to stderr; the
    // differential comparison only sees the :ok result.
    run_test_once(
        r#"
            chained = begin
              begin
                raise "the cause"
              rescue
                raise "wrapped"
              end
            rescue => e
              e
            end
            custom = RuntimeError.new("custom")
            custom.set_backtrace(["/dir/foo.rb:10:in 'f'", "/dir/bar.rb:20:in 'g'"])
            t1 = Thread.new { raise chained }
            Thread.pass while t1.alive?
            t2 = Thread.new { raise custom }
            Thread.pass while t2.alive?
            :ok
            "#,
    );
}

#[test]
fn top_level_cause_and_custom_backtrace() {
    // The implicit `$!` cause chain and an explicitly stored string
    // backtrace, observed through the exception object (the same
    // data the top-level report prints).
    run_test(
        r#"
            wrapped = begin
              begin
                raise "the cause"
              rescue
                raise "wrapped"
              end
            rescue => e
              e
            end
            custom = begin
              raise RuntimeError, "foo", ["/dir/foo.rb:10:in `raising'", "/dir/bar.rb:20:in `caller'"]
            rescue => e
              e
            end
            [wrapped.message, wrapped.cause&.message, custom.backtrace]
            "#,
    );
}

#[test]
fn require_resolution_rules() {
    // The `.rb`-appending candidate rule, tilde expansion, verbatim
    // and suffix $LOADED_FEATURES matching, #to_path load-path
    // entries, and LoadError path normalization — all differential
    // against CRuby.
    run_test_once(
        r#"
            dir = File.join(ENV["TMPDIR"] || "/tmp", "mrb_req_rules_#{Process.pid}")
            Dir.mkdir(dir) unless File.exist?(dir)
            $mark = []
            File.write(File.join(dir, "feat"), "$mark << :bare\n")
            File.write(File.join(dir, "feat.rb"), "$mark << :rb\n")
            File.write(File.join(dir, "feat.ext"), "$mark << :ext\n")
            File.write(File.join(dir, "feat.ext.rb"), "$mark << :extrb\n")
            File.write(File.join(dir, "tilde_feat.rb"), "$mark << :tilde\n")
            File.write(File.join(dir, "lp_feat.rb"), "$mark << :lp\n")
            res = []
            # `require "x"` / `require "x.ext"` load x.rb / x.ext.rb,
            # never the bare or foreign-extensioned file.
            res << require(File.join(dir, "feat"))
            res << require(File.join(dir, "feat.ext"))
            res << $mark
            res << $LOADED_FEATURES.last(2).map { |f| File.basename(f) }
            # Tilde expansion resolves against $HOME.
            old_home = ENV["HOME"]
            begin
              ENV["HOME"] = dir
              res << require("~/tilde_feat.rb")
            ensure
              ENV["HOME"] = old_home
            end
            # Verbatim stored relative entries and extensionless
            # entries short-circuit to false.
            $LOADED_FEATURES << "./phantom_xyz.rb"
            res << require("./phantom_xyz.rb")
            $LOADED_FEATURES << "phantom_bare"
            res << require("phantom_bare")
            # A #to_path object works as a $LOAD_PATH entry.
            lp = Object.new
            lp.define_singleton_method(:to_path) { dir }
            $LOAD_PATH.unshift(lp)
            res << require("lp_feat")
            $LOAD_PATH.delete(lp)
            # A missing require_relative reports the lexically-collapsed
            # path.
            begin
              require_relative(File.join(dir, "sub", "..", "nope.rb"))
            rescue LoadError => e
              res << e.path.include?("..")
              res << e.path.end_with?("/nope.rb")
            end
            res << $mark
            Dir.glob(File.join(dir, "*")) { |f| File.delete(f) rescue nil }
            begin; Dir.rmdir(dir); rescue; end
            res
            "#,
    );
}

#[test]
fn require_path_protocol_edges() {
    // The #to_path → #to_str chain (a non-String #to_path result is
    // itself converted), tilde-expanded load, the circular-require
    // verbose warning, and Kernel#autoload?'s inherit argument.
    run_test_once(
        r#"
            dir = File.join(ENV["TMPDIR"] || "/tmp", "mrb_req_proto_#{Process.pid}")
            Dir.mkdir(dir) unless File.exist?(dir)
            $mark = []
            path = File.join(dir, "proto_feat.rb")
            File.write(path, "$mark << :proto\n")
            circ = File.join(dir, "circ_feat.rb")
            File.write(circ, "$mark << :circ\nrequire #{circ.inspect}\n")
            res = []
            # to_path returns a non-String that responds to to_str.
            inner = Object.new
            inner.define_singleton_method(:to_str) { path }
            name = Object.new
            name.define_singleton_method(:to_path) { inner }
            res << require(name)
            res << (File.path(name) == path)
            # A chain whose to_str result is not a String raises.
            bad_inner = Object.new
            bad_inner.define_singleton_method(:to_str) { :nope }
            bad = Object.new
            bad.define_singleton_method(:to_path) { bad_inner }
            res << (begin; File.path(bad); rescue TypeError; :te; end)
            # load with a tilde path.
            old_home = ENV["HOME"]
            begin
              ENV["HOME"] = dir
              res << load("~/proto_feat.rb")
            ensure
              ENV["HOME"] = old_home
            end
            # Same-thread circular require: loads once, returns true,
            # warns in verbose mode (stderr, invisible to the value
            # comparison).
            old_verbose = $VERBOSE
            begin
              $VERBOSE = true
              res << require(circ)
            ensure
              $VERBOSE = old_verbose
            end
            # Kernel#autoload? accepts the inherit argument.
            autoload :ProtoEdge, "proto_edge.rb"
            res << autoload?(:ProtoEdge, false)
            res << $mark
            Dir.glob(File.join(dir, "*")) { |f| File.delete(f) rescue nil }
            begin; Dir.rmdir(dir); rescue; end
            res
            "#,
    );
}

#[test]
fn kernel_autoload_cbase() {
    // Kernel#autoload registers on the caller's cbase: the method's
    // captured cref (anonymous class for a Class.new-defined
    // method, the module for a module-defined method), Object for
    // the top level and for a lambda defined there.
    run_test_once(
        r#"
            cls = Class.new do
              def go
                autoload :Zxq, "bogus"
                autoload? :Zxq
              end
            end
            module MbCbaseSpec
              def setup_auto(path)
                autoload :Yxq, path
              end
            end
            class MbCbaseIncluder
              include MbCbaseSpec
            end
            MbCbaseIncluder.new.setup_auto("/tmp/yxq_#{Process.pid}.rb")
            top_lambda = -> { autoload :Wxq, "wxq.rb"; autoload?(:Wxq) }
            autoload :Vxq, "vxq.rb"
            def chk_auto(c); autoload?(c); end
            [
              cls.new.go,
              cls.autoload?(:Zxq),
              MbCbaseSpec.autoload?(:Yxq).nil?,
              MbCbaseIncluder.autoload?(:Yxq).nil?,
              top_lambda.call,
              Object.autoload?(:Wxq),
              chk_auto(:Vxq),
              Kernel.private_instance_methods(false).include?(:autoload?),
            ]
            "#,
    );
}

#[test]
fn concurrent_require_blocks_second_thread() {
    // CRuby's per-feature load lock: a second thread requiring a
    // feature whose body is still executing on another thread
    // blocks until that load finishes, then returns false.
    run_test_once(
        r#"
            dir = ENV["TMPDIR"] || "/tmp"
            path = File.join(dir, "mrb_conc_req_#{Process.pid}.rb")
            File.write(path, <<~RUBY)
              $conc_order << :body_pre
              Thread.pass until $conc_t2_started
              50.times { Thread.pass }
              $conc_order << :body_post
            RUBY
            $conc_order = []
            $conc_t2_started = false
            r1 = r2 = t2 = nil
            t1 = Thread.new do
              Thread.pass until t2
              r1 = require(path)
            end
            t2 = Thread.new do
              Thread.pass until $conc_order.include?(:body_pre)
              $conc_t2_started = true
              r2 = require(path)
              $conc_order << :t2_done
            end
            t1.join
            t2.join
            begin; File.delete(path); rescue; end
            [r1, r2, $conc_order]
            "#,
    );
}

#[test]
fn rand_generic_endpoints() {
    // Custom numeric-ish endpoints round-trip through their own
    // #-/#+ (Integer-span via #to_int, Float-span directly), and
    // Time ranges yield Times.
    run_test_once(
        r#"
            cri = Struct.new(:value) do
              def to_int; value; end
              def <=>(o); to_int <=> o.to_int; end
              def -(o); self.class.new(to_int - o.to_int); end
              def +(o); self.class.new(to_int + o.to_int); end
            end
            crf = Struct.new(:value) do
              def to_f; value; end
              def <=>(o); to_f <=> o.to_f; end
              def -(o); to_f - o.to_f; end
              def +(o); self.class.new(to_f + o.to_f); end
            end
            i = rand(cri.new(1)..cri.new(42))
            f = rand(crf.new(1.0)..crf.new(42.0))
            t = Time.now
            [
              i.instance_of?(cri),
              (1..42).include?(i.value),
              f.instance_of?(crf),
              f.value >= 1.0 && f.value <= 42.0,
              rand(t..t).instance_of?(Time),
            ]
            "#,
    );
}

#[test]
fn rational_string_forms() {
    run_test(
        r#"
            bad_to_int = Object.new
            def bad_to_int.to_int; raise NoMethodError; end
            [
              Rational(".52"), Rational("10e2"), Rational("1.5e-2"), Rational("3."),
              Rational("1_000_0"), Rational("+2/4"), Rational("  -19.1/3  "),
              (begin; Rational("1/-2"); rescue ArgumentError => e; e.message; end),
              (begin; Rational("1/0"); rescue ZeroDivisionError; :zde; end),
              (begin; Rational("1_"); rescue ArgumentError; :ae; end),
              (begin; Rational("1/x"); rescue ArgumentError; :ae2; end),
              ".52".to_r, "1_x".to_r, "1/x".to_r, "-19.1/3".to_r, "abc".to_r,
              "1e-2".to_r, "9.5e".to_r, "3.".to_r, "21/06".to_r, "".to_r,
              Rational(:sym, exception: false),
              Rational("abc", exception: false),
              (begin; Rational(bad_to_int); rescue TypeError; :tie; end),
              Rational(bad_to_int, exception: false),
              # Complex results decomposed — the differential harness
              # can't parse Complex literals from CRuby's output.
              (c = Rational(1, Complex(1, 2)); [c.class.to_s, c.real, c.imaginary]),
              Rational(Complex(2, 0), Complex(4, 0)),
            ]
            "#,
    );
}

#[test]
fn kernel_conversion_and_misc_edges() {
    run_test(
        r#"
            nan = 0.0 / 0.0
            inf = 1.0 / 0.0
            to_ary_nil = Object.new
            def to_ary_nil.to_ary; nil; end
            def to_ary_nil.to_a; [1, 2]; end
            to_a_nil = Object.new
            def to_a_nil.to_a; nil; end
            no_to_s = Object.new
            def no_to_s.respond_to?(name, priv = false); false; end
            frozen = Object.new.freeze
            divmod_obj = Object.new
            def divmod_obj.divmod(*); [0, 0.001]; end
            [
              Float(nan).equal?(nan),
              Float(inf).equal?(inf),
              (begin; exit(-65536); rescue SystemExit => e; e.status; end),
              (begin; exit(-2.2); rescue SystemExit => e; e.status; end),
              Array(to_ary_nil),
              Array(to_a_nil) == [to_a_nil],
              (begin; String(BasicObject.new); rescue TypeError; :ts_err; end),
              (begin; String(no_to_s); rescue TypeError; :rtp_err; end),
              (begin; frozen.send(:initialize_copy, Object.new); rescue FrozenError; :frozen_err; end),
              global_variables.include?(:$stdout),
              Kernel.instance_method(:fail) == Kernel.instance_method(:raise),
              Kernel.method(:fail) == Kernel.method(:raise),
              sleep(divmod_obj) >= 0,
              Kernel.private_instance_methods(false).include?(:syscall),
              Kernel.public_methods(false).include?(:select),
              Kernel.private_instance_methods(false).include?(:readline),
            ]
            "#,
    );
}

#[test]
fn caller_argument_edges() {
    // Array#[] edge semantics, Range forms, ArgumentError on
    // negatives, and #to_int coercion — shared with caller_locations
    // via Thread::Backtrace.__slice.
    run_test(
        r#"
            def lvl2
              [
                caller(1, nil).size,
                caller(100),
                (begin; caller(-1); rescue ArgumentError => e; e.message; end),
                (begin; caller(1, -1); rescue ArgumentError => e; e.message; end),
                caller(1..-1) == caller(1),
                caller(1..) == caller(1),
              ]
            end
            def lvl1; lvl2; end
            lvl1
            "#,
    );
}

#[test]
fn trace_var_untrace_var() {
    run_test_once(
        r#"
            res = []
            trace_var(:$tv_spec) { |v| res << [:block, v] }
            $tv_spec = 1
            p1 = proc { |v| res << [:proc, v] }
            trace_var(:$tv_spec, p1)
            $tv_spec = 2
            res << (untrace_var(:$tv_spec, p1) == [p1])
            $tv_spec = 3
            res << untrace_var(:$tv_spec).size
            $tv_spec = 4
            trace_var(:$tv_spec2, "$tv_spec_extra = :fired")
            $tv_spec2 = 1
            res << $tv_spec_extra
            res << (begin; trace_var(:$tv_spec3); rescue ArgumentError; :argerr; end)
            res
            "#,
    );
}

#[test]
fn rand_range_forms() {
    // Float endpoints yield Floats, empty ranges nil, degenerate
    // ranges their endpoint; seeded sequences repeat.
    run_test_once(
        r#"
            srand(42)
            a = rand
            srand(42)
            [
              rand == a,
              rand(3.5..6.5).is_a?(Float),
              rand(4..6.5).is_a?(Float),
              rand(3.5...6).is_a?(Float),
              rand(4..6).is_a?(Integer),
              rand(1.0..1.0),
              rand(42..42),
              rand(1..0),
              rand(1.0...1.0),
            ]
            "#,
    );
}

#[test]
fn kernel_rational_conversions() {
    run_test(
        r#"
            [
              (begin; Rational(nil); rescue TypeError => e; e.message; end),
              (begin; Rational(1, nil); rescue TypeError => e; e.message; end),
              Rational(nil, exception: false),
              Rational("1/2", "2/3").to_s,
              Rational(Complex(3, 0), 2).to_s,
              (begin; Rational(Complex(1, 2)); rescue RangeError => e; e.message; end),
              (o = Object.new; def o.to_int; 7; end; Rational(o).to_s),
            ]
            "#,
    );
}

#[test]
fn public_method_visibility() {
    run_test(
        r#"
            class PubMethSpec
              def pub; :pub; end
              private def priv; :priv; end
              protected def prot; :prot; end
            end
            o = PubMethSpec.new
            [
              o.public_method(:pub).call,
              o.public_method(:pub).class.to_s,
              (begin; o.public_method(:priv); rescue NameError; :priv_err; end),
              (begin; o.public_method(:prot); rescue NameError; :prot_err; end),
              (begin; o.public_method(:nope); rescue NameError; :missing_err; end),
            ]
            "#,
    );
}

#[test]
fn sprintf_malformed_format() {
    run_test(
        r#"
            fmts = ["%\n", " % ", "%.\n3f", "%.3\nf", "%\0", "hello %1$", "%v", "% \n"]
            fmts.map do |f|
              begin
                sprintf(f, "foo")
              rescue ArgumentError => e
                e.message[/malformed format string/] || e.message
              end
            end
            "#,
    );
}

#[test]
fn caller_start_length_and_range() {
    // `caller(start, length)` and `caller(range)`. Assert via sizes and
    // booleans so the result is independent of file paths / the toplevel
    // frame label (which differ between the monoruby and CRuby harnesses).
    run_test(
        r#"
            def lvl3
              [
                caller(1, 1).size,    # immediate caller only
                caller(1, 0).size,    # capped to zero
                caller(2, 1).size,    # one frame, two up
                caller(1..1).size,    # inclusive range, one frame
                caller(1...3).size,   # exclusive range, two frames
                caller(1, 1) == caller(1..1),
              ]
            end
            def lvl2; lvl3; end
            def lvl1; lvl2; end
            lvl1
            "#,
    );
}

#[test]
fn super_from_redefined_builtin_716() {
    // #716: `super` from a method that redefines a builtin must walk
    // to the real ancestor, not re-enter the replaced builtin.
    //
    // `to_s`: super reaches the default `Object#to_s`, which returns
    // "#<ClassName:0x...>" for *every* receiver, including immediates
    // (previously returned the value literal like "true"/"3").
    //
    // Arithmetic operators are not defined on `Numeric` (CRuby
    // semantics), so `super` from a redefined `Integer#+` / `Float#*`
    // finds no super method and raises `NoMethodError`.
    //
    // NOTE: `run_test_once` (single interpreter run) is used
    // deliberately. Re-running these `super`-from-a-redefined-
    // immediate-`to_s` snippets enough times to JIT-compile them
    // trips a *separate, pre-existing* JIT codegen bug (the compiled
    // `super` corrupts a surrounding register); that is tracked
    // separately and is independent of the method-resolution fix
    // verified here.
    run_test_once(
        r##"class TrueClass; def to_s; "T:" + super; end; end
                true.to_s.sub(/0x[0-9a-f]+/, "0xADDR")"##,
    );
    run_test_once(
        r##"class NilClass; def to_s; "N:" + super; end; end
                nil.to_s.sub(/0x[0-9a-f]+/, "0xADDR")"##,
    );
    run_test_once(
        r##"class Integer; def to_s; "I:" + super; end; end
                5.to_s.sub(/0x[0-9a-f]+/, "0xADDR")"##,
    );
    run_test_once(
        r##"class Symbol; def to_s; "S:" + super; end; end
                :foo.to_s.sub(/0x[0-9a-f]+/, "0xADDR")"##,
    );
    // a bare object's default to_s is unchanged
    run_test_once(r##"Object.new.to_s.sub(/0x[0-9a-f]+/, "0xADDR")"##);
    // immediates' own (non-super) to_s is unaffected
    run_test(r##"[true.to_s, 5.to_s, nil.to_s, :foo.to_s]"##);
    // arithmetic super → NoMethodError (Numeric has no operators)
    run_test_once(
        r##"class Integer; def +(o); super(o) * 10; end; end
                begin; 1 + 2; rescue NoMethodError; :nme; end"##,
    );
    run_test_once(
        r##"class Float; def *(o); super(o); end; end
                begin; 2.0 * 3; rescue NoMethodError; :nme; end"##,
    );
}

#[test]
fn not_match_memoized_dispatch() {
    // Kernel#!~ resolves `=~` through a class_version-stamped memo
    // (and the JIT inlines the whole call); a later `=~`
    // (re)definition must be picked up, $~ must still be set, and a
    // receiver without `=~` keeps NoMethodError.
    run_test_once(
        r##"
        res = []
        30.times { res << ("abc" !~ /b/) << ("abc" !~ /z/) << (/z/ !~ "ab") }
        "xyz" !~ /y(z)/
        res << $1
        class MatchM713; def =~(o); o == 1; end; end
        m = MatchM713.new
        30.times { res << (m !~ 1) << (m !~ 2) }
        class String; def =~(o); nil; end; end
        res << ("abc" !~ /b/)
        res << begin; Object.new !~ /x/; rescue NoMethodError; :nme; end
        res.uniq
        "##,
    );
}

#[test]
fn define_singleton_method_super() {
    run_test(
        r##"
        cls = Class.new do
          def bar; ['a']; end
        end
        object = cls.new
        object.define_singleton_method(:bar) { ['b', *super()] }
        a = object.bar
        object.define_singleton_method(:baz, proc { |x| ['z', x] })
        a + object.baz(1)
        "##,
    );
}

#[test]
fn define_singleton_method_errors() {
    run_test_error(
        r##"
        o = Object.new
        o.freeze
        o.define_singleton_method(:foo) { 1 }
        "##,
    );
    run_test_error(
        r##"
        class P1; end
        other = P1.new
        p1 = P1.new
        class << p1
          def sm; :s; end
        end
        um = p1.method(:sm).unbind
        other.send(:define_singleton_method, :osm, um)
        "##,
    );
}

#[test]
fn instance_variable_name_validation() {
    run_test(
        r##"
        o = Object.new
        o.instance_variable_set(:@a, 1)
        s = Object.new
        def s.to_str; "@a"; end
        [o.instance_variable_get(s), o.instance_variable_get("@a"),
         o.instance_variable_defined?(:@a), o.instance_variable_defined?(:@z)]
        "##,
    );
    run_test_error(r##"Object.new.instance_variable_get(:foo)"##);
    run_test_error(r##"Object.new.instance_variable_get(:"@")"##);
    run_test_error(r##"Object.new.instance_variable_get("@1x")"##);
    run_test_error(r##"Object.new.instance_variable_set("@@c", 1)"##);
    run_test_error(r##"Object.new.instance_variable_get(42)"##);
    run_test_error(r##"Object.new.instance_variable_defined?(:bad)"##);
    run_test_error(r##"Object.new.instance_variable_get(Object.new)"##);
    // #to_str returning a non-String is a TypeError.
    run_test_error(r##"o=Object.new; def o.to_str; 5; end; Object.new.instance_variable_get(o)"##);
}

#[test]
fn path_arg_to_path_to_str_coercion() {
    // Exercises `path_arg_to_string` (#to_path then #to_str, and
    // the TypeError arm) through `load`.
    run_test_once(
        r##"
        pth = "/tmp/mono_cov_#{Process.pid}_#{rand(1 << 30)}.rb"
        File.write(pth, "$cov = (defined?($cov) && $cov ? $cov : 0) + 1\n")
        $cov = 0
        $pth = pth
        o1 = Object.new
        def o1.to_path; $pth; end
        load(o1)
        inner = Object.new
        def inner.to_str; $pth; end
        $inner = inner
        o2 = Object.new
        def o2.to_path; $inner; end
        load(o2)
        err = begin
          load(Object.new)
          :no
        rescue TypeError
          :te
        end
        File.delete(pth)
        [$cov, err]
        "##,
    );
}

#[test]
fn kernel_putc() {
    run_test(r##"putc(65); putc("Hi"); o=Object.new; def o.to_int; 66; end; putc(o); putc(67)"##);
    run_test_error(r##"putc(nil)"##);
    run_test_error(r##"putc(true)"##);
    run_test_error(r##"putc(false)"##);
    run_test_error(r##"putc(Object.new)"##);
}

#[test]
fn nil() {
    run_tests(&[
        r##"'woo'.nil?"##,
        r##"3.nil?"##,
        r##":x.nil?"##,
        r##"nil.nil?"##,
        r##"false.nil?"##,
    ]);
}

#[test]
fn block_given() {
    run_test_with_prelude(
        r##"
        $x = []
        p = Proc.new {}
        f {}
        f(&p)
        f
        $x
            "##,
        r##"
        def f
          $x << block_given?
        end
        "##,
    );
}

#[test]
fn eval() {
    run_tests(&[
        r##"eval "1+2+3""##,
        r##"
        res = []
        5.times do |a|
            5.times do |b|
                eval "res << a; res << b"
            end
        end
        res
        "##,
    ]);
    run_test_error(r##"eval "1/0""##);
    run_test_error(r##"eval "jk""##);
    // Unsupported eval'd syntax is a catchable SyntaxError, not a
    // process-aborting FatalError.
    run_test(
        r##"
        begin
          eval("x=1; y=2; x..y if x")
          :no_raise
        rescue SyntaxError
          :syntax
        end
        "##,
    );
}

#[test]
fn eval_forwards_anonymous_parameters() {
    // The eval'd source is parsed without the enclosing method's
    // parameter set, so prism has to be told what the caller
    // declared — and the lowerer has to be told how far out it
    // lives, or `foo(*)` reads the eval body's own absent slot and
    // calls `foo` with nothing (#1553).
    run_tests(&[
        r##"
        def foo(*a) = a
        def m(*) = eval("foo(*)")
        m(1, 2, 3)
        "##,
        r##"
        def kw(**h) = h
        def m(**) = eval("kw(**)")
        m(a: 1, b: 2)
        "##,
        r##"
        def blk(&b) = b.call
        def m(&) = eval("blk(&)")
        m { 42 }
        "##,
        r##"
        def fwd(*a, **h, &b) = [a, h, b.call]
        def m(...) = fwd(...)
        def n(...) = eval("fwd(...)")
        [m(1, 2, k: 3) { 9 }, n(1, 2, k: 3) { 9 }]
        "##,
        // The forwarded read has to survive the scopes the eval
        // body opens after it: a block, a lambda, and a nested
        // eval are each one more hop out to the binder.
        r##"
        def foo(*a) = a
        def m(*) = eval("[1].map { foo(*) }")
        def n(*) = eval("-> { foo(*) }").call
        def o(*) = eval("eval('foo(*)')")
        [m(1, 2), n(1, 2), o(1, 2)]
        "##,
        // `binding.eval` shares the caller's frame rather than
        // opening one of its own, so the same parameters sit one
        // scope nearer.
        r##"
        def foo(*a) = a
        def blk(&b) = b.call
        def m(*) = binding.eval("foo(*)")
        def n(&) = binding.eval("blk(&)")
        [m(3, 4), n { :b }]
        "##,
        // Mixed with each other and with ordinary arguments.
        r##"
        def foo(*a) = a
        def kw(**h) = h
        def m(*, **) = eval("[foo(*), kw(**)]")
        def n(*) = eval("foo(0, *, 9)")
        [m(7, x: 8), n(1, 2)]
        "##,
    ]);
    // Still a SyntaxError where nothing declared the parameter —
    // the permission is the caller's, and a `def` inside the eval
    // is a scope of its own that did not get it.
    run_test(
        r##"
        def foo(*a) = a
        def z = eval("foo(*)")
        def d(*) = eval("def __inner; foo(*); end")
        [begin; z; rescue SyntaxError; :syntax; end,
         begin; d(1); rescue SyntaxError; :syntax; end]
        "##,
    );
}

#[test]
fn eval_return_through_a_proc_at_top_level() {
    // `return` eval'ed in a block may not leave the top level through
    // it (LocalJumpError), but returns from an enclosing method or
    // lambda as usual.
    run_test_once(
        r#"
            r = []
            begin
              Proc.new { eval("return 1") }.call
            rescue LocalJumpError => e
              r << e.message << e.reason << e.exit_value
            end
            def eval_ret_m; Proc.new { eval("return 2") }.call; 3; end
            def eval_ret_m2; [1].each { eval("return 4") }; 5; end
            r << eval_ret_m << eval_ret_m2
            r << lambda { Proc.new { eval("return 6") }.call; 7 }.call
            r
            "#,
    );
}

#[test]
fn parse_warnings_go_through_warning_warn() {
    run_test_once(
        r#"
            msgs = []
            Warning.singleton_class.alias_method(:__orig_warn, :warn)
            Warning.define_singleton_method(:warn) { |m, **| msgs << m; nil }
            begin
              verbose = $VERBOSE
              $VERBOSE = false
              eval("{ key: :value, key: :value2 }", nil, "w.rb", 1)
              eval("x = 1 if (a = 1)", nil, "w.rb", 2)
              eval("x = 1\n# frozen_string_literal: true\n", nil, "w.rb", 3)
              $VERBOSE = true
              eval("x = 1\n# frozen_string_literal: true\n", nil, "w.rb", 5)
            ensure
              $VERBOSE = verbose
              Warning.singleton_class.alias_method(:warn, :__orig_warn)
            end
            msgs
            "#,
    );
}

#[test]
fn eval_begin_block() {
    // `BEGIN { ... }` (PreExecutionNode), incl. `return`.
    run_test(r##"def m(n); eval("BEGIN {return n*3}"); end; m(4)"##);
}

#[test]
fn catch_throw_uncaught() {
    run_tests(&[
        r##"catch(:x) { throw :x, 42 }"##,
        r##"catch(:a) { catch(:b) { throw :a, 7 } }"##,
        r##"
        begin
          throw :nope
        rescue UncaughtThrowError => e
          [e.is_a?(ArgumentError), e.message]
        end
        "##,
        // `#tag` / `#value` carry the throw arguments (value is nil
        // when omitted).
        r##"
        begin
          throw :nope, [1, 2]
        rescue UncaughtThrowError => e
          [e.tag, e.value]
        end
        "##,
        r##"
        begin
          throw :nope
        rescue UncaughtThrowError => e
          e.value
        end
        "##,
        // The tag object's identity is preserved.
        r##"
        o = Object.new
        begin
          throw o, 9
        rescue UncaughtThrowError => e
          [e.tag.equal?(o), e.value]
        end
        "##,
    ]);
    run_test_error(r##"throw :nope"##);
}

#[test]
fn ensure_defers_nonlocal_unwind() {
    // A non-local `return` / `throw` in flight is suspended across the
    // `ensure` body so the body can itself raise / return / throw
    // without tripping the empty-exception guard in `set_error`.
    // Regression for the `assert_eq!(self.exception, None)` panic.
    run_tests(&[
        // return from block honored when the ensure body is clean
        r##"
            def m
              begin
                [1].each { return :returned }
              ensure
                :ignored
              end
              :fell_through
            end
            m
            "##,
        // a raise in the ensure body overrides the pending return
        r##"
            def m
              begin
                [1].each { return :returned }
              ensure
                raise "boom"
              end
            rescue => e
              "overridden:#{e.message}"
            end
            m
            "##,
        // a builtin-originated error (NoMethodError) in the ensure body
        r##"
            def m
              begin
                [1].each { return :returned }
              ensure
                nil.no_such_method
              end
            rescue NoMethodError
              :rescued_nomethod
            end
            m
            "##,
        // a return in the ensure body overrides the body's return
        r##"
            def m
              begin
                [1].each { return :body }
              ensure
                [1].each { return :ensure_ret }
              end
            end
            m
            "##,
        // throw honored across a clean ensure
        r##"
            def m
              catch(:t) do
                begin
                  throw :t, :thrown
                ensure
                  :clean
                end
              end
            end
            m
            "##,
        // throw overridden by a raise in the ensure body
        r##"
            def m
              catch(:t) do
                begin
                  throw :t, :thrown
                ensure
                  raise "boom"
                end
              end
            rescue => e
              "overridden:#{e.message}"
            end
            m
            "##,
        // nested method deferrals: foo's ensure calls baz, which also
        // does return-from-block + ensure. Both must restore correctly.
        r##"
            def baz
              begin
                [1].each { return :baz_ret }
              ensure
                :baz_clean
              end
            end
            def foo
              begin
                [1].each { return :foo_ret }
              ensure
                $baz_result = baz
              end
            end
            [foo, $baz_result]
            "##,
        // a callee's own clean ensure must not steal the caller's
        // pending deferred return
        r##"
            def inner
              begin
                :ran
              ensure
                :ensured
              end
            end
            def outer
              begin
                [1].each { return :outer_ret }
              ensure
                inner
              end
            end
            outer
            "##,
        // nested ensures in the same method both run; return honored.
        // ($log is reset each run since run_test executes 25x in one
        // process while the CRuby reference runs once.)
        r##"
            def m
              begin
                begin
                  [1].each { return :v }
                ensure
                  $log << :inner
                end
              ensure
                $log << :outer
              end
            end
            $log = []
            [m, $log]
            "##,
    ]);
}

#[test]
fn block_shadow_locals() {
    // Block-local shadow vars (`|x; a|`).
    run_test(
        r##"
        x = 10
        [1, 2, 3].each { |i; x| x = i * 100 }
        a = nil
        f = ->(n; a) { a = n + 1; a }
        [x, f.call(2), a.inspect, (proc { |; z| z = 9; z }.call)]
        "##,
    );
}

#[test]
fn array_implicit_hash_element() {
    run_tests(&[
        r##"[args: [1, 2], kw: {a: "b"}]"##,
        r##"[1, foo: 2, bar: 3]"##,
        r##"[0, {a: 1}, b: 2]"##,
    ]);
}

#[test]
fn eval_lineno() {
    run_tests(&[
        r#"eval("__LINE__", nil, "test.rb", 42)"#,
        r#"eval("__FILE__", nil, "test.rb", 42)"#,
        r#"eval("__LINE__\n__LINE__", nil, "test.rb", 10)"#,
    ]);
}

#[test]
fn eval_binding() {
    run_test(
        r##"
        $res = []
        def f(x)
          binding
        end
        b = f(10)
        x = 20
        $res << eval("x")
        $res << eval("x", b)
        eval("a=42", b)
        $res << eval("x + a", b)
        $res
        "##,
    );
}

/// `binding` reached through a builtin — `Method#call`, the proc
/// `Method#to_proc` makes, `bind_call`, `public_send` — raises;
/// through `send` / `__send__`, which push no frame, or a `&:binding`
/// block a Ruby method yields to, which pushes none either, it
/// captures the Ruby frame below (#1665). The `run` method gets
/// JIT-compiled, so the inlined `Method#call` and the JIT's yield are
/// exercised as well as the builtin and the VM's. The cases here
/// agree with CRuby; the ones that differ, because the builtin
/// between is native here and Ruby there or the reverse, are in
/// `binding_refuses_a_native_caller_of_its_own`.
#[test]
fn binding_refuses_a_non_ruby_caller() {
    run_test(
        r##"
        def t
          r = yield
          r.is_a?(Binding) ? "Binding" : r.inspect
        rescue => e
          "#{e.class}: #{e.message}"
        end
        def yielder; yield Kernel; end
        def run
          r = []
          m = method(:binding)
          r << t { yielder(&:binding) }
          r << t { pr = :binding.to_proc; yielder(&pr) }
          r << t { Kernel.tap(&:binding) }
          r << t { Kernel.then(&:binding) }
          r << t { m.call }
          r << t { m.call(&nil) }
          r << t { m.to_proc.call }
          r << t { m.to_proc.() }
          r << t { Kernel.instance_method(:binding).bind_call(self) }
          r << t { Kernel.instance_method(:binding).bind(self).call }
          r << t { Kernel.method(:binding).call }
          r << t { Kernel.public_send(:binding) }
          r << t { public_send(:binding) }
          r << t { instance_exec(&m) }
          r << t { eval("method(:binding).call") }
          r << t { method(:send).call(:binding) }
          r << t { method(:__send__).call(:binding) }
          r << t { :binding.to_proc.method(:call).call(Kernel) }
          r << t { [1].each { m.call } }
          r << t { send(:binding) }
          r << t { __send__(:binding) }
          r << t { send(:send, :binding) }
          r << t { Kernel.send(:binding) }
          r << t { binding }
          r << t { Kernel.binding }
          r << t { instance_eval { binding } }
          r
        end
        res = nil
        30.times { res = run }
        res
        "##,
    );
}

/// Where CRuby and monoruby implement the builtin between differently,
/// the rule is applied to monoruby's frames, not CRuby's: `Proc#call`
/// is native here, where CRuby dispatches it with no frame and returns
/// a Binding; `Array#map` is Ruby here and yields to `&:binding` with
/// no frame between, where CRuby's is C and raises. Checked against
/// monoruby's own answer, not the oracle.
#[test]
fn binding_refuses_a_native_caller_of_its_own() {
    let res = run_test_no_result_check(
        r##"
        def t
          r = yield
          r.is_a?(Binding) ? "Binding" : r.inspect
        rescue => e
          "#{e.class}: #{e.message}"
        end
        def run
          r = []
          r << t { :binding.to_proc.call(Kernel) }
          r << t { :binding.to_proc.(Kernel) }
          r << t { [Kernel].map(&:binding).size }
          r
        end
        res = nil
        30.times { res = run }
        res
        "##,
    );
    let expected = [
        "RuntimeError: Cannot create Binding object for non-Ruby caller",
        "RuntimeError: Cannot create Binding object for non-Ruby caller",
        "1",
    ];
    let res = res.as_array();
    assert_eq!(res.len(), expected.len());
    for (v, e) in res.iter().zip(expected) {
        assert_eq!(v.as_str(), e);
    }
}

#[test]
fn float() {
    run_tests(&[
        r#"Float(0.0)"#,
        r#"Float(1)"#,
        r#"Float(1000000000000000000000000000000000000000000000000000000000000)"#,
        r#"Float('10.0')"#,
        r#"Float('   10.0')"#,
        r#"Float(' -0.7e-10')"#,
    ]);
    run_test_error(r#"Float(' -0.7 5')"#);
    run_test_error(r#"Float(' -0.7e-10z')"#);
    run_test_error(r#"Float(:Ruby)"#);
}

#[test]
fn complex() {
    run_tests(&[r#"Complex(30)"#, r#"Complex(30, 4.5)"#]);
}

#[test]
fn array() {
    run_tests(&[
        r#"Array([100])"#,
        r#"Array(100)"#,
        r#"Array(nil)"#,
        r#"Array("100")"#,
    ]);
    run_test_with_prelude(
        r#"
            Array(C.new(3))
            "#,
        r#"
            class C
              def initialize(x)
                @x=x
              end
              def to_a
                [@x,@x]
              end
              def to_ary
                [@x,@x,@x]
              end
            end
            "#,
    );
}

#[test]
fn kernel() {
    run_test_no_result_check("sleep 0.05");
    run_tests(&["system 'ls'", "system 'ls', '-a'"]);
    run_test_error("abort 1");
    run_test_no_result_check("exit");
    run_test_no_result_check("exit 0");
    run_test_no_result_check("__dir__");
    run_tests(&[
        r#"eval("__dir__", nil, "foo.rb")"#,
        r#"eval("__dir__", nil, "foo/bar.rb")"#,
        r#"eval("__dir__", binding).inspect"#,
    ]);
    run_test_no_result_check("caller(1)");
    run_test_no_result_check("caller()");
    run_test_no_result_check("rand");
    run_test_no_result_check("rand(0)");
    run_test_no_result_check("rand(100)");
    run_test_no_result_check("rand(0..100)");
    run_test_no_result_check("rand(100..0)");
}

#[test]
fn kernel_method__() {
    run_test(
        r##"
        $res = []
        def foo
            __method__
        end
        alias :bar :foo
        $res << foo #=> :foo
        $res << bar #=> :foo
        $res << __method__ #=> nil
        $res
        "##,
    );
    run_test(
        r##"
        $res = []
        def foo
            3.times do
                $res << __method__
            end
        end
        foo
        $res
        "##,
    );
}

#[test]
fn lambda() {
    run_tests(&[
        "proc {|x| x * 2}.call(1)",
        "proc {|x, y| x * y}.call(7,2)",
        "proc {|x, y| [x, y]}.call(7)",
        "proc {|x, y| [x, y]}.call(7, 5)",
        "proc {|x, y| [x, y]}.call(7, 5, 15)",
        "lambda {|x| x * 2}.call(1)",
        "lambda {|x, y| x * y}.call(7,2)",
    ]);
    run_test_error("lambda {|x| puts x}.call(1,2)");
}

#[test]
fn warn() {
    run_tests(&[
        r#"warn("woo")"#,
        r#"warn("woo", :boo, 100)"#,
        r#"warn(100, uplevel:1)"#,
        r#"warn(100, category: :experimental)"#,
    ]);
    run_test_error(r#"raise "Woo""#);
    // warn writes to $stderr (not directly to OS stderr)
    run_test(
        r##"
            class MyIO; def initialize; @s = ""; end; def write(s); @s += s.to_s; end; def to_s; @s; end; end
            old = $stderr; io = MyIO.new; $stderr = io
            warn "hello"
            $stderr = old
            io.to_s
            "##,
    );
}

// Disabled: forking from a multi-threaded cargo test runner can leave
// child processes deadlocked in futex_wait_queue, hanging the test run.
//#[test]
//fn exec_in_fork() {
//    // fork test
//    run_test(
//        r##"
//    fork { puts 42 }
//    42
//    "##,
//    );
//}

//#[test]
//fn exec() {
//    // exec with multiple args (no shell): verify via system() calling a
//    // tiny script that execs /bin/echo and captures output in the shell.
//    run_test(
//        r##"
//    `sh -c '/bin/echo hello world'`.chomp
//    "##,
//    );
//    // exec replaces the process: code after exec is not reached.
//    // Verified by checking only "replaced" appears in output, not "NOT_REACHED".
//    run_test_no_result_check(
//        r##"
//    pid = fork do
//      exec "/bin/echo", "replaced"
//      STDERR.puts "NOT_REACHED"
//    end
//    pid
//    "##,
//    );
//    // exec with single string (uses shell)
//    run_test_no_result_check(
//        r##"
//    pid = fork do
//      exec "exit 0"
//    end
//    pid
//    "##,
//    );
//    // exec with keyword argument (should not error)
//    run_test_no_result_check(
//        r##"
//    pid = fork do
//      exec "/bin/echo", "kw", close_others: false
//    end
//    pid
//    "##,
//    );
//}

#[test]
fn exit_raises_system_exit() {
    run_test(
        r##"
        begin
          exit
        rescue SystemExit => e
          e.status
        end
        "##,
    );
}

#[test]
fn exit_with_status() {
    run_test(
        r##"
        begin
          exit(42)
        rescue SystemExit => e
          e.status
        end
        "##,
    );
}

#[test]
fn abort_raises_system_exit() {
    run_test(
        r##"
        begin
          abort("test")
        rescue SystemExit => e
          e.status
        end
        "##,
    );
}

#[test]
fn abort_writes_to_dollar_stderr() {
    run_test(
        r##"
        class MyIO; def initialize; @s=+""; end; def write(*a); a.each{|x| @s<<x.to_s}; end; attr_reader :s; end
        io = MyIO.new
        old = $stderr
        $stderr = io
        begin
          begin; abort("a message"); rescue SystemExit; end
        ensure
          $stderr = old
        end
        io.s
        "##,
    );
}

#[test]
fn sleep_nan_error() {
    // `rb_time_interval`: not negative, and not a time either.
    run_test(
        r##"
        begin
          sleep(Float::NAN)
          false
        rescue RangeError => e
          e.message
        end
        "##,
    );
}

#[test]
fn sleep_negative_error() {
    run_test_no_result_check(
        r##"
        begin
          sleep(-1)
          false
        rescue ArgumentError
          true
        end
        "##,
    );
}

#[test]
fn mem() {
    run_test_no_result_check(
        r##"
            ptr = ___malloc(32, true)
            ___memcpyv(ptr + 8, 0x12345678, 4)
            __assert(___read_memory(ptr, 32), "\x00\x00\x00\x00\x00\x00\x00\x00xV4\x12\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00\x00")
        "##,
    );
}

#[test]
fn p_user_defined_inspect() {
    // p calls inspect on each argument via Ruby method dispatch
    run_test_no_result_check(
        r##"
        class PFoo
          def inspect
            "pfoo_inspect"
          end
        end
        p PFoo.new
        "##,
    );
}

#[test]
fn test_builtin() {
    run_tests2(&[
        ":sym.class.to_s",
        "5.class.to_s",
        "5.7.class.to_s",
        "'windows'.class.to_s",
        "puts 100",
        "print '100'",
        "p",
        "p 1",
        "p 1,2",
        "p 1,2,3",
        "nil.respond_to?(:foo)",
        "nil.inspect",
    ]);
    run_test2("Time.singleton_class.to_s");
    run_test2(r#"File.write("/tmp/foo", "woo")"#);
}

#[test]
fn object_id() {
    run_test_with_prelude(
        r##"
            [id == a.object_id, a.__id__ == a.object_id]
            "##,
        r##"
            a = [1,2,3]
            id = a.object_id
            "##,
    );
    run_test_with_prelude(
        r##"
            [id == a.object_id, a.__id__ == a.object_id]
            "##,
        r##"
            a = 1356
            id = a.object_id
            "##,
    );
    run_test_with_prelude(
        r##"
            [id == a.object_id, a.__id__ == a.object_id]
            "##,
        r##"
            a = -49.52
            id = a.object_id
            "##,
    );
}

#[test]
fn remove_instance_variable_order() {
    // #2462: an instance variable set again after its removal goes last,
    // in `instance_variables`, `inspect`, `Marshal.dump`, a `dup` and a
    // copy through a singleton class; removing the last one keeps the
    // slot order. Exercised on inline (Object) and table (String) slots.
    run_test_once(
        r#"
        class A2462; def initialize; @a = 1; @b = 2; @c = 3; end; end
        r = []
        o = A2462.new
        o.remove_instance_variable(:@a)
        o.instance_variable_set(:@a, 9)
        r << o.instance_variables << o.inspect.sub(/0x\h+/, "")
        r << Marshal.load(Marshal.dump(o)).instance_variables
        r << o.dup.instance_variables << o.clone.instance_variables
        def o.sing = 1
        r << o.dup.instance_variables
        o.remove_instance_variable(:@b)
        o.instance_variable_set(:@b, 5)
        r << o.instance_variables
        o2 = A2462.new
        o2.remove_instance_variable(:@c)
        o2.instance_variable_set(:@c, 4)
        r << o2.instance_variables << A2462.new.instance_variables
        s = +"str"
        s.instance_variable_set(:@p, 1)
        s.instance_variable_set(:@q, 2)
        s.remove_instance_variable(:@p)
        s.instance_variable_set(:@p, 3)
        r << s.instance_variables
        o3 = A2462.new
        5.times { |i| o3.remove_instance_variable(:@a); o3.instance_variable_set(:@a, i) }
        r << o3.instance_variables
        o3.instance_variable_set(:@d, 1)
        o3.remove_instance_variable(:@b)
        o3.instance_variable_set(:@b, 1)
        r << o3.instance_variables
        o3.remove_instance_variable(:@c)
        r << o3.instance_variables
        b = Object.new
        b.instance_variable_set(:@y, 1)
        b.instance_variable_set(:@x, 2)
        r << Marshal.load(Marshal.dump(b)).instance_variables
        r
        "#,
    );
}

#[test]
fn remove_instance_variable() {
    run_test2(
        r#"
            class Foo
              def initialize
                @a = 1
                @b = 2
              end
            end
            f = Foo.new
            f.remove_instance_variable(:@a)
            "#,
    );
    run_test2(
        r#"
            class Foo
              def initialize
                @a = 1
                @b = 2
              end
            end
            f = Foo.new
            f.remove_instance_variable(:@a)
            f.instance_variables
            "#,
    );
    run_test2(
        r#"
            class Foo
              def initialize
                @a = 1
                @b = 2
              end
            end
            f = Foo.new
            f.remove_instance_variable("@a")
            f.instance_variables
            "#,
    );
    run_test2(
        r#"
            module M
              @x = 42
              remove_instance_variable(:@x)
            end
            "#,
    );
    run_test_error(
        r#"
            obj = Object.new
            obj.remove_instance_variable(:@nonexistent)
            "#,
    );
    // A frozen receiver raises FrozenError before the ivar-existence check,
    // whether or not the ivar is defined (matches CRuby).
    run_test2(
        r#"
            class Foo
              def initialize
                @a = 1
              end
            end
            f = Foo.new.freeze
            defined = (begin; f.remove_instance_variable(:@a); rescue => e; [e.class, f.instance_variable_defined?(:@a)]; end)
            missing = (begin; f.remove_instance_variable(:@z); rescue => e; e.class; end)
            [defined, missing]
            "#,
    );
}

#[test]
fn extend() {
    run_test_with_prelude(
        r#"
        res = []
        obj = Object.new
        obj.extend Foo, Bar
        res << obj.a #=> "ok Foo"
        res << obj.b #=> "ok Bar"
        res << Klass.new.a #=> "ok Foo"
        res << Klass.b     #=> "ok Bar"
        res
        "#,
        r#"
        module Foo
          def a
            'ok Foo'
          end
        end

        module Bar
          def b
            'ok Bar'
          end
        end

        class Klass
          include Foo
          extend Bar
        end
        "#,
    );
}

#[test]
fn dup() {
    run_tests(&[
        "1.dup",
        "1.5.dup",
        "'Ruby'.dup",
        ":Ruby.dup",
        "[1,2,3].dup",
        "{a:1,b:2}.dup",
        "(1..3).dup",
    ]);
}

#[test]
fn dup_module() {
    run_test(
        r#"
            m = Module.new
            m.define_method(:foo) { 42 }
            d = m.dup
            d.instance_methods.include?(:foo)
            "#,
    );
    // dup should not share method table
    run_test_once(
        r#"
            m = Module.new
            m.define_method(:foo) { 42 }
            d = m.dup
            d.undef_method(:foo)
            m.instance_methods.include?(:foo)
            "#,
    );
    run_test_error("BasicObject.dup");
}

#[test]
fn block_given_kernel() {
    run_test_with_prelude(
        r##"
            [check, check {}]
        "##,
        r##"
        def check
            if block_given?
                "Block is given."
            else
                "Block isn't given."
            end
        end
        "##,
    );
}

#[test]
fn test_object() {
    run_test2(r#"a=Object.new; a.instance_variable_set("@i", 42)"#);
    run_test2(r#"a=Object.new; a.instance_variable_get(:@i)"#);
    run_test2(
        r#"a=Object.new; a.instance_variable_set("@i", 42); a.instance_variable_defined?(:@i)"#,
    );
    run_test2(
        r#"a=Object.new; a.instance_variable_set("@i", 42); a.instance_variable_defined?(:@j)"#,
    );
    run_test2(r#"a=Object.new; a.instance_variable_set("@i", 42); a.instance_variable_get(:@i)"#);
    // TDDO: Object#instace_variables must return Array of Symbols,
    // ordered by the time of definition of the instance variables.
    run_test2(
        r#"
            a=Object.new;
            a.instance_variable_set("@b", 1);
            a.instance_variable_set("@e", 4);
            a.instance_variable_set("@c", 2);
            a.instance_variable_set("@j", 9);
            a.instance_variable_set("@d", 3);
            a.instance_variable_set("@a", 0);
            a.instance_variable_set("@g", 6);
            a.instance_variable_set("@l", 11);
            a.instance_variable_set("@h", 7);
            a.instance_variable_set("@i", 8);
            a.instance_variable_set("@f", 5);
            a.instance_variable_set("@k", 10);
            a.instance_variables.sort
            "#,
    );
}

/// `is_a?` / `instance_of?` folding under a same-target membership
/// guard (polymorphic receiver, every class resolving to the
/// builtin): a uniform answer folds (`SetLike` false everywhere,
/// `Comparable` true everywhere), a non-uniform one declines to the
/// per-receiver dispatch, and an `include` performed after warmup
/// flips one member's answer — the recompile must see it.
#[test]
fn is_a_set_guarded_fold() {
    run_test_with_prelude(
        r#"
        objs = [:a, "s", 1, 2.0]
        res = []
        60.times do |i|
          o = objs[i % 4]
          res << o.is_a?(SetLike) << o.is_a?(Comparable) << o.is_a?(Integer)
          res << o.instance_of?(SetLike) << o.instance_of?(Symbol)
        end
        k = Class.new
        objs2 = [k.new, "s"]
        60.times { |i| res << objs2[i % 2].is_a?(Mx) }
        k.include(Mx)
        60.times { |i| res << objs2[i % 2].is_a?(Mx) }
        res
        "#,
        r#"
        class SetLike; end
        module Mx; end
        "#,
    );
}

#[test]
fn respond_to() {
    run_test_with_prelude(
        r#"
        list = [F.new, D.new]
        res = []
        list.each{|it| res << it.hello if it.respond_to?(:hello)}
        list.each{|it| res << it.hello if it.respond_to?(:hello, false)}
        list.each{|it| it.instance_eval("res << hello if it.respond_to?(:hello, true)")}
        res
        "#,
        r#"
        class F
          def hello
            "Bonjour"
          end
        end

        class D
          private
          def hello
            "Guten Tag"
          end
        end
        "#,
    );
}

#[test]
fn respond_to_missing_const_return() {
    // The default `Object#respond_to_missing?` and a user override that
    // returns a literal are answered from the ISeq's constant-return hint
    // without a Ruby call; an override that actually computes its answer
    // is still invoked with (name, include_all).
    run_test_with_prelude(
        r#"
        res = []
        [Plain.new, Always.new, Never.new, Some.new].each do |o|
          res << [o.class, o.respond_to?(:foo), o.respond_to?(:zzz), o.respond_to?(:zzz, true)]
        end
        res << Some.log.uniq.sort_by(&:to_s)
        res
        "#,
        r#"
        class Plain; end
        class Always
          def respond_to_missing?(n, p) = true
        end
        class Never
          def respond_to_missing?(n, p) = false
        end
        class Some
          @log = []
          def self.log = @log
          def respond_to_missing?(n, priv)
            Some.log << [n, priv]
            n == :zzz
          end
        end
        "#,
    );
}

#[test]
fn invoke_const_return_arity() {
    // `invoke_func` answers a constant-returning method without a
    // frame, but only when the arguments would bind: wrong positional
    // counts, unexpected keywords, and missing required keywords must
    // still raise from the builtin call paths (send / Method#call).
    run_test(
        r##"
        class C
          def none = :n
          def one(a) = nil
          def opt(a, b = 1, *r) = 42
          def kw(k:) = true
          def optkw(k: 1) = false
          def blk(&b) = 7
        end
        c = C.new
        r = []
        [[:none, []], [:none, [1]], [:one, []], [:one, [1]], [:one, [1, 2]],
         [:opt, []], [:opt, [1]], [:opt, [1, 2, 3, 4]], [:kw, []], [:kw, [{k: 1}]],
         [:optkw, []], [:blk, []]].each do |m, args|
          r << begin
            [c.send(m, *args), c.method(m).call(*args), c.public_send(m, *args)]
          rescue ArgumentError => e
            e.message
          end
        end
        r << begin; c.send(:one, 1, k: 2); rescue ArgumentError => e; e.message; end
        r << begin; c.send(:none, k: 2); rescue ArgumentError => e; e.message; end
        r << c.send(:kw, k: 5) << c.send(:optkw, k: 5) << c.send(:blk) { 1 }
        r
        "##,
    );
}

#[test]
fn kernel_integer() {
    run_tests2(&[r#"Integer(-2435)"#, r#"Integer("2435")"#]);
    run_test_error(r#"Integer("2435.78")"#);
    run_test_error(r#"Integer([4])"#);
    run_tests2(&[
        r#"Integer(-2435766756886769978978435)"#,
        r#"Integer(2435.4556787)"#,
    ]);
}

#[test]
fn kernel_integer_base_zero() {
    // Base 0 is "no base": only a nonzero base insists on a String.
    run_test(
        r##"
            def e = (yield rescue "#{$!.class}: #{$!.message}")
            [Integer(5, 0), Integer(5.7, 0), Integer("0x1A", 0), e { Integer(5, 10) },
             e { Integer(nil, 0) }, e { Integer(Object.new, 0) }, Integer("12", 0, exception: false)]
            "##,
    );
}

#[test]
fn kernel_float_ruby_fast_path() {
    // `Float()` is Ruby (builtins/kernel.rb): a Float or an Integer
    // returns there, everything else goes to the native `__float`.
    run_test(
        r##"
            def e = (yield rescue "#{$!.class}: #{$!.message}")
            nan = Float::NAN
            [Float(1.5), Float(3), Float(-2**70), Float(2**70), Float("1.5"), Float(" 1e3 "),
             Float(Rational(1, 2)), Float(nan).equal?(nan), Float(1.5, exception: false),
             Float(3, exception: false), Float("x", exception: false), Float(nil, exception: false),
             e { Float("x") }, e { Float(nil) }, e { Float(1.5, exception: nil) },
             e { Float(3, exception: 1) }, Kernel.Float(2), method(:Float).arity,
             method(:Float).parameters]
            "##,
    );
    run_test_with_prelude(
        r#"Float(o)"#,
        r#"class C; def to_f; 4.5; end; end; o = C.new"#,
    );
}

#[test]
fn kernel_integer_prefixed_strings() {
    // Hex / oct / bin / decimal prefixes via autodetect (base 0).
    run_tests(&[
        r#"Integer("0x42")"#,
        r#"Integer("0X42")"#,
        r#"Integer("0b101")"#,
        r#"Integer("0B101")"#,
        r#"Integer("0o17")"#,
        r#"Integer("0O17")"#,
        r#"Integer("0d42")"#,
        r#"Integer("042")"#, // leading 0 → octal
        r#"Integer("42")"#,
        r#"Integer("-0x42")"#,
        r#"Integer(" +0x42 ")"#, // whitespace tolerated
        r#"Integer("1_000_000")"#,
        // Explicit base.
        r#"Integer("42", 16)"#,
        r#"Integer("42", 8)"#,
        r#"Integer("0x42", 16)"#, // matching prefix is OK
        // Invalid forms surface ArgumentError; capture the message
        // to verify the quoted-input wording.
        r#"begin; Integer("0x"); rescue ArgumentError => e; e.message; end"#,
        r#"begin; Integer("12abc"); rescue ArgumentError => e; e.message; end"#,
        r#"begin; Integer("0xZZ"); rescue ArgumentError => e; e.message; end"#,
        r#"begin; Integer("__1"); rescue ArgumentError => e; e.message; end"#,
        r#"begin; Integer("1__1"); rescue ArgumentError => e; e.message; end"#,
        r#"begin; Integer("0x42", 10); rescue ArgumentError => e; e.message; end"#,
    ]);
}

#[test]
fn kernel_float_hex_and_underscore() {
    // Hex floats.
    run_tests(&[
        r#"Float("0xA")"#,
        r#"Float("0X1f")"#,
        r#"Float("0xA.B")"#,
        r#"Float("0xA.Bp3")"#,
        r#"Float("0x1.8p+3")"#,
        // Decimal with underscores between digits.
        r#"Float("10_1_0.5_5_5")"#,
        r#"Float("1.5e1_0")"#,
        // Whitespace and sign.
        r#"Float(" -1.5 ")"#,
    ]);
    // Forms CRuby rejects.
    run_tests(&[
        r#"begin; Float(""); rescue ArgumentError => e; e.message; end"#,
        r#"begin; Float("nan"); rescue ArgumentError => e; e.message; end"#,
        r#"begin; Float("inf"); rescue ArgumentError => e; e.message; end"#,
        r#"begin; Float("10__10"); rescue ArgumentError => e; e.message; end"#,
        r#"begin; Float("_1.0"); rescue ArgumentError => e; e.message; end"#,
        r#"begin; Float("1.0_"); rescue ArgumentError => e; e.message; end"#,
        r#"begin; Float("0b1"); rescue ArgumentError => e; e.message; end"#,
        r#"begin; Float("10e10.5"); rescue ArgumentError => e; e.message; end"#,
    ]);
}

#[test]
fn kernel_rational() {
    run_tests(&[
        // Integer arguments
        "Rational(3, 4).to_s",
        "Rational(6, 4).to_s",
        // Single integer
        "Rational(5).to_s",
        // Float argument
        "Rational(1.5).to_s",
        "Rational(0.0).to_s",
        // Two floats
        "Rational(1.5, 2.0).to_s",
        // Mixed float/int
        "Rational(1.5, 3).to_s",
        // Rational passthrough
        "Rational(Rational(3, 4)).to_s",
        // Rational / Integer
        "Rational(Rational(3, 4), 2).to_s",
    ]);
    // Division by zero
    run_test_error("Rational(1, 0)");
    // Type error
    run_test_error("Rational(:foo)");
}

/// `Rational(*, exception: false)` swallows conversion errors and
/// returns nil instead of raising — same shape as
/// `Float(*, exception: …)` and `Integer(*, exception: …)`.
#[test]
fn kernel_rational_exception_kw() {
    run_tests(&[
        // Symbol can't coerce; with exception: false ⇒ nil.
        r#"Rational(:foo, exception: false).inspect"#,
        // Two-arg form also honors the kwarg.
        r#"Rational(:foo, 2, exception: false).inspect"#,
        // exception: true is the default — still returns the result.
        r#"Rational(3, 2, exception: true).to_s"#,
    ]);
    // exception: true preserves the error (`Rational(:foo)`).
    run_test_error(r#"Rational(:foo, exception: true)"#);
}

#[test]
fn kernel_integer_exception_and_coercion() {
    // `exception: false` swallows conversion errors -> nil.
    run_tests(&[
        r#"Integer("abc", exception: false).inspect"#,
        r#"Integer(nil, exception: false).inspect"#,
        r#"Integer("---1", exception: false).inspect"#,
        r#"Integer("42", exception: false)"#,
    ]);
    // NaN / Infinity raise FloatDomainError.
    run_test_error("Integer(0.0 / 0.0)");
    run_test_error("Integer(1.0 / 0.0)");
    // to_int returning a non-Integer falls back to to_i.
    run_test_with_prelude(
        r#"Integer(o)"#,
        r#"class C; def to_int; "1"; end; def to_i; 42; end; end; o = C.new"#,
    );
    run_test_with_prelude(
        r#"Integer(o)"#,
        r#"class C; def to_int; nil; end; def to_i; 7; end; end; o = C.new"#,
    );
}

#[test]
fn kernel_float_exception_and_overflow() {
    // Overflow of a valid literal -> Infinity (not ArgumentError).
    run_tests(&[
        r#"Float("2e1000").infinite?"#,
        r#"Float("2E1000") == Float::INFINITY"#,
        r#"Float("abc", exception: false).inspect"#,
        r#"Float(nil, exception: false).inspect"#,
    ]);
    // nil -> TypeError.
    run_test_error("Float(nil)");
    // `_` adjacent to the exponent marker is rejected.
    run_test_error(r#"Float("2e_100")"#);
    run_test_error(r#"Float("2_e100")"#);
    run_test_error(r#"Float("20e100_")"#);
    // #to_f must return a Float, not an Integer.
    run_test_error(r#"o = Object.new; def o.to_f; 123; end; Float(o)"#);
}

#[test]
fn kernel_complex_string_parsing() {
    run_tests(&[
        r#"Complex("9").to_s"#,
        r#"Complex("-3").to_s"#,
        r#"Complex("2/3").to_s"#,
        r#"Complex("4+2/3i").to_s"#,
        r#"Complex("2.3").to_s"#,
        r#"Complex("4+2.3i").to_s"#,
        r#"Complex("35i").to_s"#,
        r#"Complex("i").to_s"#,
        r#"Complex("-i").to_s"#,
        r#"Complex("79+4i").to_s"#,
        r#"Complex("79-i").to_s"#,
        r#"Complex("79+4J").to_s"#,
        r#"Complex("2e3+4i").to_s"#,
        r#"Complex("  79+4i  ").to_s"#,
        r#"Complex("7_9+4_0i").to_s"#,
        // exception: false swallows parse errors.
        r#"Complex("ruby", exception: false).inspect"#,
        r#"Complex("79+4iruby", exception: false).inspect"#,
        r#"Complex("NaN", exception: false).inspect"#,
        r#"Complex("7__9+4__0i", exception: false).inspect"#,
    ]);
    // Invalid strings raise ArgumentError; nil raises TypeError.
    run_test_error(r#"Complex("ruby")"#);
    run_test_error(r#"Complex("Infinity")"#);
    run_test_error("Complex(nil)");
    run_test_error("Complex(0, nil)");
    // #to_c coercion for a single non-Numeric argument.
    run_test_with_prelude(
        r#"Complex(o).to_s"#,
        r#"class C; def to_c; Complex(0, 1); end; end; o = C.new"#,
    );
}

#[test]
fn kernel_conversion_branch_coverage() {
    // Integer: bare nil -> TypeError; -Infinity branch; valid
    // float truncation; exception:false on a float-domain error.
    run_test_error("Integer(nil)");
    run_test_error("Integer(-1.0 / 0.0)");
    run_tests(&[
        "Integer(3.99)",
        "Integer(-3.99)",
        r#"Integer(0.0 / 0.0, exception: false).inspect"#,
        r#"Integer(1.0 / 0.0, exception: false).inspect"#,
        r#"Integer("0b1010")"#,
        r#"Integer("0o17")"#,
        r#"Integer("0xff")"#,
        r#"Integer("  -10  ")"#,
    ]);
    run_test_with_prelude(
        r#"Integer(o)"#,
        r#"class C; def to_int; 99; end; end; o = C.new"#,
    );
    // Float: successful #to_f coercion; exception:false -> nil;
    // hex float literal string.
    run_test_with_prelude(
        r#"Float(o)"#,
        r#"class C; def to_f; 1.5; end; end; o = C.new"#,
    );
    run_tests(&[
        r#"Float(nil, exception: false).inspect"#,
        r#"Float("1.0e3")"#,
        r#"Float("0x1.8p3")"#,
        r#"Float(:sym, exception: false).inspect"#,
    ]);
    run_test_error("Float(:sym)");
    // Complex: exception:false -> nil; symbol real part; numeric
    // pairs; invalid polar.
    run_tests(&[
        r#"Complex(nil, exception: false).inspect"#,
        r#"Complex(1, 2).to_s"#,
        r#"Complex(1.5, -2).to_s"#,
        r#"Complex("ruby", exception: false).inspect"#,
    ]);
    // A non-real (Symbol) part is a TypeError even with
    // `exception: false` (CRuby raises regardless).
    run_test_error("Complex(:x, 0)");
    run_test_error("Complex(:x, 0, exception: false)");
    run_test_error(r#"Complex("1@")"#);
}

/// The fold answers from the receiver's *real* class, so a singleton
/// (`def o.x`) must not change the result, a subclass must not count as
/// its parent, and a module must never match. A non-literal argument has
/// to keep the generic path, where a non-class argument still raises.
#[test]
fn object_instance_of_jit() {
    run_test(
        r##"
            class C; end
            class D < C; end
            o = C.new
            def o.only_mine; end

            r = nil
            i = 0
            while i < 30
              r = [o.instance_of?(C), o.instance_of?(D),
                   D.new.instance_of?(D), D.new.instance_of?(C),
                   1.instance_of?(Integer), 1.instance_of?(Numeric),
                   "s".instance_of?(String), nil.instance_of?(NilClass),
                   :s.instance_of?(Symbol), o.instance_of?(Comparable)]
              i += 1
            end
            r
            "##,
    );
    // Argument not known at compile time: the generic path must still
    // answer correctly, and still raise for a non-class argument.
    run_test(
        r##"
            class C; end
            o = C.new
            klasses = [C, String, Object]
            r = []
            i = 0
            while i < 30
              r = klasses.map { |k| o.instance_of?(k) }
              i += 1
            end
            r << (begin; o.instance_of?(3); rescue TypeError; :typeerr; end)
            r
            "##,
    );
}

#[test]
fn object_instance_of() {
    run_tests2(&[
        r#"5.instance_of?(Integer)"#,
        r#"5.instance_of?(Float)"#,
        r#":ruby.instance_of?(Symbol)"#,
        r#":ruby.instance_of?(Object)"#,
    ]);
    run_test2(
        r#"
        class C < Object
        end
        class S < C
        end

        obj = S.new
        [obj.instance_of?(S), obj.instance_of?(C)]
        "#,
    );
    run_test_error(r#"5.instance_of?(7)"#);
}

#[test]
fn object_isa() {
    run_tests(&[
        "4.is_a? Integer",
        "4.5.is_a? Integer",
        "'Ruby'.is_a? Integer",
        "4.5.is_a? Float",
        "'Ruby'.is_a? Float",
    ]);
    run_test(
        r#"
        class C
        end
        C.new.is_a? C"#,
    );
    run_test(
        r#"
        class S
        end
        class C < S
        end
        c = C.new
        [c.is_a?(S), c.is_a?(C)]"#,
    );
    // Walks include / superclass chain so JIT must consult ancestors.
    // kind_of? alias resolves to the same inline.
    run_tests(&[
        r#"
            [5.is_a?(Integer), 5.is_a?(Numeric), 5.is_a?(Comparable),
             5.is_a?(Object), 5.is_a?(Kernel), 5.is_a?(BasicObject),
             5.is_a?(Float), 5.is_a?(String)]
            "#,
        r#"[5.kind_of?(Integer), 5.kind_of?(Float), "x".kind_of?(String)]"#,
    ]);
    // Make is_a? called from a hot method so the JIT compiles and
    // fires the inline (run_test runs the snippet 25 times).
    run_test(
        r#"
            def check(o); o.is_a?(Integer); end
            r = []
            1000.times { r << check(1) }
            r.uniq
            "#,
    );
}

#[test]
fn object_nil() {
    run_tests(&[
        "4.nil?",
        "4.5.nil?",
        "nil.nil?",
        "true.nil?",
        "false.nil?",
        "[].nil?",
    ]);
}

/// #2221, #2223: a lone command string is the shell's by CRuby's
/// rule (`rb_exec_fillarg`) and a program with its arguments is
/// never the shell's, on every way to a child alike: `system` with
/// and without options, `spawn`, the backtick and `IO.popen`. A
/// command that could not be exec'd leaves the exit 127 of a child
/// that was really forked (`$?.pid`), and `exception: true` names
/// the command as it was written.
#[test]
fn command_string_reaches_the_shell_as_in_cruby() {
    run_test_once(
        r##"
            t = ->(&b) { b.call rescue "#{$!.class}: #{$!.message}" }
            st = -> { s = $?; s && [s.exitstatus, s.pid > 0] }
            res = []
            # One command string, which the shell runs when it looks like shell
            # syntax: an assignment before the command name, a word that is only
            # shell syntax, a comment. Otherwise it is split at spaces and tabs.
            ["FOO=1 true", " FOO=1 true", "A=b/true", "a/b=c", "true A=1", "exit 4", "true # x",
             "true\ttrue", "true　x", "nonexistent_cmd_xyz arg", "", "exitx", ":"].each do |c|
              res << [c, t.() { system(c) }, st.()]
              res << t.() { system(c, exception: true) }
              res << t.() { system(c, in: :in, exception: true) }
              res << [t.() { Process.wait(spawn(c)); :pid }, st.()]
              res << [t.() { `#{c}` }, st.()]
              res << [t.() { IO.popen(c, &:read) }, st.()]
            end
            # Several arguments are a program and its arguments, never the shell's.
            [["exit", "4"], ["FOO=1", "true"], ["true", "$HOME"], [["true", "argv0"]]].each do |c|
              res << [c, t.() { system(*c) }, st.()]
              res << t.() { system(*c, exception: true) }
              res << [t.() { Process.wait(spawn(*c)); :pid }, st.()]
            end
            res << `/bin/echo A=1`
            # A lone Hash is the options, which leaves no command.
            res << [t.() { system(exception: true) }, t.() { system({}) }]
            # The backtick forgets `$?` on entry, and takes a String only.
            system("exit 3")
            res << [t.() { `\0` }, $?, t.() { Kernel.send(:`, ["true"]) }]
            res
            "##,
    );
}

#[test]
fn a_null_byte_in_a_command() {
    // The command and its arguments are C strings to exec(2): a NUL
    // in one is an ArgumentError of the call itself, in backticks
    // (which had it as RuntimeError "Unknown error") and in `system`
    // (which answered nil) as in `spawn`, `exec` and `IO.popen`
    // (#2193). `system` reads its arguments before it forgets `$?`,
    // backticks forget it first.
    run_test_once(
        r##"
            calls = {
              backtick: -> { `echo a\0b` },
              percent_x: -> { %x(echo a\0b) },
              binary: -> { `echo \xff\0` },
              to_str: -> { o = Object.new; def o.to_str = "echo a\0b"; Kernel.send(:`, o) },
              system: -> { system("echo a\0b") },
              system_arg: -> { system("echo", "a\0b") },
              system_program: -> { system("ec\0ho", "a") },
              system_exception: -> { system("echo a\0b", exception: true) },
              system_false: -> { system("echo a\0b", exception: false) },
              system_env: -> { system({ "A" => "1" }, "echo a\0b") },
              system_argv0: -> { system(["echo", "ec\0ho"], "a") },
              system_redirect: -> { system("echo a\0b", out: File::NULL) },
              system_only_nul: -> { system("\0") },
            }
            calls.map do |name, call|
              system("true")
              res = begin
                call.()
              rescue => e
                [e.class, e.message]
              end
              [name, res, $?.nil? ? nil : $?.exitstatus]
            end
            "##,
    );
    // A command without one still runs, and still leaves its status.
    run_test_once(
        r##"
            [`echo a b`, $?.exitstatus, system("exit 3"), $?.exitstatus,
             (`nonexistent_command_2193` rescue $!.class), $?.exitstatus,
             system("nonexistent_command_2193"), $?.exitstatus]
            "##,
    );
}

#[test]
fn system_runs_a_script_without_a_shebang_through_sh() {
    // An executable text file without a shebang fails `execve` with
    // ENOEXEC and runs through /bin/sh instead (execvp's fallback).
    // From a thread, so the child's signal mask is reset on that
    // path too (`scheduler::empty_sigmask`).
    run_test_once(
        r#"
            require 'tmpdir'
            path = File.join(Dir.tmpdir, "mrb_noshebang_#{Process.pid}")
            File.write(path, "exit 7\n")
            File.chmod(0o755, path)
            r = Thread.new { [system(path), $?.exitstatus, system(path, "a")] }.value
            File.delete(path)
            r
            "#,
    );
}

#[test]
fn kernel_system() {
    run_tests(&[
        r#"system "ls""#,
        r#"system "jkjkjk""#,
        r#"system "*""#,
        r#"`pwd`"#,
        r#"`*`"#,
        // env hash / spawn options / exception: go through `spawn`.
        r#"system({"MONORUBY_SYS_T" => "x"}, "sh", "-c", "test \"$MONORUBY_SYS_T\" = x")"#,
        r#"system({"MONORUBY_SYS_T" => "1"}, "sh", "-c", "exit 3"); $?.exitstatus"#,
        r#"system("sh", "-c", "exit 0", chdir: "/")"#,
        r#"system({"MONORUBY_SYS_T" => "1"}, "no_such_cmd_qq_zz")"#,
        r#"system("true", exception: true)"#,
        r#"begin; system({"MONORUBY_SYS_T" => "1"}, "sh", "-c", "exit 2", exception: true); rescue RuntimeError => e; e.message; end"#,
        r#"begin; system({"MONORUBY_SYS_T" => "1"}, "no_such_cmd_qq_zz", exception: true); rescue SystemCallError => e; e.class; end"#,
        // `exception: nil` is the default; it may ride with other options.
        r#"system("true", exception: nil)"#,
        r#"system("sh", "-c", "exit 0", chdir: "/", exception: true)"#,
        r#"system("sh", "-c", "exit 5", chdir: "/", exception: false)"#,
        // A child killed by a signal is reported as such.
        r#"begin; system("sh", "-c", "kill -9 $$", chdir: "/", exception: true); rescue RuntimeError => e; e.message; end"#,
    ]);
    run_test_error(r#"``"#);
    run_test_error(r#"system()"#);
}

#[test]
fn require_miss_skips_gem_activation() {
    // A miss on a relative, absolute, `./`, `../` or `~` name is a plain
    // LoadError without consulting rubygems; only a bare feature name
    // falls back to `Gem.try_activate`.
    run_test_once(
        r#"
            res = []
            ["/no/such/mrb_feat_zz", "./no_such_mrb_feat_zz", "../no_such_mrb_feat_zz",
             "no_such_mrb_feat_zz"].each do |name|
              res << (begin; require name; rescue LoadError => e; e.path; end)
            end
            res << (begin; require "~/no_such_mrb_feat_zz"; rescue LoadError; :tilde; end)
            res << (begin; require_relative "no_such_mrb_feat_zz"; rescue LoadError; :rel; end)
            res
            "#,
    );
}

#[test]
fn to_enum() {
    run_test(
        r#"
        e = [1,2,3,4,5].to_enum
        e.next
        "#,
    );
}

#[test]
fn send() {
    run_test(
        r#"
        "ruby".send(:sub, /./, "R")
        "#,
    );
    run_test(
        r#"
        class Foo
            def foo() "foo" end
            def bar() "bar" end
            def baz() "baz" end
        end
        methods = {1 => :foo, 2 => :bar, 3 => :baz}
        f = Foo.new
        [f.send(methods[1]), f.send(methods[2]), f.send(methods[3])]
        "#,
    );
    run_test_with_prelude(
        r#"
            o.send(:f){ 3 }
            "#,
        r#"
            class C
                def f
                    yield
                end
            end
            o = C.new
            "#,
    );
}

/// A `send` with nothing to take the method name from, in compiled code
/// (#2821: the JIT compiler panicked on the site with no argument at all;
/// #2792: the empty splat raised with another message than the builtin).
#[test]
fn object_send_no_method_name() {
    run_test_with_prelude(
        r##"
        [no_args(1), no_args_under(1), no_args_public(1), no_args_in_block(1), empty_splat(1, []), no_args_block_arg(1)]
        "##,
        r##"
        def no_args(o)
          r = nil
          i = 0
          while i < 200
            r = (begin; o.send; rescue ArgumentError => e; e.message; end)
            i += 1
          end
          r
        end
        def no_args_under(o)
          r = nil
          200.times { r = (begin; o.__send__; rescue ArgumentError => e; e.message; end) }
          r
        end
        def no_args_public(o)
          r = nil
          200.times { r = (begin; o.public_send; rescue ArgumentError => e; e.message; end) }
          r
        end
        def no_args_in_block(o)
          [1].each { o.send }
        rescue ArgumentError => e
          e.message
        end
        def empty_splat(o, a)
          r = nil
          200.times { r = (begin; o.send(*a); rescue ArgumentError => e; e.message; end) }
          r
        end
        def no_args_block_arg(o)
          r = nil
          b = proc { 1 }
          200.times { r = (begin; o.send(&b); rescue ArgumentError => e; e.message; end) }
          r
        end
        "##,
    );
}

#[test]
fn object_send() {
    run_test_with_prelude(
        r##"
        o = C.new
        [o.send(:foo), o.send("foo"), o.send(:bar, 20), o.send(*[:foo]), o.send(*["bar", 100])]
        "##,
        r##"
        class C
            def foo
                1
            end
            def bar(x)
                x
            end
        end
        "##,
    );
    run_test_error(
        r##"
        class C
            def foo
                1
            end
        end
        C.new.send
        "##,
    );
    run_test_error(
        r##"
        class C
            def foo
                1
            end
        end
        C.new.send(200, 100)
        "##,
    );
    run_test_error(
        r##"
        class C
            def foo
                1
            end
        end
        C.new.send(:foo, 100)
        "##,
    );
    run_test_error(
        r##"
        class C
            def foo
                1
            end
        end
        C.new.send(*[])
        "##,
    );
    run_test_error(
        r##"
          class C
            def b(x, y, z)
              puts "x=#{[x, y, z]}"
            end
          end

          o = C.new
          30.times do |x|
            if x == 28 then
              eval('class C; def b(x); puts "x=#{x}" ;end; end')
            end
            o.send(:b, x, 2, 3)
          end
            "##,
    );
}

///
/// `send(:literal)` is resolved at compile time and compiled as the
/// direct call it spells (`CallSiteInfo::send_direct`), so these cover
/// the semantics that rewrite has to keep. Every loop is long enough
/// that the site is JIT-compiled inside a single evaluation.
///
#[test]
fn variadic_native_arguments() {
    // Natives declared `BuiltinDef::variadic` take their
    // positionals in `VARIADIC_CAP` fixed slots and box only an
    // overflow (`Lfp::variadic_args`): every arity around the cap,
    // with keywords, a block, and through the Symbol#to_proc fast
    // path, against CRuby with the JIT warm.
    run_tests(&[
        r##"big = Array.new(13) { |i| "x#{i}" }; ["abc".start_with?, "abc".start_with?("ab"), "abc".start_with?(*Array.new(7, "zz"), "a"), "abc".start_with?(*Array.new(8, "zz"), "a"), "abc".start_with?(*big, "ab"), "abc".start_with?(*big)]"##,
        r##"r = "abc".start_with?(/a(b)/); [r, $~[1]]"##,
        r##"["abc".end_with?, "abc".end_with?("bc"), "abc".end_with?(*Array.new(8, "zz"), "c"), "abc".end_with?(*Array.new(12, "zz"), "c"), "abc".end_with?(*Array.new(12, "zz"))]"##,
        r##"begin; "abc".end_with?(/c/); rescue => e; e.class; end"##,
        r##"begin; "abc".end_with?(1); rescue => e; e.class; end"##,
        r##"begin; "a\xff".b.end_with?("é"); rescue => e; e.class; end"##,
        r##"[:abc.start_with?("a", "zz"), :abc.start_with?(*Array.new(8, "zz"), "a"), :abc.start_with?, :abc.end_with?("c"), :abc.end_with?, :abc.end_with?(*Array.new(8, "zz"), "c"), :abc.end_with?(*Array.new(12, "zz"), "c"), :"é=".end_with?("="), :"é=".end_with?("é")]"##,
        r##"r = :abc.start_with?(/a(b)/); [r, $~[1]]"##,
        r##"begin; :abc.end_with?(/c/); rescue => e; e.class; end"##,
        r##"class VC; def m(*a, **k, &b) = [a, k, b&.call]; private def priv(x) = x * 2; def method_missing(n, *a) = [:mm, n, a]; end; c = VC.new; [c.send(:m), c.send(:m, *(1..8)), c.send(:m, *(1..12)), c.send(:m, 1, a: 2), c.send(:m, 1) { 42 }, c.send(:priv, 3), c.send("priv", 4), c.send(:nope, 1, 2), c.__send__(:m, *(1..8), z: 1)]"##,
        r##"class VD; def m(*a, **k) = [a, k]; private def priv(x) = x; def method_missing(n, *a) = [:mm, n, a]; end; c = VD.new; [c.public_send(:m, 1, 2), c.public_send(:m, *(1..9)), c.public_send(:priv, 3), c.public_send(:m, k: 1)]"##,
        r##"c = Object.new; begin; c.send; rescue => e; [e.class, e.message]; end"##,
        r##"c = Object.new; begin; c.public_send; rescue => e; [e.class, e.message]; end"##,
        r##"class VB < BasicObject; def hi(*a, **k) = [:hi, a, k]; end; b = VB.new; [b.__send__(:hi), b.__send__(:hi, *(1..9)), b.__send__(:hi, 1, k: 2)]"##,
        r##"c = Object.new; [c.instance_exec { self.class }, c.instance_exec(1, 2, 3) { |*a| a }, c.instance_exec(*(1..9)) { |*a| a }, c.instance_exec(*(1..13)) { |a, *b, z| [a, b.size, z] }]"##,
        r##"pr = proc { |*a, **k| [a, k] }; [pr.call, pr.call(1, 2), pr.call(*(1..9)), pr.call(*(1..13)), pr.call(1, k: 2), pr[*(1..9)], pr.yield(1, 2), pr === 5, pr.call({ a: 1 })]"##,
        r##"l = lambda { |a, b = 2, *c| [a, b, c] }; [l.call(1), l.call(*(1..9)), (l.call rescue $!.class)]"##,
        r##"class VE; def m(*a, **k, &b) = [a, k, b&.call]; end; c = VE.new; [:+.to_proc.call(1, 2), :m.to_proc.call(c, *(1..8)), :m.to_proc.call(c, *(1..12)), :m.to_proc.call(c, 1, k: 2), :m.to_proc.call(c, 1) { 7 }, (:m.to_proc.call rescue $!.class)]"##,
        // The `&:sym` and `&method(:m)` bodies through yield, map and
        // call, with keywords, and what they report as parameters.
        r##"class VF; def m(*a, **k, &b) = [a, k, b&.call]; def mm = 1; end; c = VF.new; def vf_y(&b) = yield(VF.new, *(1..9)); def vf_y0(&b) = yield; [[1, 2, 3].map(&:to_s), [[1, 2]].map(&:first), vf_y(&:m), (vf_y0(&:to_s) rescue $!.class), :m.to_proc.curry(2)[c][1], [c].map(&:m), :m.to_proc.arity, :m.to_proc.parameters, :m.to_proc.lambda?, "".method(:end_with?).parameters, "".method(:end_with?).arity, :abc.method(:end_with?).arity]"##,
        r##"class VG; def m(*a, **k, &b) = [a, k, b&.call]; def mm = 1; end; c = VG.new; def vg_y2(&b) = yield(1, 2, 3); o = Object.new; def o.method_missing(n, *a, **k) = [n, a, k]; def o.respond_to_missing?(*) = true; [c.method(:mm).to_proc.call, c.method(:m).to_proc.call(1, 2), c.method(:m).to_proc.call(*(1..9)), c.method(:m).to_proc.call(*(1..13)), c.method(:m).to_proc.call(1, k: 2), c.method(:m).to_proc.call(1) { 5 }, [1, 2].map(&c.method(:m)), vg_y2(&c.method(:m)), o.method(:zz).to_proc.call(1, 2), o.method(:zz).to_proc.call(1, k: 3), c.method(:m).to_proc.arity, c.method(:m).to_proc.parameters, c.method(:m).to_proc.lambda?]"##,
    ]);
}

#[test]
fn object_send_literal_name() {
    // What `send` is for: private and protected targets, plus an
    // accessor, a block and the `__send__` spelling.
    run_test_with_prelude(
        r##"
        o = C.new
        o.at = 3
        acc = []
        i = 0
        while i < 300
          acc << o.send(:pub, i % 2)
          acc << o.send(:pri)
          acc << o.send(:pro)
          acc << o.send(:at)
          acc << o.send(:blk) { |x| x * 2 }
          acc << o.__send__(:pub, 9)
          i += 1
        end
        acc.uniq
        "##,
        r##"
        class C
          def pub(x) = "pub#{x}"
          private def pri = "pri"
          protected def pro = "pro"
          def blk = (yield 21)
          attr_accessor :at
        end
        "##,
    );
    // A polymorphic site: the receiver classes agree on `send` and on
    // nothing else, so no one class's resolution may be baked in.
    run_test(
        r##"
        class P1; def go = "P1"; end
        class P2; def go = "P2"; end
        class P3; def go = "P3"; end
        objs = [P1.new, P2.new, P3.new]
        out = []
        i = 0
        while i < 300
          out << objs[i % 3].send(:go)
          i += 1
        end
        out.each_slice(3).to_a.uniq
        "##,
    );
    // No compile-time resolution: the name lookup has to stay, and
    // find `method_missing`.
    run_test(
        r##"
        class M
          def method_missing(name, *a) = "mm:#{name}:#{a.size}"
          def respond_to_missing?(n, p = false) = true
        end
        o = M.new
        out = []
        i = 0
        while i < 300
          out << o.send(:nope, 1, 2)
          i += 1
        end
        out.uniq
        "##,
    );
    // `send(:send, ...)`, and a BasicObject receiver.
    run_test(
        r##"
        class N; def f(x) = x + 1; end
        class Bare < BasicObject; def hi = "hi"; end
        o = N.new
        b = Bare.new
        out = []
        i = 0
        while i < 300
          out << o.send(:send, :f, i % 3)
          out << b.__send__(:hi)
          i += 1
        end
        out.uniq.sort_by { |x| x.to_s }
        "##,
    );
    // The receiver class flips after the site has been compiled with
    // one class's resolution baked in. The miss takes the site's
    // ordinary recompile policy, and the recompile reads the `send`
    // site's polymorphic method cache — by then holding both classes —
    // so it settles on the name lookup instead of flip-flopping.
    run_test(
        r##"
        class F1; def go = "F1"; end
        class F2; def go = "F2"; end
        out = []
        o = F1.new
        i = 0
        while i < 600
          out << o.send(:go)
          o = F2.new if i == 300
          i += 1
        end
        [out.first, out.last, out.uniq]
        "##,
    );
    // The argument count is still the target's business.
    run_test_error(
        r##"
        class N; def f(x) = x + 1; end
        o = N.new
        i = 0
        while i < 300
          o.send(:f, 1)
          i += 1
        end
        o.send(:f, 1, 2)
        "##,
    );
}

///
/// A definition that lands after the `send(:literal)` site is compiled
/// has to retire the resolution baked into it — the target's, and
/// `send`'s own.
///
#[test]
fn object_send_literal_name_redefinition() {
    run_test_once(
        r##"
        class R; def t = "old"; end
        o = R.new
        out = []
        i = 0
        while i < 300
          out << o.send(:t)
          eval('class R; def t = "new"; end') if i == 200
          i += 1
        end
        out.uniq
        "##,
    );
    run_test_once(
        r##"
        class S; def t = "target"; end
        o = S.new
        out = []
        i = 0
        while i < 300
          out << o.send(:t)
          eval('class S; def send(*a) = "mine:#{a[0]}"; end') if i == 200
          i += 1
        end
        [out.uniq, o.__send__(:t)]
        "##,
    );
}

#[test]
fn public_send() {
    run_test(
        r##"
        class C
          def foo; "foo"; end
        end
        C.new.public_send(:foo)
        "##,
    );
    run_test(
        r##"
        class C
          def bar(x); x * 2; end
        end
        C.new.public_send(:bar, 21)
        "##,
    );
    run_test(
        r##"
        class C
          def baz; yield + 1; end
        end
        C.new.public_send(:baz) { 41 }
        "##,
    );
    // private method => NoMethodError
    run_test_error(
        r##"
        class C
          private def pri; "private"; end
        end
        C.new.public_send(:pri)
        "##,
    );
    // protected method => NoMethodError even from same class hierarchy
    run_test_error(
        r##"
        class C
          protected def pro; "protected"; end
          def call_pro(other); other.public_send(:pro); end
        end
        C.new.call_pro(C.new)
        "##,
    );
    // protected method from outside => NoMethodError
    run_test_error(
        r##"
        class C
          protected def pro; "protected"; end
        end
        C.new.public_send(:pro)
        "##,
    );
}

#[test]
fn methods() {
    run_test_with_prelude(
        r##"
        [
          obj.singleton_methods(false).sort,
          (obj.singleton_methods(true) - obj2.singleton_methods(true)).sort,
          obj.methods(false).sort,
          (obj.methods(true) - obj2.methods(true)).sort,
          Foo.singleton_methods(false).sort,
          (Foo.singleton_methods(true) - Foo2.singleton_methods(true)).sort
        ]
        "##,
        r##"
        Parent = Class.new

        class <<Parent
          private;   def private_class_parent() end
          protected; def protected_class_parent() end
          public;    def public_class_parent() end
        end

        Foo = Class.new(Parent)
        Foo2 = Class.new()

        class <<Foo
          private;   def private_class_foo() end
          protected; def protected_class_foo() end
          public;    def public_class_foo() end
        end

        module Bar
          private;   def private_bar()   end
          protected; def protected_bar() end
          public;    def public_bar()    end
        end

        obj = Foo.new
        obj2 = Foo.new

        class << obj
          include Bar
          private;   def private_self()   end
          protected; def protected_self() end
          public;    def public_self()    end
        end
        "##,
    );
}

#[test]
fn define_singleton_method() {
    // with block
    run_test(
        r#"
            obj = Object.new
            obj.define_singleton_method(:greet) { "hello" }
            obj.greet
            "#,
    );
    // with block taking arguments
    run_test(
        r#"
            obj = Object.new
            obj.define_singleton_method(:add) { |a, b| a + b }
            obj.add(3, 4)
            "#,
    );
    // returns symbol
    run_test(
        r#"
            obj = Object.new
            obj.define_singleton_method(:foo) { 42 }
            "#,
    );
    // with string name
    run_test(
        r#"
            obj = Object.new
            obj.define_singleton_method("bar") { "baz" }
            obj.bar
            "#,
    );
    // with Proc
    run_test(
        r#"
            obj = Object.new
            pr = Proc.new { |x| x * 2 }
            obj.define_singleton_method(:double, pr)
            obj.double(5)
            "#,
    );
    // with Method
    run_test(
        r#"
            class Foo
              def hello
                "hello from Foo"
              end
            end
            obj = Foo.new
            obj.define_singleton_method(:greet, obj.method(:hello))
            obj.greet
            "#,
    );
    // with UnboundMethod
    run_test(
        r#"
            class Foo
              def hi
                "hi"
              end
            end
            obj = Foo.new
            obj.define_singleton_method(:greet, Foo.instance_method(:hi))
            obj.greet
            "#,
    );
    // does not affect other instances
    run_test(
        r#"
            a = Object.new
            b = Object.new
            a.define_singleton_method(:only_a) { "only a" }
            [a.only_a, b.respond_to?(:only_a)]
            "#,
    );
    // error: no block and no method given
    run_test_error(
        r#"
            obj = Object.new
            obj.define_singleton_method(:foo)
            "#,
    );
    // error: wrong argument type
    run_test_error(
        r#"
            obj = Object.new
            obj.define_singleton_method(:foo, 42)
            "#,
    );
}

#[test]
fn initialize_copy() {
    // initialize_copy with same object returns self
    run_test(
        r#"
            class Foo
              def initialize
                @a = 1
              end
            end
            obj = Foo.new
            obj.send(:initialize_copy, obj).equal?(obj)
            "#,
    );
    // initialize_copy with same class succeeds
    run_test(
        r#"
            class Foo
              def initialize
                @a = 1
              end
            end
            a = Foo.new
            b = Foo.new
            b.send(:initialize_copy, a).equal?(b)
            "#,
    );
    // initialize_copy with different class raises TypeError
    run_test_error(
        r#"
            class Foo; end
            class Bar; end
            a = Foo.new
            b = Bar.new
            a.send(:initialize_copy, b)
            "#,
    );
}

#[test]
fn initialize_clone() {
    // initialize_clone delegates to initialize_copy
    run_test(
        r#"
            class Foo
              def initialize
                @a = 1
              end
            end
            a = Foo.new
            b = Foo.new
            b.send(:initialize_clone, a).equal?(b)
            "#,
    );
    // initialize_clone with different class raises TypeError via initialize_copy
    run_test_error(
        r#"
            class Foo; end
            class Bar; end
            a = Foo.new
            b = Bar.new
            a.send(:initialize_clone, b)
            "#,
    );
    // overridden initialize_clone is called
    run_test(
        r#"
            $called = []
            class Foo
              def initialize_clone(orig)
                $called << :initialize_clone
                super
              end
              def initialize_copy(orig)
                $called << :initialize_copy
                super
              end
            end
            a = Foo.new
            b = Foo.new
            b.send(:initialize_clone, a)
            $called
            "#,
    );
}

#[test]
fn initialize_dup() {
    // initialize_dup delegates to initialize_copy
    run_test(
        r#"
            class Foo
              def initialize
                @a = 1
              end
            end
            a = Foo.new
            b = Foo.new
            b.send(:initialize_dup, a).equal?(b)
            "#,
    );
    // initialize_dup with different class raises TypeError via initialize_copy
    run_test_error(
        r#"
            class Foo; end
            class Bar; end
            a = Foo.new
            b = Bar.new
            a.send(:initialize_dup, b)
            "#,
    );
    // overridden initialize_dup is called
    run_test(
        r#"
            $called = []
            class Foo
              def initialize_dup(orig)
                $called << :initialize_dup
                super
              end
              def initialize_copy(orig)
                $called << :initialize_copy
                super
              end
            end
            a = Foo.new
            b = Foo.new
            b.send(:initialize_dup, a)
            $called
            "#,
    );
}

#[test]
fn exit_bang() {
    // exit! is defined and callable (we test via respond_to? since actually
    // calling it would terminate the process immediately)
    run_tests(&["respond_to?(:exit!)", "Process.respond_to?(:exit!)"]);
}

#[test]
fn puts_delegates_to_stdout() {
    // Kernel#puts delegates to $stdout.puts
    run_test_no_result_check(
        r#"
            require "stringio"
            old = $stdout
            $stdout = StringIO.new
            puts "hello"
            result = $stdout.string
            $stdout = old
            result
            "#,
    );
}

#[test]
fn printf_delegates_to_stdout() {
    run_test_no_result_check(
        r#"
            require "stringio"
            old = $stdout
            $stdout = StringIO.new
            printf("%d", 42)
            result = $stdout.string
            $stdout = old
            result
            "#,
    );
}

#[test]
fn format_to_str() {
    run_test_with_prelude(
        "format(MyFmt.new, 42)",
        r#"
            class MyFmt
              def to_str; "num: %d"; end
            end
            "#,
    );
}

#[test]
fn sprintf_result_encoding() {
    // The result keeps the format String's encoding, widening to an
    // argument's when the format encoding is more restrictive.
    run_test_once(
        r##"(a=format('%s'.encode(Encoding::US_ASCII), 'foobar').encoding.name; b=format('%s'.encode(Encoding::UTF_8), 'x').encoding.name; arg=[98,195,188,114].pack("C*").force_encoding(Encoding::UTF_8); c=("foo %s".dup.force_encoding(Encoding::US_ASCII) % arg).encoding.name; [a,b,c])"##,
    );
}

#[test]
fn sprintf_encoding_error_and_debug() {
    // Incompatible non-ASCII encodings raise Encoding::CompatibilityError;
    // a non-String format operand is coerced via #to_str; excess positional
    // args raise ArgumentError under $DEBUG.
    run_test_once(
        r##"[ (begin; format("hello %s".encode("utf-8"), "world".encode("UTF-16LE")); rescue => e; e.class; end), (o=Object.new; def o.to_str; "%d!"; end; format(o, 5)), (old=$DEBUG; $DEBUG=true; r=(begin; format("test", 1); rescue => e; e.class; end); $DEBUG=old; r) ]"##,
    );
}

#[test]
fn sprintf_hash_flag_zero_precision() {
    // `#` on b/B/x/X does nothing for a zero argument with zero precision.
    run_test(
        r##"[sprintf('%#.0b',0), sprintf('%#.0B',0), sprintf('%#.0x',0), sprintf('%#.0X',0), sprintf('%#b',0), sprintf('%#b',5), sprintf('%#x',255)]"##,
    );
}

#[test]
fn sprintf_verbose_too_many_arguments() {
    // With $VERBOSE, excess positional args warn to $stderr.
    run_test_once(
        r##"(require "stringio"; old=$VERBOSE; $VERBOSE=true; s1=StringIO.new; $stderr=s1; format("test",1); w=s1.string; $stderr=STDERR; $VERBOSE=old; w.include?("too many arguments for format string"))"##,
    );
}

#[test]
fn sprintf_coercion() {
    // %d calls to_int (preferred) then to_i as fallback
    run_test(
        r#"
            class HasToInt; def to_int; 42; end; end
            sprintf("%d", HasToInt.new)
            "#,
    );
    run_test(
        r#"
            class HasToI; def to_i; 99; end; end
            sprintf("%d", HasToI.new)
            "#,
    );
    run_test(
        r#"
            class HasBoth; def to_int; 10; end; def to_i; 20; end; end
            sprintf("%d", HasBoth.new)
            "#,
    );
    // %x, %o, %b also call to_int/to_i
    run_test(
        r#"
            class HasToInt; def to_int; 255; end; end
            sprintf("%x", HasToInt.new)
            "#,
    );
    run_test(
        r#"
            class HasToInt; def to_int; 255; end; end
            sprintf("%o", HasToInt.new)
            "#,
    );
    run_test(
        r#"
            class HasToInt; def to_int; 10; end; end
            sprintf("%b", HasToInt.new)
            "#,
    );
    // %f calls to_f
    run_test(
        r#"
            class HasToF; def to_f; 3.14; end; end
            sprintf("%f", HasToF.new)
            "#,
    );
    // %e calls to_f
    run_test(
        r#"
            class HasToF; def to_f; 2.5; end; end
            sprintf("%.1e", HasToF.new)
            "#,
    );
    // %s calls to_s (not to_str)
    run_test(
        r#"
            class HasToS; def to_s; "hello"; end; end
            sprintf("%s", HasToS.new)
            "#,
    );
    // TypeError when no conversion method
    run_tests(&[
        r#"
            begin
              sprintf("%d", Object.new)
            rescue TypeError => e
              e.message
            end
            "#,
        r#"
            begin
              sprintf("%f", Object.new)
            rescue TypeError => e
              e.message
            end
            "#,
    ]);
}

#[test]
fn sprintf_positional_and_named() {
    run_tests(&[
        r#"sprintf("%1$d %2$d %1$d", 10, 20)"#,
        r#"sprintf("%1$s %2$s %1$s", "a", "b")"#,
        r#"sprintf("%2$d", 10, 20)"#,
        r#"sprintf("%1$05d", 42)"#,
        r#"sprintf("%1$x", 255)"#,
        r#"sprintf("%1$o", 8)"#,
        r#"sprintf("%1$f", 3.14)"#,
        r#"sprintf("%{foo}", foo: "hello")"#,
        r#"sprintf("%{foo} %{bar}", foo: 1, bar: 2)"#,
        r#"sprintf("%{foo} %{foo}", foo: "x")"#,
        r#"sprintf("%<foo>d", foo: 42)"#,
        r#"sprintf("%<foo>05d", foo: 42)"#,
        r#"sprintf("%<foo>10d", foo: 42)"#,
        r#"sprintf("%<foo>x", foo: 255)"#,
        r#"sprintf("%<foo>f", foo: 3.14)"#,
        r#"sprintf("%<foo>s", foo: "hello")"#,
        // Positional `*N$` width / `.*N$` precision stars, mixed
        // with a positional value reference.
        r#""%*1$.*2$3$d" % [10, 5, 1]"#,
        r#""%*1$.*2$3$d" % [-10, 5, 1]"#,
        r#""%-*1$.*2$3$d" % [10, 5, 1]"#,
        r#""%-*1$.*2$3$d" % [-10, 5, 1]"#,
        r#""%*1$.*2$3$d" % [10, -5, 1]"#,
        r#""%2$*1$d" % [5, 42]"#,
        r#""%1$*2$d" % [42, 5]"#,
        // Negative `.*` precision is ignored (sequential form).
        r#""%.*s" % [-1, "abc"]"#,
        r#""%10.*d" % [-3, 7]"#,
    ]);
}

#[test]
fn kernel_clone_and_hash() {
    run_tests(&[
        "[1,2,3].clone",
        r#""hello".clone"#,
        "{a: 1}.clone",
        "1.hash.is_a?(Integer)",
        r#""hello".hash.is_a?(Integer)"#,
        ":foo.hash.is_a?(Integer)",
    ]);
}

// --- tests for module_functions added in PR #328 ---

#[test]
#[allow(non_snake_case)]
fn kernel_String_fn() {
    run_tests(&[
        r#"String(1)"#,
        r#"String(:foo)"#,
        r#"String("hello")"#,
        r#"String(nil)"#,
        r#"String(3.14)"#,
        // to_str takes precedence over to_s
        r#"
              class C
                def to_str; "str"; end
                def to_s;   "should_not_see"; end
              end
              String(C.new)
            "#,
    ]);
    // A String(...) of an object without to_s should raise
    // TypeError. Use a BasicObject subclass to avoid Object#to_s.
    run_test_error(
        r#"
              class X < BasicObject; end
              String(X.new)
            "#,
    );
}

#[test]
#[allow(non_snake_case)]
fn kernel_Hash_fn() {
    run_tests(&[
        r#"Hash(nil)"#,
        r#"Hash([])"#,
        r#"Hash({a: 1})"#,
        r#"
              class HLike
                def to_hash; {b: 2}; end
              end
              Hash(HLike.new)
            "#,
    ]);
    run_test_error(r#"Hash(1)"#);
    run_test_error(r#"Hash("str")"#);
}

#[test]
fn kernel_easy_edges_2026_07() {
    // Object#===: identity wins even when == / equal? lie.
    run_test(
        r##"
            k = Class.new { def ==(o); false; end; def equal?(o); false; end }
            a = k.new
            [a === a, a === k.new]
            "##,
    );
    // Kernel#extend rejects non-Modules (and classes).
    run_test_error("Object.new.extend(String)");
    run_test_error("Object.new.extend(42)");
    // lambda(&proc) is refused; lambda(&lambda) passes through.
    run_test_error("lambda(&proc {})");
    run_test("l = lambda { 5 }; lambda(&l).call");
    // Frozen String has no singleton class.
    run_test_error(r##""frozen-str".freeze.singleton_class"##);
    run_test(r##""mutable-str".dup.singleton_class.class.to_s"##);
    // Kernel#method with a #to_str name; conversion errors propagate.
    run_test(
        r##"
            key = Object.new
            def key.to_str = "upcase"
            "abc".method(key).call
            "##,
    );
    run_test_error("[].method(Object.new)");
    // initialize_clone accepts freeze: (returns the receiver).
    run_test(
        r##"
            a = "a"
            a.send(:initialize_clone, "b", freeze: true).equal?(a)
            "##,
    );
    // respond_to_missing? is a Kernel instance method.
    run_test("Object.instance_method(:respond_to_missing?).owner.to_s");
    // chop/chomp exist only under -n; caller_locations/set_trace_func
    // have module-function shape.
    run_test(
        r##"
            [Kernel.private_instance_methods(false).include?(:chop),
             Kernel.private_instance_methods(false).include?(:chomp),
             Kernel.private_instance_methods(false).include?(:caller_locations),
             Kernel.private_instance_methods(false).include?(:set_trace_func),
             Kernel.respond_to?(:caller_locations),
             Kernel.respond_to?(:set_trace_func)]
            "##,
    );
}

#[test]
fn kernel_integer_srand_edges() {
    // Integer(): #to_str wins over #to_i; base demands string-likes;
    // huge Floats convert exactly.
    run_test(
        r##"
            o = Object.new
            def o.to_str = "42"
            def o.to_i = 7
            Integer(o)
            "##,
    );
    run_test_error("Integer(98, 15)");
    run_test("Integer(2.0 ** 100)");
    // srand echoes the previous seed exactly (Bignum included) and
    // coerces via #to_int.
    run_test(
        r##"
            srand(2 ** 79 + 3)
            prev = srand(1)
            o = Object.new
            def o.to_int = 5
            srand(o)
            [prev, srand]
            "##,
    );
    // system(exception: true): Errno::ENOENT for a missing command,
    // RuntimeError for a failing one.
    run_test_error(r##"system("monoruby_no_such_cmd_xyz", exception: true)"##);
    run_test_error(r##"system("false", exception: true)"##);
    // Backtick: nonexistent command raises Errno::ENOENT.
    run_test_error("`monoruby_no_such_cmd_xyz`");
}

#[test]
fn kernel_complex_protocol_edges() {
    run_test_with_prelude(
        r#"
            n1 = UnrealNum.new(1)
            n2 = UnrealNum.new(2)
            c = Complex(n1, n2)
            single = Complex(UnrealNum.new(9))
            [c.class.to_s, c.real, c.imaginary, single.value]
        "#,
        r#"
            class UnrealNum < Numeric
                attr_reader :value
                def initialize(v) = @value = v
                def real? = false
                def *(o) = UnrealNum.new(@value * 10)
                def +(o) = (o.is_a?(UnrealNum) ? @value + o.value : @value)
                def coerce(o) = [UnrealNum.new(o), self]
            end
        "#,
    );
    run_test("c = Complex(1, 2); Complex(c).equal?(c)");
    run_test(r##"[Complex("a", "b", exception: false), Complex("a", 0, exception: false)]"##);
}

#[test]
fn kernel_loop_open_eval_edges() {
    // loop: enumerator form yields no args; StopIteration#result is
    // loop's value.
    run_test(
        r##"
            e = loop
            cnt = 0
            got = nil
            e.each { |*args| got = args; cnt += 1; break if cnt >= 3 }
            enum = Enumerator.new { |y| y << 1; y << 2; :stopped }
            res = loop { enum.next }
            [e.class.to_s, got, cnt, res]
            "##,
    );
    // open: positional-arity check and the #to_open protocol.
    run_test_error(r##"open("/dev/null", "r", 0o666, {flags: 0})"##);
    run_test(
        r##"
            obj = Object.new
            def obj.to_open(*a, **kw) = [a, kw]
            got = nil
            r = open(obj, 1, 2, x: "y") { |v| got = v; :blk }
            [r, got]
            "##,
    );
    // Kernel.eval evaluates with the receiver as self.
    run_test(r##"Kernel.eval("self").to_s"##);
    // eval SyntaxError messages embed file:line.
    run_test_once(
        r##"
            begin
              eval("if true", nil, "speccing.rb", 88)
            rescue SyntaxError => e
              e.message =~ /speccing\.rb:88:/ ? true : false
            end
            "##,
    );
    // singleton_methods stops at the first ordinary class (a module
    // prepended to Module must not leak in).
    run_test_once(
        r##"
            mod_p = Module.new { def mspec_test_prepended_probe; end }
            ::Module.prepend(mod_p)
            m = Module.new { extend self }
            m.singleton_methods
            "##,
    );
}

#[test]
fn kernel_load_wrap() {
    // load(path, true): the file runs inside a fresh anonymous
    // module — constants and top-level defs land there, self is a
    // copy of main extended with it — and nothing leaks to Object
    // or to the calling main.
    run_test(
        r##"
            $probe = []
            path = "/tmp/mrb_load_wrap_t1_#{Process.pid}.rb"
            File.write(path, <<~'RUBY')
              class LoadWrapSpecClass
                $probe << String
              end
              LOAD_WRAP_TEST_CONST = 7
              def load_wrap_test_meth = :meth
              $probe << method(:load_wrap_test_meth).owner
              $probe << self
              $probe << load_wrap_test_meth
            RUBY
            r = load path, true
            wrap_mod = $probe[1]
            top = $probe[2]
            res = [
              r,
              $probe[0] == String,
              wrap_mod.instance_of?(Module), wrap_mod.name,
              Object.const_defined?(:LOAD_WRAP_TEST_CONST),
              Object.const_defined?(:LoadWrapSpecClass),
              wrap_mod.const_defined?(:LOAD_WRAP_TEST_CONST),
              top.to_s, top.equal?(self), top.instance_of?(Object),
              top.method(:to_s).owner == top.singleton_class,
              top.singleton_class.ancestors[1] == wrap_mod,
              $probe[3],
              (begin; send(:load_wrap_test_meth); :polluted; rescue NameError; :clean; end),
            ]
            File.delete(path)
            res
            "##,
    );
    // load(path, mod): the supplied module is the wrap scope; defs
    // become private instance methods on it. A truthy non-Module
    // (String, or a Class — not a T_MODULE) wraps in a fresh
    // anonymous module instead.
    run_test(
        r##"
            $probe = []
            path = "/tmp/mrb_load_wrap_t2_#{Process.pid}.rb"
            File.write(path, <<~'RUBY')
              LOAD_WRAP_TEST_CONST = 7
              def load_wrap_test_meth = :meth
              $probe << method(:load_wrap_test_meth).owner
            RUBY
            mod = Module.new
            load path, mod
            res = [
              $probe[0] == mod,
              mod.const_defined?(:LOAD_WRAP_TEST_CONST),
              mod::LOAD_WRAP_TEST_CONST,
              mod.private_instance_methods.include?(:load_wrap_test_meth),
              Object.new.extend(mod).send(:load_wrap_test_meth),
            ]
            $probe = []
            load path, "truthy"
            res << ($probe[0].instance_of?(Module) && $probe[0].name.nil?)
            $probe = []
            load path, Comparable
            res << ($probe[0] == Comparable)
            $probe = []
            load path, Object
            res << ($probe[0].instance_of?(Module) && $probe[0] != Object)
            File.delete(path)
            res
            "##,
    );
}

#[test]
fn kernel_clone_singleton_class() {
    // clone gives the copy its *own* singleton class carrying the
    // original's singleton methods and extended modules — later
    // singleton defs / extends on either side don't bleed across.
    run_test(
        r##"
            o = Object.new
            def o.foo = 1
            m = Module.new { def bar = 2 }
            o.extend(m)
            c = o.clone
            def c.baz = 3
            n = Module.new { def qux = 4 }
            c.extend(n)
            [
              c.foo, c.bar, c.baz, c.qux,
              o.respond_to?(:baz), o.respond_to?(:qux),
              c.method(:foo).owner == c.singleton_class,
              o.singleton_class.equal?(c.singleton_class),
              c.singleton_class.ancestors.include?(m),
              o.singleton_class.ancestors.include?(n),
            ]
            "##,
    );
    // dup, by contrast, drops the singleton class entirely.
    run_test(
        r##"
            o = Object.new
            def o.foo = 1
            d = o.dup
            [d.respond_to?(:foo), d.class == Object]
            "##,
    );
    // main's to_s/inspect are singleton methods (owner is the
    // singleton class), and survive cloning main.
    run_test(
        r##"
            c = self.clone
            [
              to_s, inspect,
              method(:to_s).owner == singleton_class,
              method(:inspect).owner == singleton_class,
              c.to_s, c.method(:to_s).owner == c.singleton_class,
              c.equal?(self),
            ]
            "##,
    );
}

#[test]
fn kernel_srand_fn() {
    // srand returns the previous seed and seeds the global PRNG.
    // We can't compare PRNG output against CRuby's, so just assert
    // return type and stability of a seed round-trip.
    run_test(
        r#"
              old = srand(42)
              old.is_a?(Integer) && srand(old).is_a?(Integer)
            "#,
    );
}

#[test]
fn kernel_test_fn() {
    run_tests(&[
        // `test(?e, path)` - exist?
        r#"test(?e, "/etc/hosts") == true"#,
        // `test(?f, path)` - regular file
        r#"test(?f, "/etc/hosts") == true"#,
        // `test(?d, path)` - directory
        r#"test(?d, "/etc") == true"#,
        // integer form accepted too
        r#"test(?e.ord, "/etc/hosts") == true"#,
    ]);
}

#[test]
fn kernel_putc_fn() {
    // `putc` returns the argument unchanged. Writes to stdout as a
    // side effect -- the test framework captures that.
    run_tests(&[r#"putc(65)"#, r#"putc("Z")"#]);
}

// --- tests for ARGF stub added in PR #328 ---
//
// Monoruby's ARGF is a compatibility stub (plain `ARGFClass`) whose
// internals are not identical to CRuby's C-level ARGF, so we don't
// try to compare against CRuby's output here -- instead each test
// raises if the assertion fails, which surfaces as a panic in the
// Rust test harness.

#[test]
fn argf_read_honors_length_and_eof() {
    // The tagged ruby/spec hangs: ARGF#read used to ignore its length
    // argument and read to EOF (unbounded on /dev/zero), and after the
    // ARGV files were consumed, iteration fell back to $stdin (so
    // `read` + `readlines` blocked forever). `ARGF.class.new(*argv)`
    // gives us a fresh, ARGV-independent instance; results verified
    // against CRuby (which supports the same construction).
    run_test_once(
        r#"
            a = ARGF.class.new('/dev/zero')
            [a.read(100) == "\0" * 100, a.read(3).bytesize]
            "#,
    );
    run_test_once(
        r#"
            require 'tmpdir'
            f1 = File.join(Dir.tmpdir, "argf_r1_#{Process.pid}.txt")
            f2 = File.join(Dir.tmpdir, "argf_r2_#{Process.pid}.txt")
            File.write(f1, "AAAA"); File.write(f2, "BBBB")
            begin
              r = []
              a = ARGF.class.new(f1, f2)
              r << a.read(6)           # spans the file boundary
              r << a.read(5)           # bounded by remaining input
              r << a.read(1)           # exhausted -> nil
              r << a.read              # exhausted, no length -> nil
              b = ARGF.class.new(f1, f2)
              r << b.read              # whole concatenation
              r << b.readlines         # exhausted -> [] (used to hang on stdin)
              c = ARGF.class.new(f1)
              buf = +"zz"
              r << [c.read(3, buf), buf]
              r << (ARGF.class.new(f1).read(0))
              r << (begin; ARGF.class.new(f1).read(-1); rescue ArgumentError => e; e.message; end)
              r
            ensure
              File.unlink(f1, f2) rescue nil
            end
            "#,
    );
}

#[test]
fn argv_argf_specials() {
    // `$*` and `$<` read through Globals-backed hooks and are
    // read-only; a singleton `gets` on ARGF intercepts `Kernel#gets`
    // (called twice to also hit the class-version-memoised probe).
    run_test_once(
        r#"
            r = []
            r << $*
            r << $*.equal?(ARGV)
            r << defined?($<)
            r << $<.to_s
            r << $<.equal?(ARGF)
            r << (begin; $* = []; rescue NameError => e; e.message; end)
            r << (begin; $< = nil; rescue NameError => e; e.message; end)
            def ARGF.gets; "stubbed"; end
            r << gets
            r << gets
            r
            "#,
    );
}

#[test]
fn kernel_gets_argv_files() {
    // Real (un-stubbed) `Kernel#gets`: file names pushed onto ARGV
    // are shifted off and read in order, `$.` advances, and end of
    // input reads as nil. Keeps `gets` off stdin, so it cannot hang.
    run_test_once(
        r#"
            require 'tmpdir'
            f = File.join(Dir.tmpdir, "kgets_#{Process.pid}.txt")
            File.write(f, "a\nb\n")
            begin
              ARGV << f
              r = []
              r << gets
              r << $.
              r << gets
              r << gets
              r << $.
              r << ARGV
              r
            ensure
              File.unlink(f) rescue nil
            end
            "#,
    );
}

#[test]
fn argf_basic_shape() {
    run_test_no_result_check(
        r#"
              raise "ARGF should include Enumerable" unless ARGF.is_a?(Enumerable)
              raise "ARGF.class should be a Class"   unless ARGF.class.is_a?(Class)
              raise "ARGF.filename should be '-'"    unless ARGF.filename == '-'
              raise "ARGF.argv should be an Array"   unless ARGF.argv.is_a?(Array)
              # mspec's `argf` helper constructs via ARGF.class.new(*argv)
              dup = ARGF.class.new('a.txt', 'b.txt')
              raise "new(*argv) argv wrong"          unless dup.argv == ['a.txt', 'b.txt']
              # `filename` opens the file it names (`argf_next_argv`).
              raise "new(f).filename wrong"          unless ARGF.class.new('Cargo.toml').filename == 'Cargo.toml'
              begin; ARGF.class.new('no_such.txt').filename; raise "opened"; rescue Errno::ENOENT; end
              :ok
            "#,
    );
}

#[test]
fn argf_enumerable_aliases() {
    run_test_no_result_check(
        r#"
              %i[path file each_line eof eof? readlines read to_a].each do |m|
                raise "ARGF missing ##{m}" unless ARGF.respond_to?(m)
              end
              # Removed in Ruby 3.0.
              raise "ARGF has #lines" if ARGF.respond_to?(:lines)
              :ok
            "#,
    );
}

// --- tests for FatalError class added in PR #328 ---

#[test]
fn fatal_error_class_shape() {
    // The class of monoruby's internal error is named FatalError and
    // sits directly under Exception (so a bare `rescue` /
    // `rescue StandardError` cannot see it). No constant names it, as
    // none names CRuby's `fatal` (#3283); it is found as an object.
    run_test_no_result_check(
        r#"
              raise "a constant FatalError"                   if defined?(FatalError)
              found = ObjectSpace.each_object(Class).select { |c| c.name == "FatalError" }
              raise "not one FatalError class"                unless found.size == 1
              raise "FatalError must inherit Exception"       unless found[0].superclass == Exception
              :ok
            "#,
    );
}

#[test]
fn kernel_eql_and_loop() {
    run_tests(&[
        "1.eql?(1)",
        "1.eql?(1.0)",
        ":foo.eql?(:foo)",
        ":foo.eql?(:bar)",
        r#"
            x = 0
            loop do
              x += 1
              raise StopIteration if x == 5
            end
            x
            "#,
    ]);
}

#[test]
fn kernel_caller() {
    run_test(
        r#"
            def foo
              caller
            end
            foo.is_a?(Array)
            "#,
    );
}

#[test]
fn kernel_proc_lambda() {
    run_tests(&[
        "proc { 1 }.call",
        "lambda { 1 }.call",
        "proc { |x| x }.call(42)",
        "lambda { |x| x }.call(42)",
    ]);
}

/// eval lexes a non-UTF-8 source in the string's own encoding
/// (via an injected magic comment), with line numbers unchanged.
#[test]
fn eval_non_utf8_source() {
    run_tests(&[
        // Windows-31J source parses; the literal carries the encoding
        // (note: a 'shift_jis'-tagged source is upgraded to
        // Windows-31J by CRuby's parser — that alias rule is a
        // separate, pre-existing nuance, so pin the canonical name)
        r##"
            src = "'\x87]'".dup.force_encoding('Windows-31J')
            [eval(src).encoding.to_s, eval(src).bytesize]
            "##,
        // BINARY source with a high byte
        r##"
            s = eval("'\xE3'".b)
            [s.encoding.to_s, s.bytes]
            "##,
        // line numbers are unshifted by the injection
        r##"
            src = "__LINE__".dup.force_encoding('Windows-31J')
            [eval(src), eval("\n__LINE__".dup.force_encoding('Windows-31J')), eval("__LINE__", nil, "f", 7)]
            "##,
        // an explicit magic comment in the eval string wins untouched
        r##"
            eval("# encoding: us-ascii\n'x'.encoding.to_s")
            "##,
        // binding.eval takes the same path
        r##"
            binding.eval("'\xE3'".b).encoding.to_s
            "##,
    ]);
}

/// A symbol literal in a non-UTF-8 eval source keeps the source's
/// bytes, tagged with its encoding, in every position a static
/// symbol can take (#1850).
#[test]
fn eval_non_utf8_symbol() {
    run_tests(&[
        r##"
            s = eval(":\x87]".dup.force_encoding('Windows-31J'))
            [s.encoding.to_s, s.to_s.bytes, s == eval(":\x87]".dup.force_encoding('Windows-31J'))]
            "##,
        r##"
            h = eval("{\x87]: 1}".dup.force_encoding('Windows-31J'))
            k = h.keys[0]
            [k.encoding.to_s, k.to_s.bytes, h.inspect.bytes]
            "##,
        // a constant array / hash of literals
        r##"
            a = eval("[:\x87], :a]".dup.force_encoding('Windows-31J'))
            h = eval("{\x87]: :\x87], b: 2}".dup.force_encoding('Windows-31J'))
            [a.map { [_1.encoding.to_s, _1.to_s.bytes] }, h.to_a.flatten.map(&:to_s).map(&:bytes)]
            "##,
        // keyword arguments
        r##"
            def kw_1850(**k) = k
            k = eval("kw_1850(\x87]: 1, a: 2)".dup.force_encoding('Windows-31J'))
            [k.keys.map { [_1.encoding.to_s, _1.to_s.bytes] }, k.values]
            "##,
        // a hash pattern
        r##"
            eval("case {\x87]: 5}\nin {\x87]: v} then v\nend".dup.force_encoding('Windows-31J'))
            "##,
        // a method returning a constant symbol
        r##"
            eval("def ret_1850 = :\x87]".dup.force_encoding('Windows-31J'))
            r = ret_1850
            [r.encoding.to_s, r.to_s.bytes]
            "##,
        // BINARY source
        r##"
            s = eval(":\xE3".b)
            [s.encoding.to_s, s.to_s.bytes]
            "##,
        // a UTF-8-valid non-ASCII name in a Windows-31J source
        r##"
            s = eval(":\x83A".dup.force_encoding('Windows-31J'))
            [s.encoding.to_s, s.to_s.bytes]
            "##,
        // undef of such a name
        r##"
            class C1850; end
            C1850.define_method(eval(":\x87]".dup.force_encoding('Windows-31J'))) { 1 }
            C1850.define_method(:keep) { 2 }
            eval("class C1850; undef \x87]; end".dup.force_encoding('Windows-31J'))
            C1850.instance_methods(false)
            "##,
        // an empty keyword name
        r##"
            def kw2_1850(**k) = k
            kw2_1850("": 1).keys
            "##,
        // a US-ASCII source: a non-ASCII symbol or string is
        // ASCII-8BIT, a plain one US-ASCII
        r##"
            src = ":\"\\xff\"".encode('US-ASCII')
            [eval(src).encoding.to_s, eval(":abc".encode('US-ASCII')).encoding.to_s,
             eval("'abc'".encode('US-ASCII')).encoding.to_s,
             eval("\"\\xff\"".encode('US-ASCII')).encoding.to_s]
            "##,
        // ruby/spec core/hash/inspect_spec.rb: the inspect of such a
        // hash evals back to it under that default_external
        r##"
            o = Encoding.default_external
            Encoding.default_external = Encoding::Windows_31J
            src = "{\x87]: 1}".dup.force_encoding('sjis')
            r = [eval(src).inspect == src, eval(src).inspect.encoding.to_s]
            Encoding.default_external = o
            r
            "##,
    ]);
}

/// `#inspect` under a non-UTF-8 multibyte result encoding copies a
/// String's or Symbol's printable multibyte characters as they are
/// when the object is of that very encoding (#1850).
#[test]
fn inspect_in_native_multibyte_result_encoding() {
    run_tests(&[
        r##"
            o = Encoding.default_external
            Encoding.default_external = Encoding::Windows_31J
            j = ->(s) { s.dup.force_encoding('Windows-31J') }
            syms = ["\x87]", "\x87] x", "\x87]?", "@\x87]", "\x87]=", "A\x87]", "\xB1",
                    "\x87]\x87", "#\x87]"].map { j[_1].to_sym rescue j[_1] }
            r = syms.map do |s|
              [s.inspect.bytes, s.inspect.encoding.to_s,
               ({s => 1}.inspect.bytes rescue $!.class), [s].inspect.bytes]
            end
            r << [j["\x87] x\t\xB1\x87"].inspect.bytes, j["\x87]"].inspect.encoding.to_s]
            # another encoding is escaped as before
            r << ["\xA4\xA2".dup.force_encoding('EUC-JP').inspect.bytes, :a.inspect.encoding.to_s]
            Encoding.default_external = o
            r
            "##,
        r##"
            o = Encoding.default_external
            Encoding.default_external = Encoding::EUC_JP
            e = "\xA4\xA2".dup.force_encoding('EUC-JP')
            r = [e.inspect.bytes, e.to_sym.inspect.bytes, {e.to_sym => e}.inspect.bytes,
                 [e, e.to_sym].inspect.bytes, {e => 1}.inspect.bytes]
            Encoding.default_external = o
            r
            "##,
    ]);
}

/// Under a single-byte result encoding with a printable table of its
/// own, `#inspect` copies the high bytes that encoding prints and
/// escapes the rest — 0x85 (NEXT LINE) included, though a symbol
/// name keeps it bare (#1874).
#[test]
fn inspect_in_single_byte_result_encoding() {
    run_tests(&[
        r##"
            o = Encoding.default_external
            Encoding.default_external = Encoding::ISO_8859_1
            s = "caf\xE9".dup.force_encoding('ISO-8859-1')
            c = "a\x80".dup.force_encoding('ISO-8859-1')
            r = [s.inspect.bytes, s.to_sym.inspect.bytes, {s.to_sym => 1}.inspect.bytes,
                 [s, s.to_sym].inspect.bytes, c.inspect.bytes, c.to_sym.inspect.bytes,
                 {c.to_sym => 1}.inspect.bytes, s.inspect.encoding.to_s]
            Encoding.default_external = o
            r
            "##,
        r##"
            o = Encoding.default_external
            # (Not Windows-1252: Onigmo's table, which CRuby's inspect
            # reads, makes its printable 0x80..0x9F characters control
            # characters; naraku's corrects it.)
            r = %w[KOI8-R Windows-1256 TIS-620 IBM437].map do |e|
              Encoding.default_external = Encoding.find(e)
              (0x80..0xff).select { |b| b.chr.force_encoding(e).inspect.bytesize == 3 }
            end
            Encoding.default_external = Encoding::KOI8_R
            k = "a\x85".dup.force_encoding('KOI8-R')
            r << [k.inspect.bytes, k.to_sym.inspect.bytes]
            Encoding.default_external = o
            r
            "##,
    ]);
}

/// Identifiers of a non-UTF-8 source are interned under the source
/// encoding, valid UTF-8 or not, in every position a name takes
/// (#1873).
#[test]
fn eval_non_utf8_identifiers() {
    run_tests(&[
        // ruby/spec core/kernel/eval_spec.rb: a BINARY source
        r##"
            Object.send(:remove_const, :EvalSpecs1873) if defined?(EvalSpecs1873)
            code = "class EvalSpecs1873\n  V\xCF\x80x = 'frozen'\n  def m\xCF\x80; 1; end\n  @\xCF\x80 = 1\nend\n".b
            eval(code)
            [EvalSpecs1873.constants(false), EvalSpecs1873.instance_methods(false),
             EvalSpecs1873.instance_variables].flatten.map { [_1.encoding.to_s, _1.to_s.bytes] }
            "##,
        // (in a method, so that `local_variables` sees only the eval's)
        r##"
            def run_1873(code) = eval(code)
            code = "def m1873\x87]; 1; end; x\x87] = 2; [:m1873\x87], local_variables, m1873\x87]]".dup.force_encoding('Windows-31J')
            run_1873(code).flatten.map { _1.is_a?(Symbol) ? [_1.encoding.to_s, _1.to_s.bytes] : _1 }
            "##,
        // parameters, attributes, setters, op-assigns, class
        // variables, globals, singleton methods, keyword calls
        r##"
            src = <<~'R'
              class K1873\x87]
                attr_accessor :a\x87]
                def k\x87](y\x87] = 3, *r\x87], x\x87]:, &b\x87]) = [x\x87], y\x87]]
                def self.c\x87] = 7
                @@v\x87] = 1
                def cv = @@v\x87]
                def call_kw = k\x87](x\x87]: 5)
                def setter; self.a\x87] = 9; self.a\x87] += 1; a\x87]; end
              end
              $g1873\x87] = 4
              o = K1873\x87].new
              r = [o.call_kw, K1873\x87].c\x87], o.cv, o.setter, $g1873\x87]]
              r << K1873\x87].instance_method(:k\x87]).parameters.flatten
              r << K1873\x87].instance_methods(false).sort
              r << [1].map { |e\x87]| binding.local_variables }.flatten
              r << (def z1873\x87]; end)
              r << K1873\x87].class_variables
              r << global_variables.select { _1.to_s.start_with?("$g1873") }
              begin; u\x87]; rescue NameError => e; r << e.name; end
              r
            R
            src = src.gsub('\x87]', "\x87]".b).force_encoding('Windows-31J')
            def run2_1873(code) = eval(code)
            run2_1873(src).map do |x|
              Array(x).map { _1.is_a?(Symbol) ? [_1.encoding.to_s, _1.to_s.bytes] : _1 }
            end
            "##,
    ]);
}

/// The seeded global PRNG draws exactly like CRuby for every
/// Kernel#rand shape (integer / Bignum / ranges / floats).
#[test]
fn kernel_rand_exact_streams() {
    run_tests(&[
        "srand(42); [rand, rand(100), rand(2**80), rand(5..10), rand(5...10)]",
        "srand(42); [rand(1.0..2.0), rand(1.0...2.0), rand(0), rand(-7)]",
        "srand(2**100 + 7); [rand(1000), rand]",
        "srand(9); r1 = srand(11); [r1, rand(50)]",
        "srand(3); Random.rand(50)",
        "srand(3); Random.bytes(5).bytes",
        "srand(3); Random.rand(2.5)",
        // two-word (u64) limited draw
        "srand(5); [rand(2**40), rand((2**35)..(2**36))]",
        // generic endpoints: the span comes from end - start and the
        // result round-trips through the endpoint's own #+
        "srand(8); r = rand(Time.at(100)..Time.at(200)); [r.class.to_s, (100..200).include?(r.to_i)]",
        // float-span generic endpoints
        r##"
            srand(8)
            c = Class.new do
              attr_reader :v
              def initialize(v) = @v = v
              def -(o) = @v - o.v
              def +(f) = @v + f
              def <=>(o) = @v <=> o.v
            end
            [rand(c.new(1.0)..c.new(2.0)).class.to_s]
            "##,
        // empty ranges give nil; float/zero shapes
        "[rand(5..1), rand(2.0..1.0), rand(3.0...3.0), rand(2.0..2.0)]",
        "srand(2); [rand(0), rand(-7.9.to_i), rand(1..1)]",
    ]);
    // the entropy-seeded path (srand with no argument) — value is
    // nondeterministic, so only exercise it
    run_test_no_result_check("srand; [rand, rand(10)].class");
    run_test_no_result_check("Random.srand; Random.rand(10).class");
}

/// A re-raised Errno exception keeps its binary raw message.
#[test]
fn reraise_binary_errno_message() {
    run_test(
        r##"
            begin
              begin
                File.stat("/missing\xE3E4".b)
              rescue SystemCallError => e
                raise e
              end
            rescue SystemCallError => e2
              [e2.message.encoding.to_s, e2.message.include?("/missing\xE3E4".b)]
            end
            "##,
    );
}

#[test]
fn kernel_raise_argument_matrix() {
    // The shared rb_make_exception surface: String-with-extra-arg
    // TypeError, custom backtraces (Array / single String / nil /
    // invalid), message override through #exception, duck-typed
    // #exception results, and StopIteration.
    run_test_once(
        r##"
            def t; yield; rescue Exception => e; [e.class.to_s, e.message[0, 60]]; end
            r = []
            r << t { raise "s1", "s2" }
            r << (begin; raise RuntimeError, "m", ["a.rb:1"]; rescue => e; e.backtrace; end)
            r << (begin; raise RuntimeError, "m", "single.rb:2"; rescue => e; e.backtrace; end)
            r << (begin; raise RuntimeError, "m", nil; rescue => e; e.backtrace.class.to_s; end)
            r << t { raise RuntimeError, "m", [123] }[0]
            e0 = RuntimeError.new("orig")
            r << (begin; raise e0, "newmsg", ["b.rb:2"]; rescue => e; [e.message, e.backtrace, e.equal?(e0)]; end)
            o = Object.new
            def o.exception(*a); StandardError.new(a.inspect); end
            r << t { raise o, "foo" }
            b = Object.new
            def b.exception(*a); "notex"; end
            r << t { raise b }
            r << t { raise 123 }
            r << t { raise StopIteration }[0]
            r << t { raise StopIteration, "m" }
            r
            "##,
    );
}

#[test]
fn kernel_raise_cause_matrix() {
    run_test_once(
        r##"
            def t; yield; rescue Exception => e; [e.class.to_s, (e.cause && e.cause.class.to_s)]; end
            r = []
            r << t { raise "a", cause: TypeError.new("c") }
            r << t { begin; raise "x"; rescue; raise "y", cause: nil; end }
            r << t { raise "a", cause: 123 }[0]
            e1 = RuntimeError.new("s")
            r << t { raise e1, cause: e1 }
            a = RuntimeError.new("a"); b = RuntimeError.new("b")
            r << (begin; begin; raise a, cause: b; rescue; end; begin; raise b, cause: a; rescue => e; e.class.to_s; end; end)
            r
            "##,
    );
}

#[test]
fn kernel_raise_class() {
    run_test_error("raise ArgumentError");
    run_test_error(r#"raise TypeError, "custom""#);
}

/// `raise(cause:)` with no positional args ⇒ ArgumentError,
/// `raise(obj)` where `obj.exception` returns an Exception ⇒
/// raise that, and `obj.exception` returning a non-Exception ⇒
/// `TypeError "exception object expected"`.
#[test]
fn kernel_raise_cause_and_duck() {
    run_test(
        r##"
            results = []
            # cause: only ⇒ ArgumentError "only cause is given with no arguments"
            begin
              raise(cause: nil)
            rescue ArgumentError => e
              results << [e.class.name, e.message]
            end
            # obj.exception(msg) returning an Exception
            obj = Object.new
            def obj.exception(msg); StandardError.new(msg); end
            begin
              raise obj, "hi"
            rescue => e
              results << [e.class.name, e.message]
            end
            # obj.exception returning non-Exception ⇒ TypeError "exception object expected"
            bad = Object.new
            def bad.exception; Array; end
            begin
              raise bad
            rescue TypeError => e
              results << [e.class.name, e.message]
            end
            # Plain object with no #exception ⇒ TypeError "exception class/object expected"
            begin
              raise 42
            rescue TypeError => e
              results << [e.class.name, e.message]
            end
            results
            "##,
    );
    // `fail` aliases `raise` — the cause-only path applies too.
    run_test_error(r#"fail(cause: nil)"#);
    // Bare `raise` with no current exception ⇒ RuntimeError
    // (the `$!`-reraise fallthrough).
    run_test_error(r#"raise"#);
}

#[test]
fn kernel_format_error() {
    run_test_error("sprintf()");
}

// --- tests for Kernel#catch / Kernel#throw added in PR #440 ---

#[test]
fn kernel_catch() {
    run_tests(&[
        // Matching tag → catch returns the throw value.
        "catch(:done) { throw :done, 42 }",
        // No throw → catch returns the block's value.
        "catch(:done) { 99 }",
        // throw with no value defaults to nil.
        "catch(:done) { throw :done }.inspect",
        // The block receives the tag as its argument.
        "catch(:t) { |x| x }",
        // catch with no argument allocates a fresh Object as the tag and
        // yields it; throwing that exact object lets catch return the value.
        "catch { |t| throw t, :ok }",
    ]);
}

#[test]
fn kernel_throw_across_method() {
    // throw unwinds across method boundaries up to the matching catch.
    run_test(
        r#"
            def emit(tag); throw tag, :from_emit; end
            catch(:x) { emit(:x) }
            "#,
    );
}

#[test]
fn kernel_catch_2() {
    run_tests(&[
        // `ensure` runs on the throw path; `rescue` does NOT intercept it.
        r#"
            log = []
            result = catch(:done) do
              begin
                throw :done, 42
              rescue => e
                log << "rescued: #{e.class}"
              ensure
                log << "ensure"
              end
            end
            [result, log]
            "#,
        // Inner catch's tag does not match → the throw skips it and is
        // intercepted by the outer catch.
        r#"
            catch(:outer) do
              catch(:inner) do
                throw :outer, "to_outer"
              end
              "inner_returned"
            end
            "#,
        // Same symbolic tag at both levels → the innermost matching catch
        // wins; the outer catch then completes normally with the value of
        // the expression that follows it.
        r#"
            catch(:t) do
              catch(:t) { throw :t, "innermost" }
              "outer_after_inner"
            end
            "#,
    ]);
}

#[test]
fn kernel_uncaught_throw() {
    // Throwing a tag with no matching catch raises an error.
    run_test_error("throw :nope");
}

#[test]
fn kernel_inspect_ivars_and_hook() {
    // Comma-separated ivars; the `instance_variables_to_inspect`
    // hook selects (Array) / shows-all (nil); addresses normalized.
    // Classic `def...end` only (the ruruby parser used by `bin/test`
    // has no endless-method support).
    run_test(
        r#"
            o = Object.new
            o.instance_eval { @host="h"; @user="u"; @password="p" }
            a = o.inspect.sub(/0x[0-9a-f]+/, '0xX')
            o2 = Object.new
            o2.instance_eval { @host="h"; @user="u"; @password="p" }
            o2.singleton_class.class_eval do
              def instance_variables_to_inspect; [:@host, :@user, :@nope]; end
              private :instance_variables_to_inspect
            end
            b = o2.inspect.sub(/0x[0-9a-f]+/, '0xX')
            o3 = Object.new
            o3.instance_eval { @a=1 }
            o3.singleton_class.class_eval do
              def instance_variables_to_inspect; []; end
              private :instance_variables_to_inspect
            end
            c = o3.inspect.sub(/0x[0-9a-f]+/, '0xX')
            o4 = Object.new
            o4.instance_eval { @x=1; @y=2 }
            o4.singleton_class.class_eval do
              def instance_variables_to_inspect; nil; end
              private :instance_variables_to_inspect
            end
            d = o4.inspect.sub(/0x[0-9a-f]+/, '0xX')
            [a, b, c, d]
            "#,
    );
}

/// The hook is a private method of `Kernel` that `inspect` asks through
/// `rb_check_funcall`: the object's own `respond_to?` can refuse it, and
/// `method_missing` is asked only where the method is undefined (#3016).
#[test]
fn kernel_inspect_hook_protocol() {
    run_test_with_prelude(
        r##"
        HOOKS.product(ASKED).map do |hook, asked|
          $log = []
          o = Class.new(Base) { class_eval(&hook); class_eval(&asked) }.new
          shown = begin
            o.inspect[/ .*/]
          rescue ArgumentError, NameError => e
            e.class
          end
          [shown, $log]
        end + [
          Object.new.send(:instance_variables_to_inspect),
          Kernel.private_method_defined?(:instance_variables_to_inspect),
          (Base.new.instance_variables_to_inspect rescue $!.class),
        ]
        "##,
        r##"
        class Base
          def initialize; @a = 1; @b = 2; end
        end
        HOOKS = [
          proc { },
          proc { private def instance_variables_to_inspect = [:@a] },
          proc { protected def instance_variables_to_inspect = [:@a] },
          proc { def instance_variables_to_inspect = [:@a] },
          proc { private def instance_variables_to_inspect = super },
          proc { private def instance_variables_to_inspect(x) = [:@a] },
          proc { private def instance_variables_to_inspect = no_such_name },
          proc { undef_method :instance_variables_to_inspect },
        ]
        ASKED = [
          proc { },
          proc { def respond_to?(name, all = false) = ($log << [name, all]; false) },
          proc { def respond_to?(name, all = false) = ($log << [name, all]; true) },
          proc { def respond_to?(a, b, c) = true },
          proc { def respond_to_missing?(name, all) = ($log << [name, all]; true) },
          proc do
            def respond_to_missing?(name, all) = ($log << [name, all]; true)
            def method_missing(name, *) = ($log << name; [:@b])
          end,
          proc do
            def respond_to_missing?(name, all) = ($log << [name, all]; false)
            def method_missing(name, *) = ($log << name; [:@b])
          end,
          proc { def method_missing(name, *) = ($log << name; super) },
        ]
        "##,
    );
}

#[test]
fn kernel_inspect_hook_type_error() {
    run_test_error(
        r#"
            o = Object.new
            o.instance_eval { @a=1 }
            o.singleton_class.class_eval do
              def instance_variables_to_inspect; {}; end
              private :instance_variables_to_inspect
            end
            o.inspect
            "#,
    );
}

#[test]
fn objectspace_define_finalizer() {
    // Returns `[0, callable]`; `[0]` is comparable across runtimes.
    run_test(r#"ObjectSpace.define_finalizer(Object.new, ->(id){ id })[0]"#);
    run_test(r#"ObjectSpace.define_finalizer(Object.new){ |id| id }[0]"#);
    // A bound method is an acceptable callable.
    run_test(
        r#"
            h = Object.new
            def h.finalize(id); end
            ObjectSpace.define_finalizer(Object.new, h.method(:finalize))[0]
            "#,
    );
    // undefine_finalizer returns its argument.
    run_test(r#"o = Object.new; ObjectSpace.undefine_finalizer(o).equal?(o)"#);
}

#[test]
fn objectspace_define_finalizer_errors() {
    // callable must respond to #call
    run_test_error(r#"ObjectSpace.define_finalizer(Object.new, Object.new)"#);
    // finalizer cannot be attached to a non-reference (immediate)
    run_test_error(r#"ObjectSpace.define_finalizer(:sym){ 1 }"#);
    // undefine on a frozen object raises FrozenError
    run_test_error(r#"o = Object.new; o.freeze; ObjectSpace.undefine_finalizer(o)"#);
    // and so does define
    run_test_error(r#"ObjectSpace.define_finalizer(Object.new.freeze, proc { })"#);
    run_test_error(r#"ObjectSpace.define_finalizer("a".freeze) { }"#);
}

#[test]
fn kernel_local_variables() {
    // Method-wrapped so the test harness's own locals don't leak in.
    run_test(r#"def m; a = 1; b = 2; local_variables.sort; end; m"#);
    run_test(r#"def m(x, y); z = 3; local_variables.sort; end; m(1, 2)"#);
    run_test(r#"def m; local_variables; end; m"#);
    run_test(r#"def m; [1].each { |i| j = i * 2; return local_variables.sort }; end; m"#);
    // Anonymous / reserved parameter slots and the hidden `for`-loop
    // index must not appear.
    run_test(r#"def m(*args, **kw, &blk); local_variables.sort; end; m(1)"#);
    run_test(r#"def m; for a, *b in [[1, 2, 3]]; end; local_variables.sort; end; m"#);
    // `Binding#local_variables` shares the same filtering.
    run_test(r#"def m; a = 1; b = 2; binding.local_variables.sort; end; m"#);
    // The implicit `it` block parameter and numbered parameters
    // (`_1`..`_9`) are not reported as local variables...
    run_test(r#"def m; [1].map { it; local_variables }; end; m"#);
    run_test(r#"def m; [[1, 2]].map { _1 + _2; local_variables }; end; m"#);
    run_test(r#"def m; [1].map { it; binding.local_variables }; end; m"#);
    // ...but an explicit `it` local, or an explicit `|it|` block
    // parameter, still is.
    run_test(r#"def m; it = 5; local_variables; end; m"#);
    run_test(r#"def m; [1].map { |it| j = it; local_variables.sort }; end; m"#);
}

#[test]
fn kernel_at_exit() {
    // `at_exit` returns the registered Proc.
    run_test(r#"at_exit { }.is_a?(Proc)"#);
    run_test(r#"at_exit { }.lambda?"#);
    // `at_exit` without a block raises ArgumentError.
    run_test_error(r#"at_exit"#);
}

#[test]
fn dup_clone_copy_hooks() {
    // Default-hook classes copy correctly (the fast path that skips
    // the no-op `initialize_copy`/`dup`/`clone` dispatch).
    run_test(r#"s = +"abc"; t = s.dup; t << "d"; [s, t]"#);
    run_test(r#"["x".freeze.dup.frozen?, "x".freeze.clone.frozen?]"#);
    // A class with custom copy hooks still has them invoked.
    run_test(
        r#"class CH
                 attr_accessor :tag
                 def initialize_dup(o); super; @tag = :dup; end
                 def initialize_clone(o, **); super; @tag = :clone; end
               end
               c = CH.new
               [c.dup.tag, c.clone.tag]"#,
    );
    // A custom `initialize_copy` (reached via both dup and clone) runs.
    run_test(
        r#"class CC
                 attr_accessor :n
                 def initialize_copy(o); super; @n = (o.n || 0) + 1; end
               end
               c = CC.new; c.n = 10
               [c.dup.n, c.clone.n]"#,
    );
    // Array's builtin `initialize_copy` (alias of replace) keeps dup a
    // shallow, independent copy.
    run_test(r#"a = [1, 2, 3]; b = a.dup; b << 4; [a, b]"#);
}

#[test]
fn raise_keyword_separation_and_message_forms() {
    run_tests(&[
        // A Hash message constructs through the class, both as a
        // positional hash and as folded-back leftover keywords
        // (CRuby extracts only `cause:` from genuine keywords).
        r#"de = Class.new(StandardError) { attr_reader :data; def initialize(d); @data = d; end }
               begin; raise(de, {data: 42}); rescue Exception => e; [e.class.equal?(de), e.data]; end"#,
        r#"de = Class.new(StandardError) { attr_reader :data; def initialize(d); @data = d; end }
               begin; raise(de, data: 42); rescue Exception => e; [e.class.equal?(de), e.data]; end"#,
        // A positional `{cause: ...}` hash is a message argument —
        // and a String followed by a message is a TypeError.
        r#"begin; raise("message", {cause: RuntimeError.new}); rescue TypeError => e; e.message; end"#,
        // Only an exception class: zero-arg construction, message
        // defaults to the class name even when the subclass
        // initialize never calls super.
        r#"k = Class.new(Exception) { def initialize; end }
               begin; raise(k); rescue Exception => e; e.message == k.to_s; end"#,
        // Genuine `cause:` keyword still works, alone it is an
        // ArgumentError.
        r#"begin; raise("m", cause: RuntimeError.new("c")); rescue => e; [e.message, e.cause.message]; end"#,
        r#"begin; raise(cause: RuntimeError.new); rescue ArgumentError => e; e.message; end"#,
    ]);
}

#[test]
fn raise_reraise_backtrace_and_cause_cycle() {
    run_tests(&[
        // `set_backtrace(nil)` + re-raise captures a fresh
        // backtrace at the new raise site.
        r#"begin; raise "x"; rescue => e; end
               e.set_backtrace(nil)
               begin; raise e; rescue => r; end
               [r.equal?(e), r.backtrace.class.to_s, r.backtrace.empty?]"#,
        // Re-raising an exception that already sits in `$!`'s cause
        // chain must not chain implicitly (no cycle).
        r#"
            out = []
            e1 = nil
            begin
              begin
                raise "Error 1"
              rescue => e1
                begin
                  raise "Error 2"
                rescue => e2
                  out << e1.cause.nil? << (e2.cause == e1)
                  raise e1
                end
              end
            rescue => e
              out << e.equal?(e1) << e.cause.nil?
            end
            out"#,
    ]);
}

#[test]
fn backtrace_location_labels() {
    run_tests(&[
        // Block nesting depth in singleton and instance methods.
        r#"module BTL1
                 def self.m; 1.times { 1.times { return caller_locations(0)[0..0].map(&:label) } }; end
                 def inst; 1.times { 1.times { 1.times { return caller_locations(0)[0..0].map(&:label) } } }; end
               end
               [BTL1.m, Object.new.extend(BTL1).inst]"#,
        // Class / module / singleton-class body labels (and their
        // base_label passthrough).
        r#"module BTL2; L = caller_locations(0)[0]; end
               class BTL3; L = caller_locations(0)[0]; end
               class BTL4; class << self; L = caller_locations(0)[0]; end; end
               [BTL2::L.label, BTL2::L.base_label, BTL3::L.label, BTL4.singleton_class::L.label]"#,
        // base_label strips both the block prefix and the owner
        // qualifier.
        r#"module BTL5; def self.b; 1.times { return caller_locations(0) }; end; end
               l = BTL5.b[0]; [l.label, l.base_label]"#,
        // Proc#call frames are invisible; the enclosing method shows.
        r#"btl_l = -> { caller_locations(1, 1).map(&:label) }
               def btl_m(l) = l.call
               btl_m(btl_l)"#,
        // module_function: the label follows the dispatching owner.
        r#"module BTL6
                 module_function def f = caller_locations(0)[0].label
               end
               BTL6.f"#,
        // eval frames are transparent (label matches the caller).
        r#"this = caller_locations(0)[0].label
               [eval("caller_locations(0)[0].label") == this, binding.eval("caller_locations(0)[0].label") == this]"#,
    ]);
}

/// An exception's backtrace labels a `module_function` method by the
/// copy that ran (#1881): `M.f` called on the module, `M#f` from an
/// instance, blocks and builtin module functions (`Math.sqrt`) alike.
#[test]
fn backtrace_labels_module_function_copies() {
    run_test_once(
        r#"
            module BTMF
              module_function
              def f = raise("x")
              def g = [1].each { raise "y" }
              def w = BTMF2.k
            end
            module BTMF2; def self.k = raise("z"); end
            class BTMFC; include BTMF; def t = f; def u = g; end
            [-> { BTMF.f }, -> { BTMFC.new.t }, -> { BTMF.g }, -> { BTMFC.new.u }, -> { BTMF.w },
             -> { Math.sqrt(-1) }].map do |l|
              l.call
            rescue => e
              [e.backtrace[0].sub(/^.*:in /, ""), e.backtrace_locations.map(&:label).grep(/BTMF|Math/)]
            end
            "#,
    );
}

#[test]
fn backtrace_location_paths() {
    run_tests(&[
        // eval with a claimed filename: path is the claim,
        // absolute_path is nil.
        r#"l = eval("caller_locations(0)[0]", nil, "foo.rb"); [l.path, l.absolute_path]"#,
        // caller_locations accepts Range arguments (Array#[] edge
        // semantics: exactly-consumed start yields [], beyond nil).
        r#"def btlp_deep; caller_locations(0..0).size; end
               [btlp_deep, caller_locations(10_000, 5), caller_locations(10_000..10_002)]"#,
    ]);
}

#[test]
fn backtrace_location_files() {
    in_own_process(|| {
        // File-backed behaviors: `<top (required)>` labels, path kept
        // as given (symlinks unresolved) with a canonical
        // absolute_path that survives chdir/removal, and
        // require_relative resolving from the real directory after a
        // chdir.
        run_test_once(
            r##"
            require 'tmpdir'
            dir = Dir.mktmpdir
            r = []
            begin
              real = File.join(dir, "btl_real.rb")
              File.write(real, "BTL_TOP = caller_locations(0)[0]
BTL_BLK = 1.times { break caller_locations(0)[0].label }
")
              link = File.join(dir, "btl_link.rb")
              File.symlink(real, link)
              load link
              r << BTL_TOP.label << BTL_BLK
              r << (BTL_TOP.path == link) << (BTL_TOP.absolute_path == File.realpath(real))
              File.delete(link)
              r << (BTL_TOP.absolute_path == File.realpath(real))
              sub = File.join(dir, "sub"); Dir.mkdir(sub)
              File.write(File.join(sub, "btl_sib.rb"), "BTL_SIB = 1
")
              File.write(File.join(sub, "btl_chdir.rb"), "Dir.chdir('/')
require_relative 'btl_sib'
BTL_ABS = caller_locations(0)[0].absolute_path
")
              cwd = Dir.pwd
              load File.join(sub, "btl_chdir.rb")
              Dir.chdir(cwd)
              r << BTL_SIB << (BTL_ABS == File.realpath(File.join(sub, "btl_chdir.rb")))
            ensure
              require 'fileutils'
              FileUtils.remove_entry(dir)
            end
            r
            "##,
        );
    });
}

/// A polymorphic `is_a?` / `kind_of?` site whose admitted classes
/// answer differently: under the membership guard the answer becomes
/// a class test (`ClassInToBool`) instead of the builtin call, both
/// feeding a branch and used as a value; a post-warmup `include`
/// flips one class's answer through the class version — a fold the
/// salvage must not re-stamp (`crate::ancestry`). Single-run: the
/// `include`s persist across runs.
#[test]
fn polymorphic_is_a_non_uniform() {
    run_test_once(
        r#"
            module Tag; end
            class TA; end
            class TB < TA; end
            vals = [1, "s", [1], nil, :sym, TA.new, TB.new, 2.5]
            def br(x) = x.is_a?(String) ? 1 : 2
            def val(x) = x.kind_of?(Integer)
            def sub(x) = x.is_a?(TA) ? x.class.name : "no"
            def tag(x) = x.is_a?(Tag)
            def unless_br(x) = (x.is_a?(Array) || x.is_a?(Symbol)) ? 0 : 1
            res = []
            acc = 0
            400.times do |i|
              x = vals[i % 8]
              acc += br(x)
              acc += 10 if val(x)
              acc += 100 if tag(x)
              acc += unless_br(x)
              res << sub(x) if i < 8
            end
            res << acc
            class TA; include Tag; end
            String.include(Tag)
            res << vals.map { |v| tag(v) }
            res << vals.map { |v| br(v) } << vals.map { |v| val(v) }
            res
            "#,
    );
}

/// Same for `instance_of?`: the real class decides, so a subclass
/// answers `false` where `is_a?` answered `true`.
#[test]
fn polymorphic_instance_of_non_uniform() {
    run_test(
        r#"
            class IA; end
            class IB < IA; end
            class IC; end
            vals = [IA.new, IB.new, "s", IC.new, nil, 7]
            def f(x) = x.instance_of?(IA) ? :a : :other
            def g(x) = x.instance_of?(String)
            res = []
            acc = 0
            300.times do |i|
              x = vals[i % 6]
              acc += 1 if f(x) == :a
              acc += 10 if g(x)
              res << f(x) if i < 6
            end
            res << acc
            res << vals.map { |v| g(v) }
            res
            "#,
    );
}

/// Same for `respond_to?`: a method defined on some admitted classes,
/// a private one (false without `include_all`), a
/// `respond_to_missing?` override returning a literal, and a
/// post-warmup `def` that adds the method to another class (a
/// resolution the fold recorded, so the salvage refuses). Single-run:
/// the `def` persists across runs.
#[test]
fn polymorphic_respond_to_non_uniform() {
    run_test_once(
        r#"
            class RA; def evaluate = 1; end
            class RB; private def evaluate = 2; end
            class RC; def respond_to_missing?(n, p = false) = true; end
            class RD; end
            vals = ["s", RA.new, nil, RB.new, RC.new, RD.new, 3]
            def ev(x) = x.respond_to?(:evaluate) ? 1 : 0
            def ev_all(x) = x.respond_to?(:evaluate, true)
            def sz(x) = x.respond_to?(:size)
            res = []
            acc = 0
            350.times do |i|
              x = vals[i % 7]
              acc += ev(x)
              acc += 10 if ev_all(x)
              acc += 100 if sz(x)
            end
            res << acc
            class RD; def evaluate = 4; end
            res << vals.map { |v| ev(v) } << vals.map { |v| ev_all(v) } << vals.map { |v| sz(v) }
            res
            "#,
    );
}

/// The branch on a class predicate narrows the receiver on both sides:
/// the code under it runs on the narrowed type (an Integer add, a
/// String method) in `if` / `unless` / `while` forms, through a local
/// the receiver was copied from, and with the predicate used as a
/// value instead.
#[test]
fn class_predicate_branch_narrows_receiver() {
    run_test(
        r#"
            vals = [1, "ab", nil, [1, 2], 3, "xyz"]
            def f(x)
              if x.is_a?(Integer)
                x + 1
              elsif x.is_a?(String)
                x.size * 10
              else
                -1
              end
            end
            def g(x)
              y = x
              unless y.instance_of?(String)
                return y.nil? ? 0 : 100
              end
              y.length
            end
            def h(x)
              n = 0
              while x.is_a?(Integer) && n < 3
                x += 1
                n += 1
              end
              x.is_a?(Integer) ? x : n
            end
            def k(x)
              r = x.is_a?(Array)
              r ? x.size : (r ? 1 : 2)
            end
            acc = 0
            res = []
            300.times do |i|
              x = vals[i % 6]
              acc += f(x) + g(x) + h(x) + k(x)
              res << [f(x), g(x), h(x), k(x)] if i < 6
            end
            res << acc
            res
            "#,
    );
}

/// `system` with `exception:` and other spawn options hands the spawn
/// parser a Hash of the rest made for it, which stays reachable while
/// the parser runs Ruby: here `chdir:`'s `#to_path`, which collects
/// and then fills the heap with small Hashes.
#[test]
fn system_rest_options_survive_collection() {
    run_test_once(
        r##"
            class SysGcPath
              def to_path
                GC.start
                $sys_junk = Array.new(20000) { {zz1: 1, zz2: 2, zz3: 3} }
                "/tmp"
              end
            end
            r = []
            5.times do
              r << system("true", chdir: SysGcPath.new, umask: 0o22, pgroup: nil, exception: false)
            rescue => e
              r << "#{e.class}: #{e.message}"
            end
            r.uniq
            "##,
    );
}

/// `system` with `exception:` copies the other options into a Hash of
/// their own for the spawn parser. Copying runs a key's `#hash`,
/// which here takes `chdir:` out of the caller's Hash and collects.
/// The pairs copied before stay reachable. (CRuby makes no such Hash
/// and calls no `#hash`.)
#[test]
fn system_rest_options_survive_collection_in_key_hash() {
    run_test_once(
        r##"
            class SysGcPath2
              def to_path = "/tmp"
            end
            class SysGcFds < Array
              def hash
                if $sys_opts
                  h = $sys_opts
                  $sys_opts = nil
                  h.delete(:chdir)
                  GC.start
                  $sys_junk = Array.new(20000) { {zz1: 1, zz2: 2, zz3: 3} }
                end
                1
              end
            end
            # Made in a method, so that no frame here holds the options.
            def sys_gc_opts = {chdir: SysGcPath2.new, SysGcFds[1] => File::NULL, exception: false}
            r = []
            5.times do
              $sys_opts = sys_gc_opts
              r << system("true", $sys_opts)
            rescue => e
              r << "#{e.class}: #{e.message}"
            end
            r.uniq
            "##,
    );
}

/// `catch` with no tag makes one, which nothing else holds while the
/// block runs (the block takes no parameter). Once collected, a
/// `throw` of a later object made in its cell was caught here.
#[test]
fn catch_implicit_tag_survives_collection() {
    run_test_once(
        r##"
            catch do
              GC.start
              1.times {}
              objs = Array.new(100_000) { Object.new }
              objs.each do |o|
                throw o, :caught_wrong_tag
              rescue UncaughtThrowError
              end
              :normal
            end
            "##,
    );
}

/// `to_enum` with a size block makes the size Proc only once the
/// method name's `#to_str` — which collects here — has run.
#[test]
fn to_enum_size_proc_survives_name_conversion() {
    run_test_once(
        r##"
            class EnumGcName
              def to_str
                GC.start
                $enum_junk = Array.new(3000) { Object.new }
                "each"
              end
            end
            r = []
            5.times do
              e = [1, 2, 3].to_enum(EnumGcName.new) { 42 + 0 }
              r << e.size
            end
            r.uniq
            "##,
    );
}

#[test]
fn kernel_to_s_and_inspect_of_numbers() {
    // The default `to_s` / `inspect` show a number as any object, a
    // Bignum or a heap Float too, not as its digits (#2488).
    run_test(
        r##"
        [1 << 70, -(1 << 70), 5, 1.5, 1e300, true, nil, :a].map { |v|
          [Kernel.instance_method(:to_s).bind_call(v),
           Kernel.instance_method(:inspect).bind_call(v)].map { |s| [s.sub(/0x\h+/, "X"), s.encoding.name] }
        }
        "##,
    );
}

#[test]
fn kernel_to_s_and_inspect_of_heap_objects() {
    // `rb_any_to_s` / `rb_obj_inspect` for every receiver: a class that
    // renders itself does so with its own `to_s` / `inspect`, never
    // through `Kernel`'s (#2521). The instance variables show whatever
    // the receiver's type.
    run_test_once(
        r##"
        h = +"str"; h.instance_variable_set(:@a, [1])
        w = ObjectSpace::WeakMap.new
        ["s", [1], {a: 1}, 1..2, /a/, 3r, 1i, Object, Kernel, Struct.new(:a).new(1),
         Time.at(0), :sym.to_proc, "a".match(/a/), [1].each, ENV, w, h, self].map { |v|
          [Kernel.instance_method(:to_s).bind_call(v),
           Kernel.instance_method(:inspect).bind_call(v), Kernel.instance_method(:to_s).bind_call(v).encoding.name].map { |s| s.gsub(/0x\h+/, "X") }
        } + [w.to_s.sub(/0x\h+/, "X"), to_s, inspect]
        "##,
    );
}

#[test]
fn regexp_and_string_render_themselves() {
    // `Regexp#to_s` / `#inspect` and `String#inspect` are their own
    // methods now that `Kernel`'s are `rb_any_to_s` (#2521): a subclass
    // reaches them through `super`, and interpolation through `to_s`.
    run_test(
        r##"
        rs = Class.new(String) { def inspect = "RS" + super }
        rr = Class.new(Regexp) { def to_s = "RR" + super; def inspect = "RI" + super }
        [rs.new("q\n").inspect, rr.new("q").to_s, rr.new("q").inspect, "#{/x/i}",
         /a\/b/.inspect, /a/m.to_s, /\xff/n.inspect.encoding.name, /ab/.inspect.encoding.name,
         /ab/.to_s.encoding.name, String.instance_method(:inspect).owner,
         Regexp.instance_method(:to_s).owner, Regexp.instance_method(:inspect).owner]
        "##,
    );
}

#[test]
fn dup_process_fstrings_inline_and_shared() {
    let result = run_test_no_result_check(
        r##"
        def duplicate(s) = s.dup
        def mutable_name(sym) = sym.name.dup
        symbols = [("a"*32).to_sym, ("b"*33).to_sym, ("あ"*40).to_sym, ("\xff".b*64).to_sym]
        4000.times { |i|
          s = symbols[i % 4]
          duplicate(s.name)
          mutable_name(s)
        }
        groups = symbols.map { |sym|
          name = sym.name
          a = duplicate(name)
          b = mutable_name(sym)
          raise unless a == name && b == name && !a.equal?(b) && !a.equal?(name)
          raise unless a.encoding == name.encoding && b.encoding == name.encoding
          a.setbyte(0, 0)
          raise unless b == name && b != a && name.frozen? && !b.frozen?
          [name, a, b]
        }
        GC.start
        groups
        "##,
    );
    for (i, group) in result.as_array().iter().enumerate() {
        let values = group.as_array();
        let (name, changed, peer) = (values[0], values[1], values[2]);
        assert!(!peer.is_chilled());
        assert!(!peer.rvalue().is_fstr());
        assert!(!changed.as_rstring_inner().is_shared());
        assert_eq!(peer.as_rstring_inner().shared_root(), (i != 0).then_some(name));
    }
}

#[test]
fn dup_string_fallback_and_redefinition() {
    let result = run_test_no_result_check(
        r##"
        def duplicate(s) = s.dup
        name = ("dup_hot_" * 8).to_sym.name
        4000.times { duplicate(name) }
        plain = +"mutable"
        raise unless (duplicate(plain) << "!") == "mutable!" && plain == "mutable"
        plain.instance_variable_set(:@v, 57)
        raise unless duplicate(plain).instance_variable_get(:@v) == 57
        class DupSub < String
          def initialize_dup(s)
            super
            self << "!"
          end
        end
        raise unless duplicate(DupSub.new("sub")) == "sub!"
        class String
          def dup = :changed
        end
        duplicate(name) == :changed
        "##,
    );
    assert!(result.as_bool());
}
