extern crate monoruby;
use monoruby::tests::*;

#[test]
fn literal_heredoc_percentq() {
    run_tests(&[
        r##"
        <<EOF
        Hello, world!
EOF
        "##,
        r##"
        <<-EOF
        Hello, world!
        EOF
        "##,
        r##"
            <<~EOF
            Hello, world 1!
        Hello, world 2!
EOF
            "##,
        r##"
        <<'EOF'
        Hello, world!
EOF
        "##,
        r##"
        <<-'EOF'
        Hello, world!
        EOF
        "##,
        r##"
        <<~'EOF'
        Hello, world 1!
    Hello, world 2!
EOF
        "##,
        r##"
        <<~'EOF'
        Hello, world 1!


    Hello, world 2!
EOF
        "##,
        r##"
        <<"EOF"
        Hello, world!
EOF
        "##,
        r##"
        <<-"EOF"
        Hello, world!
        EOF
        "##,
        r##"
        a = 77
        <<~"EOF"
        Hello, world 1!


            #{a * 2}
    Hello, world 2!
            EOF
        "##,
        r##"
        a = 77
        <<~"EOF"
        Hello, world 1!


            #{a * 2}
    Hello, world 2!



            EOF
        "##,
        r##":"abc#{50*50}def""##,
        r##"%q(abcdefghi)"##,
    ]);
}

#[test]
fn percent_q_() {
    run_tests(&[
        r##"%Q(())"##,
        r##"%Q[[]]"##,
        r##"%Q{{}}"##,
        r##"%Q(abcdefghi)"##,
        r##"%Q(ab#{100*200}c#@a)"##,
    ]);
    run_test(r##"class C; @@a = :Gquux; $res = %Q(ab#{100*200}c#@@a); end; $res"##);
    run_test(r##"%Q(ab#{100*200}c#$a)"##);
    run_test(r##"%Q(ab#{100*200}c#$1)"##);
}

#[test]
fn literal_percent_range_rational() {
    run_tests(&[
        r##"%w(abc def ghi)"##,
        "%w(abc   def \n    \n    ghi)",
        r##"%w(abc\ def \g\\hi)"##,
        r##"%w(abc\ de
    f \g\\h\ni)"##,
        r##"%W(abc def ghi)"##,
        "%W(abc   def \n    \n    ghi)",
        "%W(abc\\ def\\ \n    \n    ghi)",
        "%W(abc\\ def\\ \nghi)",
        r##"%W(abc\ def \g\\hi)"##,
        r##"%W(abc\ de
    f \g\\h\ni)"##,
        r##"%W(abc #{5*5}def#{4*4} ghi)"##,
        r##"%W(abc def#{5*5}#{4*4} ghi)"##,
        r##"%W(abc def#{5*5} #{4*4} ghi)"##,
        r##"%W(abc def #{5*5} #{4*4} ghi)"##,
        r##"%W(abc def #{5*5}
#{4*4} ghi)"##,
        r##"%r(abcdefghi).to_s"##,
        r##"%r(abc[d-f[g-i]]).to_s"##,
        r##"%r[abc[d-f[g-i]]].to_s"##,
        r##"%r[a#{100}bc[d-f#{500}[g-i]]#{20*50}].to_s"##,
        r##"%i(abc def ghi)"##,
        "%i(abc   def \n    \n    ghi)",
        r##"%i(abc\ def \g\\hi)"##,
        r##"%i(abc\ de
    f \g\\h\ni)"##,
        r#"100..200"#,
        r#"..200"#,
        r#"100.."#,
        r#"100...200"#,
        r#"...200"#,
        r#"100..."#,
        r#"a = 100; b = 200; a..b"#,
        r#"a = 100; b = 200; ..b"#,
        r#"a = 100; b = 200; a.."#,
        r#"a = 100; b = 200; a...b"#,
        r#"a = 100; b = 200; ...b"#,
        r#"a = 100; b = 200; a..."#,
        r#"5i"#,
        r#"4+5i"#,
        r#"42r"#,
        r#"0r"#,
        r#"3.14r"#,
        r#"0.5r"#,
        r#"1r + 2r"#,
        r#"3r * 4r"#,
        r#"1r / 3r"#,
        r#"1r"#,
        r#"3.14r"#,
        r#"42r == Rational(42, 1)"#,
        r#"3.14r == Rational(314, 100)"#,
    ]);
}

#[test]
fn rational_imaginary_literal() {
    run_test_once(r#"42ri.class.to_s"#);
    run_test_once(r#"3.14ri.class.to_s"#);
}

#[test]
fn lambda() {
    run_test(
        r#"
        j = 42
        f = ->(x){x + j}
        f.call(3)
        "#,
    );
    run_test_with_prelude(
        r#"
            f.call(17)
            "#,
        r#"
            f = ->(x){x + 42}
            "#,
    );
    run_test_once(
        r#"
        j = 42
        a = []
        f = ->(x){x + j}
        for i in 0..30
            a << f.call(3)
        end
        a
        "#,
    );
    run_test_error(
        r#"
            f = ->(a, b){}
            f.call(1)
            "#,
    );
}

#[test]
fn literal_regexp_format() {
    run_tests(&[
        r##"
        place = "東京都"
        /#{place}/.match?("Go to 東京都")
        "##,
        r##"
        number = "(\\d+)"
        operator = "(\\+|-|\\*|/)"
        /#{number}#{operator}#{number}/.match?("43+291")
        "##,
        r##"
    r = /[a-w&&[^c-g]e]/ # ([a-w] かつ ([^c-g] もしくは e)) つまり [abeh-w] と同じ
    [
        /[a-z[0-9]]/.match?("y"), # => #<MatchData "y">
        /[a-z[0-9]]/.match?("["), # => nil
        r.match?("b"), # => #<MatchData "b">
        r.match?("c"), # => nil
        r.match?("e"), # => #<MatchData "e">
        r.match?("g"), # => nil
        r.match?("h"), # => #<MatchData "h">
        r.match?("w"), # => #<MatchData "w">
        r.match?("z"), # => nil
    ]
        "##,
        r##"
    float_pat = /\A
      \d+ # 整数部
      (\. # 小数点
        \d+ # 小数部
      )?  # 小数点 + 小数部 はなくともよい
    \z/x
    float_pat.match?("3.14")
        "##,
        r##"/x y/x.match?("x y")"##,
        r##"/x\ y/x.match?("x y")"##,
        // %d with integer
        r#""%d" % 42"#,
        // %d with float (truncates to integer)
        r#""%d" % 5.7"#,
        r#""%d" % -3.9"#,
        r#""%d" % 0.0"#,
        // %d with float exceeding i64 range
        r#""%d" % 1.0e19"#,
        r#""%d" % -1.0e19"#,
        // %d with format flags and float
        r#""%02d:%02d:%02d" % [1, 2, 5.784]"#,
        // %i (alias for %d) with float
        r#""%i" % 3.14"#,
        // %f with float
        r#""%f" % 3.14"#,
        // %s with string
        r#""%s" % "hello""#,
        // multiple format specifiers
        r#""%d %f %s" % [1.5, 2.5, "x"]"#,
        r#"format("%d", 42)"#,
        r#"sprintf("%d", 42)"#,
        r#"format("%s", "hello")"#,
        r#"format("%05d", 42)"#,
        r#"format("%x", 255)"#,
        r#"format("%X", 255)"#,
        r#"format("%b", 10)"#,
        r#"format("%f", 3.14)"#,
        r#"format("%.2f", 3.14159)"#,
        r#"format("%c", 65)"#,
        r#"format("%%")"#,
        r#"format("%d %s %f", 1, "hello", 3.14)"#,
        r#"format("Hello %s, you are %d years old", "Alice", 30)"#,
        r#"format("%02d:%02d:%02d", 1, 2, 3)"#,
    ]);
}

#[test]
fn long_immediate_array_literal() {
    // An all-immediate Array literal past the inline capacity (5) is
    // copied by `Value::fill_immediate_array_cell` / `immediate_array_
    // literal_copy` into an exact-size heap buffer. Every evaluation is a
    // fresh, unfrozen, independent Array: growing, mutating or freezing
    // one leaks into neither the template nor the next copy, at every
    // boundary length and element kind (nil/true/false, Symbol, flonum,
    // negative Fixnum).
    run_test(
        r#"
        def six = [1, 2, 3, 4, 5, 6]
        def ten = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]
        def mixed = [nil, true, false, :sym, 1.5, -7, 0.0, :b]
        def long = [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 23, 24, 25, 26, 27, 28, 29, 30, 31, 32, 33]
        r = []
        a = six; b = six
        r << a.equal?(b) << (a == b) << a.frozen? << a.size
        a << 7; a[0] = :x; b.pop
        r << a << b << six
        c = ten; c.map! { _1 * 2 }; c.concat([1] * 10)
        r << c << ten << c.size
        d = mixed; d.reverse!; d.freeze
        r << d << mixed << mixed.frozen? << d.frozen?
        e = long; e.shift(30)
        r << e << long.sum << long.size
        r
        "#,
    );
}

#[test]
fn empty_array_literal() {
    // `[]` is inline-allocated by the JIT (no runtime call) like other
    // small no-splat literals. Every evaluation must yield a fresh,
    // independent, unfrozen Array — mutations must not leak between
    // iterations.
    run_test(
        r#"
        res = []
        20.times do |i|
            a = []
            a << i
            res << a << a.size << a.class.to_s << a.frozen?
        end
        res
        "#,
    );
    // Same via a hot method, plus identity: two evaluations are distinct
    // objects, and the empty literal behaves like Array.new (capa = 0
    // inline representation).
    run_test(
        r#"
        def m = []
        r = []
        20.times do
            a = m
            b = m
            r << a.equal?(b) << (a == b) << a.empty? << (a == Array.new)
            a.push(1, 2, 3, 4, 5, 6)
            r << a << b
        end
        r
        "#,
    );
}

#[test]
fn small_hash_literal() {
    // `{}` and 1..=3-pair literals with packed keys are inline-allocated
    // by the JIT; every evaluation must yield a fresh, independent,
    // unfrozen Hash with insertion order preserved.
    run_test(
        r#"
        res = []
        20.times do |i|
            h = {}
            h[:k] = i
            g = {a: 1, b: i}
            res << h << h.size << g << g.keys << g.values << g.frozen? << (h == {k: i})
        end
        res
        "#,
    );
    // Growth past the inline capacity (promotion to the boxed map),
    // reads on a literal-built hash, and independence of two evaluations.
    run_test(
        r#"
        def m(i) = {a: i, b: 2, c: 3}
        r = []
        20.times do |i|
            h = m(i)
            x = m(-1)
            h[:d] = 4
            h[:e] = 5
            r << h.size << h.keys << h[:a] << x.size << h.equal?(x)
        end
        r
        "#,
    );
    // Runtime-duplicate keys (undetectable at bytecode-gen time) must
    // take the fallback and keep last-wins semantics; flonum and mixed
    // packed key kinds stay on the fast path.
    run_test(
        r#"
        x = 1
        r = []
        20.times do |i|
            d = {x => :a, 1 => :b, i => :c}
            f = {1.5 => 1, 2.5 => i}
            m = {nil => 1, true => 2, :sym => i}
            r << d << d.size << f << m << m[true]
        end
        r
        "#,
    );
    // Heap (String) keys fall back to the runtime path, which dups and
    // freezes the key (`frozen_hash_key`), exactly like the interpreter.
    // An inline-allocated `{}` must also interoperate with `default=`
    // (which promotes to the boxed representation).
    run_test(
        r#"
        r = []
        20.times do |i|
            s = "k#{i % 2}"
            h = {s => i, "lit" => 1}
            e = {}
            e.default = i
            r << h << h.keys.map(&:frozen?) << h[s] << e[:missing] << e.size
        end
        r
        "#,
    );
}

#[test]
fn interpolation_fragments_and_shared_literals() {
    // Interpolation fragments are loaded as frozen interned templates
    // (never observable), the result is a fresh mutable string with the
    // negotiated encoding, and big string-literal templates are handed
    // out as CoW sharers — mutation of a copy must never leak back.
    run_test(
        r##"
        r = []
        20.times do |i|
            a = 42 + i
            r << "x#{a}y" << "#{a}" << "#{}nil#{}" << "é#{a}ü"
            s = "x#{a}"
            s << "!"
            r << s << s.frozen?
            b = "template#{a}"
            b2 = "template#{a}"
            r << b.equal?(b2)
            b << "mut"
            r << b << b2
            r << "é#{a}".encoding.to_s << "é#{a}".size << "é#{a}".valid_encoding?
        end
        r
        "##,
    );
    // A large (heap-spilled) literal template: every evaluation yields
    // an independent copy; mutating one copy leaves later copies and
    // earlier copies untouched (copy-on-write un-share).
    run_test(
        r##"
        r = []
        copies = []
        20.times do |i|
            t = "abcdefghijklmnopqrstuvwxyz0123456789ABCDEFGHIJKLMNOPQRSTUVWXYZ"
            copies << t
            t << "-#{i}"
            r << t.bytesize
        end
        r << copies.map { |c| c[-3..] } << copies.uniq.size
        big = "Z" * 100
        r << "#{big}#{1}#{big}".size
        r
        "##,
    );
}

#[test]
fn interpolation_bytes_and_encoded_fragments() {
    // A fragment whose escape bytes are not valid UTF-8 (`\xFF`) lowers
    // as a byte-literal template; a `\u` escape under a non-UTF-8
    // `# encoding:` pragma (reachable via eval) forces the fragment to
    // UTF-8. Both must interpolate like their emit_string counterparts.
    run_test(r##""\xFF#{1}".bytes"##);
    run_test(r##"x = 5; "pre\xFF#{x}post".bytes"##);
    run_test(r##""\xFF#{1}".encoding.to_s"##);
    // The eval'd source carries its own encoding pragma; `\#{}` keeps
    // the interpolation inside the eval'd code (the outer %Q would
    // otherwise interpolate it first).
    run_test(r##"eval(%Q{# encoding: ascii-8bit\nx = 7\n"\\u3042\#{x}".encoding.to_s})"##);
    run_test(r##"eval(%Q{# encoding: ascii-8bit\nx = 7\n"\\u3042\#{x}".bytes})"##);
}

#[test]
fn interpolation_encoding_negotiation() {
    // Each operand of an interpolation negotiates against the
    // accumulated buffer under CRuby's compatible_encoding rules; the
    // accumulated side's encoding/code-range are tracked incrementally,
    // so every branch of that replication needs exercising: empty/empty,
    // empty accumulation vs 7-bit and vs non-ASCII pieces, an empty
    // piece, a Broken accumulation re-classified on demand, and the
    // incompatible-mix error.
    run_test(r##"e = "".force_encoding("EUC-JP"); "#{""}#{e}#{"x"}".encoding.to_s"##);
    run_test(r##"e = "あ".encode("EUC-JP"); "#{""}#{e}".encoding.to_s"##);
    run_test(r##"e = "abc".encode("EUC-JP"); "#{""}#{e}".encoding.to_s"##);
    run_test(r##"e = "".encode("UTF-16BE"); "abc#{e}".encoding.to_s"##);
    run_test(
        r##"
        b = "\xFF"
        e = "abc".encode("EUC-JP")
        r = "#{b}#{e}"
        [r.bytes, r.encoding.to_s, r.valid_encoding?]
        "##,
    );
    run_test(
        r##"
        b = "\xFF"
        e = "あ".encode("EUC-JP")
        begin
          r = "#{b}#{e}"
          :no_raise
        rescue Encoding::CompatibilityError
          :raised
        end
        "##,
    );
}

#[test]
fn interpolation_empty_literal_fragments() {
    // A trailing empty literal fragment is dropped from the concat's
    // operands, as CRuby's peephole drops it; a middle one is kept (it
    // can change a US-ASCII result's encoding, see
    // `interpolation_concat_literals_encoding`). The result must still
    // be a fresh, unfrozen String. (CRuby 4.0.9 compiles `"#{v}#{""}"` to a bare
    // `objtostring` and hands back `v.to_s` itself — `v` when `v` is a
    // String, a frozen string for an Integer — so identity and
    // frozenness are only compared where another piece remains.)
    run_test(
        r##"
        r = []
        20.times do |i|
            x = i
            e = ""
            r << "#{x}#{""}" << "#{""}#{x}" << "#{x}#{""}b#{""}"
            r << ("" "#{x}" "") << ("#{x}" "" "#{x}")
            s = "#{e}#{""}"
            r << s << s.frozen? << s.encoding.to_s
            t = "#{""}"
            r << t << t.frozen? << t.encoding.to_s
            u = "#{x}#{""}y"
            u << "!"
            r << u << "#{x}#{""}z".equal?("#{x}#{""}z")
        end
        r
        "##,
    );
    // The negotiated encoding is unaffected by the dropped fragments.
    run_test(r##"b = "\xFF".b; "#{b}#{""}".encoding.to_s"##);
    run_test(r##"b = "a".b; ["#{""}#{b}", "#{b}" "", "#{""}#{b}#{""}"].map { _1.encoding.to_s }"##);
    run_test(
        r##"e = "あ".encode("EUC-JP"); ["#{e}#{""}", "#{""}#{e}#{""}"].map { _1.encoding.to_s }"##,
    );
    // Under the frozen_string_literal pragma an interpolation is still
    // a fresh mutable string.
    run_test(
        r##"eval(%Q{# frozen_string_literal: true\nx = 1\ns = "\#{x}\#{''}y"\n[s, s.frozen?]})"##,
    );
}

#[test]
fn interpolation_concat_literals_encoding() {
    // CRuby's `concatstrings` (`rb_str_concat_literals`) starts from the
    // first operand's encoding and upgrades a US-ASCII result to the
    // encoding of any later operand that is not US-ASCII. Only a lone
    // `"#{a}"` is seeded with an empty source-encoding literal, so an
    // interpolated value that comes first decides the encoding (#1827).
    run_test(
        r##"
        b = "a".b
        u = "a".force_encoding("US-ASCII")
        ub = "\xff".force_encoding("US-ASCII")
        e = "".force_encoding("US-ASCII")
        x = 1
        f = 1.5
        s = :sym
        o = Object.new
        ej = "あ".encode("EUC-JP")
        r = []
        r << "#{b}#{b}" << "#{b}x" << "#{x}#{b}" << "#{s}#{b}" << "#{u}#{u}"
        r << "#{b}" << "#{u}" << "#{x}#{x}" << "#{x}x" << "#{s}x" << "x#{u}"
        r << "#{f}#{b}" << "#{nil}#{b}" << "#{true}#{b}" << "#{1r}#{b}"
        r << "#{Complex(1, 2)}#{b}" << "#{2**70}#{b}" << "#{o}#{b}"
        r << "#{u}#{b}" << "#{u}#{"あ"}" << "#{ub}#{b}" << "#{ub}x" << "#{ub}#{u}x"
        r << "#{ej}#{u}" << "#{u}#{ej}" << "#{u}#{ej}#{b}" << "#{:"あ"}#{b}"
        r << "#{e}#{e}" << "#{e}#{b}" << "#{b}#{e}"
        r = r.map { [_1.encoding.to_s, _1.valid_encoding?] }
        r << :"#{u}#{b}".encoding.to_s << :"#{u}#{u}".encoding.to_s
        "##,
    );
    // Empty literal fragments: a middle one upgrades a US-ASCII
    // accumulation, a trailing one is dropped, adjacent fragments
    // (`#{""}` included) form one operand.
    run_test(
        r##"
        u = "a".force_encoding("US-ASCII")
        r = []
        r << "#{u}#{""}#{u}" << "#{u}#{u}#{""}" << "#{u}#{u}#{""}#{""}"
        r << "#{""}#{u}" << "#{u}#{"x"}" << "#{u}x#{u}" << "#{u}#{""}#{""}#{u}"
        r << ("#{u}" "#{u}") << ("#{u}" "x") << ("#{u}#{u}" "")
        r.map { [_1, _1.encoding.to_s] }
        "##,
    );
    // Adjacent literal fragments whose bytes are not valid UTF-8 are
    // merged with their neighbours into one operand.
    run_test(
        r##"
        x = 1
        u = "a".force_encoding("US-ASCII")
        r = []
        r << "\xff#{"\xfe"}#{x}" << "\xff#{"a"}#{x}" << "a#{"\xff"}#{x}"
        r << "#{u}#{"\xff"}#{"a"}#{u}" << "#{u}#{"a"}#{"\xff"}"
        r.map { [_1.bytes, _1.encoding.to_s, _1.valid_encoding?] }
        "##,
    );
    // An interpolated Regexp source whose piece's `to_s` returns a
    // non-String falls back to the default `#<Class:0x…>` form.
    run_test(
        r##"
        o = Object.new
        def o.to_s = 1
        re = /#{o}x/
        [re.source.start_with?("#<Object:0x"), re.source.end_with?(">x"), re.encoding.to_s]
        "##,
    );
    // Non-ASCII-compatible operands.
    run_test(
        r##"
        u = "a".force_encoding("US-ASCII")
        e = "".force_encoding("US-ASCII")
        w = "".encode("UTF-16LE")
        a = "a".encode("UTF-16LE")
        r = []
        r << "#{w}#{u}" << "#{u}#{w}" << "#{e}#{a}" << "#{e}#{a}#{e}"
        r.map! { [_1.encoding.to_s, _1.bytes] }
        r << (begin; "#{u}#{a}"; rescue Encoding::CompatibilityError; :raised; end)
        r
        "##,
    );
    // The source encoding seeds a lone `"#{a}"`; the other rules apply
    // under any source encoding.
    run_test(
        r##"eval(%Q{# encoding: us-ascii\nb = "a".b\nu = "a".force_encoding("US-ASCII")\n["\#{b}", "\#{u}", "\#{u}\#{b}", "\#{1}x", "\#{u}\#{''}\#{u}"].map { _1.encoding.to_s }})"##,
    );
    run_test(
        r##"eval(%Q{# encoding: euc-jp\nu = "a".force_encoding("US-ASCII")\n["\#{u}", "\#{1}x", "\#{u}\#{''}\#{u}", "\#{u}\#{u}"].map { _1.encoding.to_s }})"##,
    );
    // A refined `to_s` result is an operand like any other, and the
    // same holds once the method is JIT-compiled.
    run_test(
        r##"
        module R1827; refine Integer do; def to_s = "R".b; end; end
        using R1827
        u = "a".force_encoding("US-ASCII")
        ["#{1}#{u}", "#{1}#{u}".encoding.to_s]
        "##,
    );
    run_test(
        r##"
        def m1827(a, c) = "#{a}#{c}"
        b = "a".b
        u = "a".force_encoding("US-ASCII")
        [m1827(u, b), m1827(u, u), m1827(1, :s), m1827(b, "あ"), m1827(nil, 2.5)].map { _1.encoding.to_s }
        "##,
    );
}

#[test]
fn command_literal_frozen_argument() {
    // A non-interpolated command literal (`` `cmd` `` / `%x{...}`) passes its
    // command string to `Kernel#\`` FROZEN, matching CRuby (regardless of any
    // frozen_string_literal pragma). An interpolated command builds a fresh,
    // unfrozen string. `Kernel#\`` is redefined so the tests don't spawn a
    // real process.
    run_test(
        r#"
        def `(cmd); [cmd, cmd.frozen?]; end
        `echo hello`
        "#,
    );
    run_test(
        r#"
        def `(cmd); [cmd, cmd.frozen?]; end
        %x{echo hello}
        "#,
    );
    run_test(
        r#"
        def `(cmd); [cmd, cmd.frozen?]; end
        x = "hi"
        `echo #{x}`
        "#,
    );
    // The result value flows through argument positions.
    run_test(
        r#"
        def `(cmd); cmd.upcase; end
        [`ab`, `cd`]
        "#,
    );
    // …and through assignment (Store), a discarded statement (NotUse), and a
    // method's return value (Ret) — each `use_mode` of the command literal.
    run_test(
        r#"
        def `(cmd); cmd.frozen?; end
        x = `ab`
        x
        "#,
    );
    run_test(
        r#"
        def `(cmd); $g = cmd.frozen?; end
        `ab`
        $g
        "#,
    );
    run_test(
        r#"
        def `(cmd); cmd.frozen?; end
        def m; `ab`; end
        m
        "#,
    );
}

#[test]
fn string_literal_freeze_fold() {
    // `"lit".freeze` loads the interned frozen template (CRuby's
    // opt_str_freeze): frozen, and the same object on every evaluation.
    run_test(
        r##"
        def f = 'abc'.freeze
        a = f; b = f
        [a.frozen?, a.equal?(b), a, 'abc'.freeze.equal?('abc'.freeze), 'xyz'.freeze.frozen?]
        "##,
    );
    // Interpolated receivers and calls with arguments/blocks are not folded.
    run_test(
        r##"
        x = 1
        s = "a#{x}".freeze
        t = "a#{x}".freeze
        [s.frozen?, s.equal?(t), s]
        "##,
    );
    // A redefined String#freeze still runs and sees a mutable receiver.
    run_test_once(
        r##"
        class String
          def freeze = "redefined:#{frozen?}"
        end
        'abc'.freeze
        "##,
    );
    // The result lands in a temp that the next instruction consumes: a
    // binop rhs, a call argument, a receiver (the JIT's abstract frame must
    // see the temp as live).
    run_test(
        r##"
        def app(buf) = buf << 'hello '.freeze
        def cat(buf) = buf.concat('world'.freeze)
        def plus(a) = a + '!'.freeze
        def recv = 'abc'.freeze.upcase
        buf = String.new
        app(buf); cat(buf)
        [buf, plus(buf), recv, ('x'.freeze + 'y').frozen?]
        "##,
    );
    // Under the pragma the literal is already the interned object.
    run_test(
        r##"
        # frozen_string_literal: true
        a = 'abc'.freeze
        [a.frozen?, a.equal?('abc'), a.equal?('abc'.freeze)]
        "##,
    );
}

#[test]
fn string_literal_freeze_uses_the_callers_scope() {
    run_test_once(
        r#"
        def plain = "abc".freeze
        module Refined
          refine String do
            def freeze = :refined
          end
        end
        using Refined
        def refined = "abc".freeze
        200.times.map { [refined, plain.equal?(plain), plain.frozen?] }.uniq
        "#,
    );
    run_test_once(
        r#"
        class String
          private
          def freeze = :overridden_private
        end
        def explicit_receiver
          "abc".freeze
        rescue NoMethodError
          :missing
        end
        200.times.map { explicit_receiver }.uniq
        "#,
    );
}

#[test]
fn redefined_literal_freeze_receives_a_fresh_string_at_the_call_site() {
    run_test_once(
        r##"
        class String
          def freeze = [self, frozen?, caller_locations(1, 1).first.lineno]
        end
        eval(<<~'RUBY')
          # frozen_string_literal: true
          a, frozen, line = "abc".freeze
          b = "abc".freeze.first
          [a.equal?(b), frozen, line]
        RUBY
        "##,
    );
}

#[test]
fn hash_index_assign_generic_path() {
    // `h[k] = v` on a Hash whose class the JIT cannot pin down takes
    // `runtime::set_index`: fresh String keys are dup'd and frozen, frozen
    // receivers raise, compare_by_identity keeps the caller's key, and a
    // redefined `Hash#[]=` is honoured.
    run_test(
        r##"
        def st(h, k, v) = (h[k] = v)
        k = +"key"
        h = {}
        st(h, k, 1); k << "!"
        r = [h.keys, h.keys[0].frozen?, h.keys[0].equal?(k)]
        i = {}.compare_by_identity
        ik = +"ik"
        st(i, ik, 2); ik << "?"
        r << i.keys[0].equal?(ik) << i[ik]
        a = [1, 2]
        st(a, 0, 9)
        r << a
        begin
          st({}.freeze, :a, 1)
        rescue => e
          r << e.class
        end
        r
        "##,
    );
    run_test_once(
        r##"
        class Hash
          def []=(k, v)
            "redef #{k}"
          end
        end
        def st(h, k, v) = (h[k] = v)
        [st({}, :a, 1), {}.size]
        "##,
    );
}
