extern crate monoruby;
use monoruby::tests::*;

// `MatchData#begin` / `#end` / `#offset` and the character index `=~` /
// `String#index` answer (#2535): the byte offset itself for a BINARY or
// ASCII-only subject, UTF-8 counted a word at a time, and a multibyte
// subject's character spans worked out once per MatchData and kept
// next to the byte spans — which must not show through `#size`,
// `#to_a`, `#captures`, `#inspect`, `#dup` or equality.

#[test]
fn match_data_char_offsets_multibyte() {
    run_test(
        r#"
        s = "αβ(γ)δ-ab-é"
        m = /(β)(x)?(\(γ\))|(-)/.match(s)
        r = [m.begin(0), m.end(1), m.offset(2), m.begin(3), m.offset(3), m.end(4), m.offset(0)]
        r << m.size << m.to_a << m.captures << m.inspect << m.values_at(0, 1, 3)
        r << m.pre_match << m.post_match << m.deconstruct
        m2 = m.dup
        r << m2.begin(3) << m2.size << m2.to_a << (m == m2) << m.eql?(m2) << (m.hash == m2.hash)
        mn = /(?<a>β)(?<g>\(γ\))/.match(s)
        r << mn.begin(:g) << mn.offset("a") << mn.named_captures << mn.size << mn.deconstruct_keys(nil)
        e = "あい(う)え".encode("EUC-JP")
        me = Regexp.new("(い)(\\(う\\))".encode("EUC-JP")).match(e)
        r << me.offset(0) << me.offset(1) << me.end(2) << me.size << me.to_a.map { _1.encode("UTF-8") }
        u = "abあcd".encode("UTF-16LE")
        mu = Regexp.new("(c)".encode("UTF-16LE")).match(u)
        r << mu.offset(0) << mu.begin(1) << mu.size
        y = "abcé"
        y =~ /é/
        r << $~.begin(0) << $~.begin(0) << $~.end(0) << $~.size << $~[0]
        r
        "#,
    );
}

#[test]
fn match_data_char_offsets_scan_and_index() {
    run_test(
        r#"
        r = []
        x = "é" * 10 + "abc" + "é" * 3
        x.scan(/(b)|(é)/) { r << [$~.offset(0), $~.offset(1), $~.offset(2), $~.size] }
        r << (x =~ /c/) << x.index(/c/) << (/c/ =~ x) << x.b.index(/c/n) << x.byteindex(/c/)
        r << x.rindex(/é/) << (x.b =~ /c/n) << (/c/n =~ x.b)
        a = "int x;\n" * 50 + "int f(void)"
        a.scan(/int (\w)/) { r << [$~.begin(0), $~.end(1)] if $~.begin(0) > 340 }
        r << "日本語テキスト".match(/テ/).then { [_1.begin(0), _1.end(0), _1.byteoffset(0)] }
        r << "\xffé\xfe".dup.force_encoding("BINARY").match(/\xfe/n).offset(0)
        r << ("ab\xffcd".dup.force_encoding("ISO-8859-1") =~ /c/)
        r
        "#,
    );
}
