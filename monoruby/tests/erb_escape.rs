extern crate monoruby;
use monoruby::tests::*;

// `erb/escape` is erb's C extension in CRuby; here `stdlib/erb/escape.rb`
// stands in for it. Like the extension it defines `ERB` itself, so
// `require "erb/util"` works without `require "erb"` first (#2292).

#[test]
fn erb_util_loads_on_its_own() {
    run_test_once(
        r#"
        require "erb/util"
        include ERB::Util
        [ERB.class, ERB::Escape.class, defined?(CGI),
         ERB::Util.html_escape("<a href='x'>&\"</a>"), ERB::Util.h("<"),
         h(nil), html_escape(:"<x>"), html_escape(12),
         ERB::Util.url_encode("a b/é"), ERB::Util.u("x?"),
         ERB::Escape.private_instance_methods(false), ERB::Escape.singleton_methods]
        "#,
    );
}

#[test]
fn erb_after_erb_util() {
    run_test_once(
        r#"
        require "erb/util"
        require "erb"
        x = "<&>"
        [ERB.new("<%= 1 + 1 %>|<%= ERB::Util.h(x) %>").result(binding), ERB.superclass]
        "#,
    );
}

#[test]
fn erb_escape_html_escape() {
    // The extension hands back its argument itself when nothing needs
    // escaping (frozen or not, subclass or not); an escaped result is a
    // plain String in the argument's encoding. A non-ASCII-compatible
    // string goes to `CGI.escapeHTML`, which is not defined until
    // `cgi/escape` is loaded.
    run_test_once(
        r#"
        require "erb/escape"
        class Sub < String; end
        e = ->(s) { ERB::Escape.html_escape(s) }
        att = ->(&b) { b.call rescue [$!.class, $!.message] }
        s = +"abc"; f = "abc".freeze; sub = Sub.new("ab"); sub2 = Sub.new("a<b")
        o1 = Object.new; def o1.to_s = 1
        o2 = Object.new; def o2.to_s = "x<"
        u16 = "a<".encode("UTF-16LE")
        r = [e.(s).equal?(s), e.(s).frozen?, e.(f).equal?(f), e.(sub).class,
             e.(sub2), e.(sub2).class,
             e.("é<".encode("EUC-JP")).encoding.to_s, e.("a<".b).encoding.to_s,
             e.("\xff<"), att.() { e.(o1) }, e.(o2),
             att.() { ERB::Escape.html_escape }, ERB::Escape.method(:html_escape).arity,
             att.() { e.(u16) }.first]
        require "cgi/escape"
        r << e.(u16).encoding.to_s << e.(u16).encode("UTF-8")
        r
        "#,
    );
}

#[test]
fn cgi_escape_html_non_ascii_compatible() {
    // cgi's Ruby `escapeHTML` path: the table and the pattern encoded into
    // the string's encoding, a dummy one (UTF-16, UTF-32) through its
    // ASCII-compatible twin.
    run_test_once(
        r#"
        require "cgi/escape"
        %w[UTF-16LE UTF-16BE UTF-32LE UTF-32BE UTF-16 UTF-32].map do |e|
          r = CGI.escapeHTML("a<é'&\">".encode(e))
          [r.encoding.to_s, r.encode("UTF-8")]
        end
        "#,
    );
}
