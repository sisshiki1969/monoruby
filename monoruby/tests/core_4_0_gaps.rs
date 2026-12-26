extern crate monoruby;
use monoruby::tests::*;

// Places where the core and the standard library still behaved as an
// older Ruby (#3140, #3141, #3143, #3144, #3145).

/// `Class` itself can not be a superclass, whoever asks.
#[test]
fn class_as_a_superclass() {
    run_test(
        r#"
        res = []
        res << (Class.new(Class) rescue [$!.class, $!.message])
        res << (Class.new(Class) { raise "not run" } rescue [$!.class, $!.message])
        res << (eval("class ClassGap1 < Class; end") rescue [$!.class, $!.message])
        res << (Class.allocate.send(:initialize, Class) rescue [$!.class, $!.message])
        res << defined?(ClassGap1) << Class.new(Module).superclass
        res
        "#,
    );
}

/// A Regexp literal with interpolation is frozen like any other.
#[test]
fn interpolated_regexp_is_frozen() {
    run_test(
        r##"
        x = 1
        r = /a#{x}/
        [r.frozen?, /a#{x}/o.frozen?, /#{r}b/i.frozen?, r.clone.frozen?, r.dup.frozen?,
         r.clone(freeze: false).frozen?, Regexp.new(r).frozen?, Regexp.union(r, /b/).frozen?,
         (r.instance_variable_set(:@a, 1) rescue [$!.class, $!.message]),
         (r.send(:initialize, "b") rescue [$!.class, $!.message]),
         (def r.foo; end rescue [$!.class, $!.message]),
         r.match?("a1"), "xa1x"[r]]
        "##,
    );
}

#[test]
fn ripper_version() {
    run_test_once(
        r#"
        require "ripper"
        v = Ripper::Version
        [v, v.encoding.name, v.frozen?]
        "#,
    );
}

/// strscan 3.1.6 has none of the methods that were obsolete before.
#[test]
fn strscan_obsolete_methods() {
    run_test_once(
        r#"
        require "strscan"
        s = StringScanner.new("ab")
        res = [:clear, :getbyte, :peep, :empty?].map { |m| s.respond_to?(m) }
        res << s.method(:to_s).owner << (s.clear rescue $!.class)
        res << s.get_byte << s.peek(1) << s.terminate.eos?
        Warning[:deprecated] = false
        res << StringScanner::Id.class << StringScanner.constants.include?(:Id)
        res
        "#,
    );
}

/// The tables loaded by `unicode_normalize` have no version check that
/// the regexp engine's newer Unicode would fail.
#[test]
fn unicode_normalize_library() {
    run_test_once(
        r#"
        require "unicode_normalize/normalize"
        [UnicodeNormalize.normalize("e\u0301"), UnicodeNormalize.normalize("\u00e9", :nfd).size,
         UnicodeNormalize.normalized?("\uac00"), UnicodeNormalize.normalize("\ufb01", :nfkc)]
        "#,
    );
}
