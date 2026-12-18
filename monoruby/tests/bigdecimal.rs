extern crate monoruby;
use monoruby::tests::*;

#[test]
fn bigdecimal_dump_and_load() {
    // `_dump` / `_load` (#1648): "<digits the value's base-10**9 words
    // hold>:<to_s>", a BINARY String; `_load` skips the digit count and
    // reads the rest as `BigDecimal()` does. Marshal writes a BigDecimal
    // through them, and json/add/bigdecimal round-trips on them.
    //
    // No `require "rubygems"` (the harness hands the reference CRuby its
    // bundled gems), and json before anything else: either way the json
    // loaded is the one both sides ship, never a newer one an
    // application's bundle left in monoruby's gem home (json 3.x has no
    // `JSON.create_id`).
    run_test_once(
        r#"
        require "json"
        require "bigdecimal"
        require "json/add/bigdecimal"
        t = ->(&b) { begin; b.call; rescue => e; [e.class, e.message]; end }
        vals = [BigDecimal("3.141", 23), BigDecimal("0"), BigDecimal("-0"), BigDecimal("1"), BigDecimal("123456789"),
                BigDecimal("1234567890"), BigDecimal("0.1"), BigDecimal("0.000000001"), BigDecimal("0.0000000001"),
                BigDecimal("1e100"), BigDecimal("12345678901234567890.123456789"), BigDecimal("NaN"), BigDecimal("Infinity"),
                BigDecimal("-Infinity"), BigDecimal("-3.141", 5), BigDecimal(1.5, 10), BigDecimal("999999999"),
                BigDecimal("1000000000"), BigDecimal("0.999999999"), BigDecimal("0.9999999999"), BigDecimal("123456789.123456789")]
        res = vals.map { |v| [v._dump, v._dump(1).encoding.to_s] }
        res << ["18:0.3141e1", "9:NaN", "100:-Infinity", "1:0.5e1", ":0.25", "0.5", "x", "", "123", "12a:1", "9:abc", "9:1.5 "].map { |s| t.() { BigDecimal._load(s).to_s } }
        res << t.() { BigDecimal._load(1) }
        res << vals.map { |v| x = Marshal.load(Marshal.dump(v)); [x.class, x.to_s] }
        res << Marshal.dump(BigDecimal("3.141", 23)).bytes
        res << t.() { Marshal.load("\x04\bu:\x0FBigDecimal\x1018:0.3141e1".b).to_s }
        res << t.() { JSON(JSON(BigDecimal("3.141", 23)), create_additions: true).to_s }
        res
        "#,
    );
}
