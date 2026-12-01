extern crate monoruby;
use monoruby::tests::*;

// `Zlib::Deflate` / `Zlib::Inflate` are CRuby's zlib.c over the bundled zlib (libz-sys), so
// the compressed bytes must be exactly what CRuby's zlib.so produces for the
// same level / strategy / window (the oracle holds CRuby's answer). The
// streams are summarised as [bytesize, crc32, leading bytes] to keep the
// snapshot small; a mismatch in any of them means a different bit stream.

#[test]
fn deflate_bytes_match_zlib_for_every_level_and_strategy() {
    run_test_once(
        r#"
        require "zlib"
        # Deterministic, mildly compressible input: prose with repeats plus a
        # pseudo-random tail (an LCG, so both sides agree byte for byte).
        prose = ("The quick brown fox jumps over the lazy dog. " * 40) +
                ("Pack my box with five dozen liquor jugs. " * 25) +
                (1..300).map { |i| "line #{i}: value=#{i * 7919 % 1000}\n" }.join
        x = 12345
        noise = Array.new(4000) { x = (x * 1103515245 + 12345) & 0x7fffffff; (x >> 16) & 0xff }.pack("C*")
        data = (prose + noise + prose).b
        sig = ->(z) { [z.bytesize, Zlib.crc32(z), z.byteslice(0, 12).unpack("C*")] }
        r = {}
        (0..9).each { |lv| r["level#{lv}"] = sig.(Zlib::Deflate.deflate(data, lv)) }
        r["default"] = sig.(Zlib::Deflate.deflate(data))
        [Zlib::FILTERED, Zlib::HUFFMAN_ONLY, Zlib::RLE, Zlib::FIXED].each do |st|
          d = Zlib::Deflate.new(6, Zlib::MAX_WBITS, Zlib::DEF_MEM_LEVEL, st)
          r["strategy#{st}"] = sig.(d.deflate(data, Zlib::FINISH))
          d.close
        end
        # Window / memory variants and the raw / gzip wrappers.
        r["w12m6"] = sig.(Zlib::Deflate.new(9, 12, 6).deflate(data, Zlib::FINISH))
        r["raw"] = sig.(Zlib::Deflate.new(6, -Zlib::MAX_WBITS).deflate(data, Zlib::FINISH))
        r["gzip"] = sig.(Zlib::Deflate.new(6, Zlib::MAX_WBITS + 16).deflate(data, Zlib::FINISH))
        # Chunked feeding with NO_FLUSH yields the same stream as one shot.
        d = Zlib::Deflate.new(9, Zlib::MAX_WBITS, 6)
        chunked = "".b
        data.bytes.each_slice(1000) { |c| chunked << d.deflate(c.pack("C*")) }
        chunked << d.finish
        d.close
        r["chunked==oneshot"] = chunked == Zlib::Deflate.deflate(data, 9)
        # SYNC_FLUSH / FULL_FLUSH mid-stream.
        d = Zlib::Deflate.new(6)
        s = d.deflate(data.byteslice(0, 3000), Zlib::SYNC_FLUSH)
        s << d.deflate(data.byteslice(3000, 3000), Zlib::FULL_FLUSH)
        s << d.deflate(data.byteslice(6000..), Zlib::FINISH)
        r["flushes"] = sig.(s)
        r["flushes_roundtrip"] = Zlib::Inflate.inflate(s) == data
        # Every stream inflates back to the input.
        r["roundtrip"] = (0..9).all? { |lv| Zlib::Inflate.inflate(Zlib::Deflate.deflate(data, lv)) == data }
        r["raw_roundtrip"] = Zlib::Inflate.new(-Zlib::MAX_WBITS).inflate(Zlib::Deflate.new(6, -Zlib::MAX_WBITS).deflate(data, Zlib::FINISH)) == data
        r["auto_roundtrip"] = Zlib::Inflate.new(Zlib::MAX_WBITS + 32).inflate(Zlib::Deflate.new(6, Zlib::MAX_WBITS + 16).deflate(data, Zlib::FINISH)) == data
        r
        "#,
    );
}

// Stored-block deflate. `run_tests` spawns the host CRuby for each
// expression. Each `run_test_error` after it builds a fresh interpreter in
// the same process and requires zlib again, so this is also where one
// process maps a C-API extension for a second interpreter
// (`ext::claim_capi_instance`).

#[test]
fn zlib_deflate_stored() {
    // Up to one stored block the NO_COMPRESSION output is
    // byte-identical to CRuby's. Past that the split point moved
    // between zlib 1.3 and 1.3.1 (`deflate_stored` keeps a few more
    // bytes back), and which one the host CRuby links varies, so from
    // 65530 bytes on only the framing, the trailer and the round trip
    // are compared. The other levels differ in the header's FLEVEL
    // bits alone, which is all a stored stream can carry of them.
    run_tests(&[
        r#"require "zlib"; [0, 1, 5, 100, 65529].map { |n| s = "x" * n; d = Zlib::Deflate.deflate(s, 0); [d.bytesize, d.encoding.name, d[0, 7].unpack("C*"), d[-4..].unpack("C*"), Zlib::Inflate.inflate(d) == s] }"#,
        r#"require "zlib"; [65530, 65531, 65532, 70000, 200000].map { |n| s = "x" * n; d = Zlib::Deflate.deflate(s, 0); [d.encoding.name, d[0, 2].unpack("C*"), d[-4..].unpack("C*"), Zlib::Inflate.inflate(d) == s] }"#,
        r#"require "zlib"; s = (0..255).map(&:chr).join * 3; d = Zlib::Deflate.deflate(s, Zlib::NO_COMPRESSION); [d == Zlib::Deflate.deflate(s, 0), Zlib::Inflate.inflate(d) == s.b, Zlib::Inflate.inflate(d).encoding.name]"#,
        r#"require "zlib"; [-1, 0, 1, 2, 5, 6, 7, 9, nil].map { |l| d = l.nil? ? Zlib::Deflate.deflate("abc") : Zlib::Deflate.deflate("abc", l); [d[0, 2].unpack("C*"), Zlib::Inflate.inflate(d)] }"#,
        r#"require "zlib"; d = Zlib::Deflate.new(Zlib::NO_COMPRESSION); d << "abc"; r = [d.finished?, d.total_in]; d << "def"; out = d.finish; r << d.finished? << d.total_out; d.close; r << d.closed?; [out.unpack("C*"), r]"#,
        r#"require "zlib"; d = Zlib::Deflate.new(0); out = d.deflate("hello", Zlib::FINISH); [out.unpack("C*"), Zlib::Inflate.inflate(out)]"#,
        r#"require "zlib"; o = Object.new; def o.to_str; "abc"; end; Zlib::Inflate.inflate(Zlib::Deflate.deflate(o, 0))"#,
    ]);
    run_test_error(r#"require "zlib"; Zlib::Deflate.deflate("abc", 10)"#);
    run_test_error(r#"require "zlib"; Zlib::Deflate.deflate("abc", -2)"#);
    run_test_error(r#"require "zlib"; Zlib::Deflate.deflate(nil)"#);
    run_test_error(r#"require "zlib"; Zlib::Deflate.deflate(123)"#);
    // A closed stream answers nothing but `closed?`.
    run_test_error(r#"require "zlib"; d = Zlib::Deflate.new; d.close; d.finished?"#);
    run_test_error(r#"require "zlib"; d = Zlib::Deflate.new; d.close; d << "x""#);
}
