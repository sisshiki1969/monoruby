extern crate monoruby;
use monoruby::tests::*;

// `Digest` is CRuby's ext/digest built against the C API layer, installed
// as CRuby lays it out (`digest.so` plus `digest/{md5,sha1,sha2,rmd160,
// bubblebabble}.so`).
//
// #2334: the parts of the library CRuby's ext/digest has and the old
// Ruby implementation lacked — `Digest.hexencode`, bubblebabble, RMD160,
// `#==` with a `to_str` object, `#size`, the abstract-method errors — and
// the feature names `require` records.
#[test]
fn digest_library_matches_cruby() {
    run_test_once(
        r##"
        require "digest"
        r = []
        r << Digest.hexencode("\x01\xab") << Digest::VERSION
        require "digest/bubblebabble"
        r << Digest.bubblebabble("abc") << Digest::SHA1.bubblebabble("abc") << Digest::MD5.new.update("a").bubblebabble
        require "digest/rmd160"
        r << Digest::RMD160.hexdigest("abc") << Digest::RMD160.new.block_length
        o = Object.new; def o.to_str = Digest::MD5.hexdigest("")
        r << (Digest::MD5.new == o) << (Digest::MD5.new == Digest::MD5.new) << (Digest::MD5.new == 1)
        r << (Digest::MD5.instance_method(:size) == Digest::MD5.instance_method(:length))
        c = Class.new { include Digest::Instance }
        %i[update finish reset block_length].each do |m|
          r << (begin; c.new.__send__(m, *([""] if m == :update)); rescue => e; [e.class, e.message.sub(/0x\h+/, "")]; end)
        end
        r << (begin; c.new << "a"; rescue => e; e.class; end)
        r << (begin; Digest::Base.new; rescue NotImplementedError => e; e.message; end)
        r << (begin; Class.new(Digest::Base).new; rescue => e; [e.class, e.message]; end)
        d = Digest::SHA256.new; d << "a"; e = d.dup; e << "b"
        r << d.hexdigest << e.hexdigest << d.inspect << d.size << d.hexdigest!.size << d.to_s
        r << Digest::SHA512.new.update("x" * 1000).digest.unpack1("H*")
        r << Digest::SHA2.new(384).inspect << Digest::SHA2.new.block_length
        # The shared-object suffix is the platform's (`.bundle` on macOS).
        r << $LOADED_FEATURES.grep(%r{digest}).map { |f| f[%r{digest.*}].sub(/\.(bundle|dylib)\z/, ".so") }
        r << $LOAD_PATH.resolve_feature_path("digest/md5").first
        r
        "##,
    );
}

// SHA-2 runs on libcrypto's `SHA256_*` / `SHA512_*` when the build found
// an OpenSSL (`sha2ossl.h`), on the bundled sha2.c otherwise: lengths
// around the block and padding boundaries, a copy taken mid-stream, and
// `hexdigest!` resetting the state.
#[test]
fn digest_sha2_block_boundaries() {
    run_test_once(
        r##"
        require "digest"
        r = []
        [Digest::SHA256, Digest::SHA384, Digest::SHA512].each do |k|
          [0, 1, 55, 56, 63, 64, 111, 112, 127, 128, 1000, 20000].each do |n|
            s = (0...n).map { |i| (i * 7 % 256).chr }.join
            d = k.new
            d << s[0, n / 3]
            e = d.dup
            d << s[n / 3..]
            e << "x"
            r << k.hexdigest(s)[0, 16] << d.hexdigest[0, 16] << e.hexdigest[0, 16] << d.hexdigest![0, 16] << d.hexdigest[0, 16]
          end
          r << k.new.block_length << k.new.digest_length << k.base64digest("abc")
        end
        r
        "##,
    );
}
