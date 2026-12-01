extern crate monoruby;
use monoruby::tests::*;

// `OpenSSL::Digest`, `OpenSSL::HMAC`, `OpenSSL::PKCS5.pbkdf2_hmac` and
// `OpenSSL::KDF` (CRuby's ext/openssl over the system OpenSSL, with
// `OpenSSL::Digest` under `Digest::Class` of CRuby's ext/digest) answer byte for
// byte what CRuby's openssl does (Rails signs cookies and derives keys
// through them).

#[test]
fn openssl_digest_hmac_and_kdf_match_cruby() {
    run_test_once(
        r##"
        require "openssl"
        r = []
        r << OpenSSL::Digest.ancestors.first(3).map(&:to_s) << OpenSSL::Digest::SHA256.superclass.to_s
        r << OpenSSL::Digest::SHA256.hexdigest("abc") << OpenSSL::Digest.new("sha256").name
        r << OpenSSL::Digest.new("SHA-256").hexdigest("abc") << OpenSSL::Digest::SHA256.new("abc").hexdigest
        r << [OpenSSL::Digest::SHA256.new.block_length, OpenSSL::Digest::SHA256.new.digest_length]
        r << OpenSSL::Digest.digest("SHA256", "abc").bytesize << OpenSSL::Digest.hexdigest("MD5", "abc")
        r << OpenSSL::Digest::MD5.base64digest("a") << OpenSSL::Digest.base64digest("SHA1", "abc")
        r << OpenSSL::Digest::SHA512.hexdigest("x") << OpenSSL::Digest::SHA384.hexdigest("x") << OpenSSL::Digest::SHA1.hexdigest("x")
        d = OpenSSL::Digest::SHA1.new; d << "ab"; e = d.dup; e << "c"
        r << d.hexdigest << e.hexdigest << d.reset.update("abc").hexdigest
        r << (begin; OpenSSL::Digest.new("nope"); rescue OpenSSL::Digest::DigestError => e; e.class.to_s; end)
        r << OpenSSL::HMAC.hexdigest("SHA256", "key", "data")
        r << OpenSSL::HMAC.hexdigest(OpenSSL::Digest::SHA256.new, "key" * 30, "data")
        r << OpenSSL::HMAC.digest("SHA1", "k", "d").bytesize
        r << (begin; OpenSSL::HMAC.hexdigest(OpenSSL::Digest::SHA1, "k", "d"); rescue TypeError => e; e.message; end)
        r << OpenSSL::HMAC.new("key", "SHA256").update("da").update("ta").hexdigest
        r << OpenSSL::HMAC.base64digest("SHA256", "key", "data")
        h = OpenSSL::HMAC.new("k", "SHA256"); h << "z"
        r << h.reset.hexdigest << (h.to_s == h.hexdigest) << (h == OpenSSL::HMAC.new("k", "SHA256"))
        r << OpenSSL::PKCS5.pbkdf2_hmac("pass", "salt", 1000, 32, "SHA256").unpack1("H*")
        r << OpenSSL::PKCS5.pbkdf2_hmac_sha1("p", "s", 3, 20).unpack1("H*")
        r << OpenSSL::KDF.pbkdf2_hmac("pass", salt: "salt", iterations: 2, length: 50, hash: "SHA1").unpack1("H*")
        r << OpenSSL::KDF.hkdf("ikm", salt: "s", info: "i", length: 42, hash: "SHA256").unpack1("H*")
        r << OpenSSL.fixed_length_secure_compare("ab", "ab") << OpenSSL.secure_compare("a", "b")
        r
        "##,
    );
}

// HMAC's key-length boundaries: HMAC hashes a key longer than the block
// and zero-pads a shorter one.
#[test]
fn openssl_hmac_key_lengths_match_cruby() {
    run_test_once(
        r##"
        require "openssl"
        r = []
        %w[MD5 SHA1 SHA256 SHA384 SHA512].each do |algo|
          block = OpenSSL::Digest.new(algo).block_length
          ["", "k", "a" * (block - 1), "a" * block, "a" * (block + 1), "a" * 200, "\xff\x00\x01".b].each do |key|
            ["", "abc", "\x00\xff".b, "x" * 1000].each do |data|
              r << OpenSSL::HMAC.hexdigest(algo, key, data)
            end
          end
        end
        r << OpenSSL::HMAC.hexdigest("sha-256", "k", "d")
        r << OpenSSL::HMAC.hexdigest("sha256", "k", "d")
        r << OpenSSL::HMAC.digest("SHA256", "k", "d").encoding.to_s
        r
        "##,
    );
}

// PBKDF2 against the RFC 6070 vectors plus the shapes Rails asks for.
#[test]
fn openssl_pbkdf2_matches_cruby() {
    run_test_once(
        r##"
        require "openssl"
        r = []
        [
          ["password", "salt", 1, 20, "SHA1"],
          ["password", "salt", 2, 20, "SHA1"],
          ["password", "salt", 4096, 20, "SHA1"],
          ["passwordPASSWORDpassword", "saltSALTsaltSALTsaltSALTsaltSALTsalt", 4096, 25, "SHA1"],
          ["pass\0word", "sa\0lt", 4096, 16, "SHA1"],
          ["password", "salt", 1, 32, "SHA256"],
          ["password", "salt", 1000, 64, "SHA256"],
          ["p", "s", 10, 0, "SHA256"],
          ["p", "s", 10, 1, "SHA512"],
          ["p", "s", 10, 100, "MD5"],
          ["", "", 5, 16, "SHA256"],
        ].each do |pass, salt, iter, len, algo|
          d = OpenSSL::PKCS5.pbkdf2_hmac(pass, salt, iter, len, algo)
          r << [d.unpack1("H*"), d.bytesize, d.encoding.to_s]
        end
        r << OpenSSL::PKCS5.pbkdf2_hmac("p", "s", 5, 20, OpenSSL::Digest.new("SHA1")).unpack1("H*")
        r << OpenSSL::KDF.hkdf("ikm", salt: "", info: "", length: 16, hash: "SHA1").unpack1("H*")
        r
        "##,
    );
}

// `Digest` itself (CRuby's ext/digest, built against the C API layer).
#[test]
fn digest_matches_cruby() {
    run_tests(&[
        r#"require 'digest'; Digest::MD5.hexdigest("The quick brown fox jumps over the lazy dog")"#,
        r#"require 'digest'; Digest::MD5.hexdigest("")"#,
        r#"require 'digest/md5'; Digest::MD5.hexdigest("abc")"#,
        r#"require 'digest/sha1'; Digest::SHA1.hexdigest("abc")"#,
        r#"require 'digest/sha2'; Digest::SHA256.hexdigest("abc")"#,
        r#"require 'digest/sha2'; Digest::SHA384.hexdigest("abc")"#,
        r#"require 'digest/sha2'; Digest::SHA512.hexdigest("abc")"#,
        // Digest::Instance#new: a fresh digest of the same kind.
        r#"require 'digest/sha2'; d = Digest::SHA256.new; d << "abc"; [d.new.hexdigest == Digest::SHA256.hexdigest(""), d.hexdigest == Digest::SHA256.hexdigest("abc"), d.new.class]"#,
        r#"require 'openssl'; d = OpenSSL::Digest.new("SHA256"); d << "abc"; [d.new.hexdigest == OpenSSL::Digest::SHA256.hexdigest(""), d.hexdigest == OpenSSL::Digest::SHA256.hexdigest("abc"), d.new.name]"#,
        // const_missing autoload (SHA256 referenced via Digest:: only)
        r#"require 'digest'; Digest.const_get(:SHA256).hexdigest("abc")"#,
        // streaming via update / <<
        r#"require 'digest'; Digest::SHA256.new.update("ab").update("c").hexdigest"#,
        r#"require 'digest'; d = Digest::MD5.new; d << "a"; d << "bc"; d.hexdigest"#,
        // binary digest length, base64, metadata
        r#"require 'digest'; Digest::SHA256.digest("abc").length"#,
        r#"require 'digest'; Digest::MD5.base64digest("abc")"#,
        r#"require 'digest'; Digest::SHA512.new.digest_length"#,
        r#"require 'digest'; Digest::SHA1.new.block_length"#,
        // SHA2 bit-length wrapper
        r#"require 'digest/sha2'; Digest::SHA2.new(512).update("abc").hexdigest"#,
    ]);
}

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
