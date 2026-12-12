#ifndef SHA2OSSL_H_INCLUDED
#define SHA2OSSL_H_INCLUDED

/*
 * SHA-256/384/512 over the system OpenSSL's libcrypto: the digest gem's
 * own sha2ossl.h of before 3.1 (CRuby 2.x), which `sha2init.c` includes
 * when `SHA2_USE_OPENSSL` is defined. monoruby's build.rs defines it when
 * it finds an OpenSSL and falls back to the bundled sha2.c otherwise.
 * The low-level SHA*_Init / Update / Final are deprecated in OpenSSL 3
 * but present, and run libcrypto's assembly (SHA-NI, AVX2).
 */

#define OPENSSL_SUPPRESS_DEPRECATED 1

#include <stddef.h>
#include <openssl/sha.h>

#define SHA256_BLOCK_LENGTH	SHA256_CBLOCK
#define SHA384_BLOCK_LENGTH	SHA512_CBLOCK
#define SHA512_BLOCK_LENGTH	SHA512_CBLOCK

typedef SHA512_CTX SHA384_CTX;

#undef SHA256_Finish
#undef SHA384_Finish
#undef SHA512_Finish
#define SHA256_Finish rb_digest_SHA256_finish
#define SHA384_Finish rb_digest_SHA384_finish
#define SHA512_Finish rb_digest_SHA512_finish
static DEFINE_FINISH_FUNC_FROM_FINAL(SHA256)
static DEFINE_FINISH_FUNC_FROM_FINAL(SHA384)
static DEFINE_FINISH_FUNC_FROM_FINAL(SHA512)

#endif
