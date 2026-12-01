# ext/digest from CRuby, built against the C API layer

`digest.c`, `digest.h`, `defs.h` and the `md5/`, `sha1/`, `sha2/`,
`rmd160/` and `bubblebabble/` sources are CRuby 4.0.9's `ext/digest`
(the digest gem 3.2.1), unmodified. The CommonCrypto variants
(`*cc.h`) are left out: every target builds the bundled C
implementations (extconf.rb's `--with-bundled-<name>`), which answer the
same bytes.

`monoruby/build.rs` (`build_capi_extensions`) compiles them against
`monoruby_capi/include`, links the layer's archives in, and installs
them as CRuby lays them out: `<install root>/ext/digest.so` and
`<install root>/ext/digest/{md5,sha1,sha2,rmd160,bubblebabble}.so`
(`.dylib` on macOS), where `require "digest.so"` / `require
"digest/md5"` find them (`ext::find_extension`). The Ruby half is CRuby's
too: `monoruby/stdlib/digest.rb`, `digest/version.rb`, `digest/loader.rb`
(`ext/digest/lib/`), `digest/sha2.rb` and `digest/sha2/loader.rb`
(`ext/digest/sha2/lib/`). See `doc/c_api.md` §3.29.

To update: copy the same files from a newer CRuby and run the specs
(`spec/ruby/library/digest`, `library/openssl`) and
`cargo test --test integration openssl_digest`.

The sources are distributed under CRuby's terms: the Ruby License
(`COPYING`) or the 2-clause BSD License (`BSDL`), both reproduced here.
