# ext/psych from the psych gem, built against the C API layer

`psych.c`, `psych_emitter.c`, `psych_parser.c`, `psych_to_ruby.c`,
`psych_yaml_tree.c` and their headers are the psych gem 5.3.1's
`ext/psych` (the version CRuby 4.0.9 bundles), unmodified; `LICENSE` is
the gem's (MIT).

`yaml.h` and `yaml/` are libyaml 0.2.5 (`include/yaml.h`, and `src/*.c`
with `src/yaml_private.h`), the C library psych is written against and
the release CRuby's psych links, unmodified; `yaml/License` is
libyaml's (MIT). It is compiled into the extension itself, so monoruby
needs no host libyaml. libyaml's own build only adds the version
macros a `config.h` would carry; `build.rs` passes them as `-D`.

`monoruby/build.rs` (`build_capi_extensions`) compiles both against
`monoruby_capi/include`, links the layer's archives in, and installs the
result as `<install root>/ext/psych.so` (`.bundle` on macOS), where
`require 'psych.so'` -- from `monoruby/gem/psych.rb`, the gem's own
`lib/psych.rb` -- finds it. The gem's Ruby half is vendored unmodified
under `monoruby/gem/psych/`. See `doc/c_api.md` §3.30.

To update: copy the same files from a newer psych gem (and libyaml
release), re-vendor the gem's `lib/` to match, and run
`cargo test --test integration psych yaml_scalars`.
