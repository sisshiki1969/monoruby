//! Tests that need a third-party gem installed for the host CRuby.
//!
//! Each one runs the same Ruby under monoruby and under CRuby — where
//! the gem's real C extension answers — and requires the two to agree.
//! That is what pins monoruby's stand-in (`gem/<name>/<name>.rb` over a
//! `String.__*` primitive, or a dynamically loaded extension) to the
//! thing it stands in for.
//!
//! They live in one crate, as modules of one test target, because each
//! `tests/*.rs` is a crate of its own and links the interpreter into its
//! own binary: as ten files they cost ten copies. They are separate from
//! the interpreter's own tests because they are the only ones whose
//! prerequisite is `gem install` — see this crate's `Cargo.toml`.

mod bcrypt;
mod coolio;
mod ffi;
mod hexapdf_output;
mod markly;
mod msgpack;
mod nokogiri;
mod ruby_bench_outputs;
mod strptime;
mod yajl;
mod zstd;

/// Builds, once per test process, the monoruby counterpart of the C
/// extension of the host gem that `feature` loads.
///
/// msgpack, yajl-ruby and strptime have no stand-in: a `require` that
/// reaches a host gem's CRuby-built extension rebuilds the gem's sources
/// against the C API layer (`stdlib/monoruby_hooks/host_extension.rb`,
/// cached in monoruby's gem home). The in-process harness cannot run
/// that build itself — rubygems would run `extconf.rb` with `Gem.ruby`,
/// which is the test executable — so the real binary does it first and
/// the tests then load the cached library. A failed build shows up as
/// the tests' own `LoadError`.
pub(crate) fn prebuild_host_extension(feature: &'static str) {
    use std::collections::HashSet;
    use std::sync::Mutex;
    static BUILT: Mutex<Option<HashSet<&'static str>>> = Mutex::new(None);
    let mut built = BUILT.lock().unwrap_or_else(|e| e.into_inner());
    if !built.get_or_insert_with(HashSet::new).insert(feature) {
        return;
    }
    let out = std::process::Command::new(env!("CARGO_BIN_FILE_MONORUBY_monoruby"))
        .args(["-e", &format!("require {feature:?}")])
        .output()
        .expect("failed to run monoruby");
    if !out.status.success() {
        eprintln!(
            "building the {feature} extension failed:\n{}",
            String::from_utf8_lossy(&out.stderr)
        );
    }
}
