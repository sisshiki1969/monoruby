use std::collections::hash_map::DefaultHasher;
use std::hash::Hasher;
use std::path::{Path, PathBuf};
use std::process::Command;
use std::{fs, io};

/// The host `ruby` whose `RUBY_PLATFORM` is baked: the one closest to
/// the vendored pin, chosen by `host_ruby::find` exactly as the runtime
/// probe and the test harness choose theirs. `None` when no suitable
/// Ruby is found. The build never *requires* this: it is consulted only
/// to recover the host `RUBY_PLATFORM` (best effort), and everything
/// else is derived from the checked-in vendored snapshot.
fn find_ruby() -> Option<String> {
    host_ruby::find(host_ruby::pinned_version(), None).map(|r| r.path)
}

fn main() {
    // `cfg(coverage)` is set by cargo-llvm-cov on an instrumented build
    // (`executor::terminate_with_signal` flushes the profile under it);
    // declare it so the unexpected-cfg lint knows it.
    println!("cargo::rustc-check-cfg=cfg(coverage)");
    // The JIT is always compiled in (the `--no-jit` runtime flag disables it
    // at run time; there is no build-time switch). The front-end
    // (bytecode→TraceIR→AsmIR) and arch backends are selected purely by
    // `target_arch`: x86-64 emits via `monoasm!` (plus the builtins inline
    // generators), aarch64 uses its own AsmIR→A64 lowering
    // (`asmir/compile_stub.rs`, gated by `target_arch = "aarch64"`), where
    // inlined methods fall back to a plain call and the lowering deopts to the
    // VM on anything not yet supported (see doc/aarch64-jitgen-plan.md).
    //
    // Host-Ruby decoupling: this build script no longer shells out to a host
    // `ruby` for `$LOAD_PATH`, `Gem.paths.path`, or `RUBY_VERSION`. The
    // pure-Ruby stdlib + default gems are vendored
    // (`vendor/ruby-stdlib`, copied below), the reported `RUBY_VERSION` is
    // read from that snapshot's pin marker, and host-installed *non-default*
    // gems are discovered at run time by the probe in `ruby_probe.rs`. The
    // result is a reproducible, host-independent build: `cargo build`
    // succeeds identically whether or not a host Ruby is present.

    // Top-level state dir. Holds version-independent, host-derived state
    // shared across builds: the runtime probe cache (`library_path` /
    // `gem_path`, written at run time) and human-facing breadcrumbs.
    let lib_path = dirs::home_dir().unwrap().join(".monoruby");

    // The installed stdlib/builtins/stub trees go into a *per-version*
    // subdirectory so concurrent builds, multiple checkouts, and version
    // upgrades never clobber a single shared tree (the previous layout had
    // every build `rm -rf` and repopulate `~/.monoruby/{lib,builtins,stub}`
    // in place, which races a concurrently-running monoruby and lets a
    // stale checkout's binary read another's files). The absolute path is
    // baked into the binary as `MONORUBY_INSTALL_ROOT` and read back at run
    // time (see `globals::install_root`).
    let install_root = lib_path.join(format!("v{}", env!("CARGO_PKG_VERSION")));
    println!(
        "cargo:rustc-env=MONORUBY_INSTALL_ROOT={}",
        install_root.display()
    );

    // The install is staged in a private directory and swapped into place at
    // the end, so a concurrently-running monoruby observes either the old
    // complete tree or the new one — never a half-copied directory. The pid
    // keeps concurrent builders' staging dirs distinct.
    let staging = lib_path.join(format!(".staging-{}", std::process::id()));
    let staging_lib = staging.join("lib");
    let staging_builtins = staging.join("builtins");
    // `stub` holds *only* monoruby's own C-extension replacement stubs
    // (the `stdlib/` and `gem/` trees). The require resolver
    // (`search_lib`) pins this directory ahead of `$LOAD_PATH` so those
    // stubs win even after rubygems/bundler activates a host gem and
    // unshifts its lib dir to the front of `$LOAD_PATH`. It deliberately
    // excludes the vendored CRuby snapshot (bundler / rubygems), whose
    // code version must stay in lockstep with the activated gem spec.
    let staging_stub = staging.join("stub");
    // Order matters: the checked-in CRuby stdlib snapshot is laid down
    // first, then monoruby's own builtins/stdlib/gem stubs overwrite any
    // name clash so monoruby's host-independent implementations of
    // C-extension-backed libraries stay authoritative. No `ruby` is
    // invoked here — the snapshot is produced offline by
    // bin/vendor-ruby-stdlib, so the build works without CRuby. The
    // `stdlib/` and `gem/` trees are additionally laid down into `stub`
    // (the pinned resolution root; see `search_lib`).
    let sources = [
        (PathBuf::from("vendor/ruby-stdlib"), staging_lib.clone()),
        (PathBuf::from("builtins"), staging_builtins.clone()),
        (PathBuf::from("stdlib"), staging_lib.clone()),
        (PathBuf::from("gem"), staging_lib.clone()),
        (PathBuf::from("stdlib"), staging_stub.clone()),
        (PathBuf::from("gem"), staging_stub.clone()),
        // The CRuby-compatible C API: `ruby.h` and friends plus the ABI
        // header they sit on go to `include/`, the layer's source to
        // `capi/` — what a C extension is compiled against and with
        // (`doc/c_api.md`).
        (PathBuf::from("../monoruby_capi/include"), staging.join("include")),
        (PathBuf::from("../monoruby_ext_sys/include"), staging.join("include")),
        (PathBuf::from("../monoruby_capi/src"), staging.join("capi")),
        // `bin/gem`: the `gem` command, run as `monoruby <root>/bin/gem`.
        (PathBuf::from("bin"), staging.join("bin")),
        // The default gems' specifications (and the few executables they
        // carry), as CRuby's `make install` lays them out under
        // `<rubylibprefix>/gems/<api>/`: what `Gem.default_specifications_dir`
        // falls back to when no host CRuby's is found
        // (`stdlib/rubygems/defaults/operating_system.rb`, #2330).
        (PathBuf::from("vendor/ruby-default-gems"), staging.join("default_gems")),
    ];

    // Re-run when the installed sources change so edits to the vendored
    // stdlib or monoruby's stubs reinstall on the next build.
    for (src, _) in &sources {
        println!("cargo:rerun-if-changed={}", src.display());
    }
    // The reported Ruby language level is baked from the vendored snapshot's
    // pin marker; re-run when it changes so MONORUBY_RUBY_VERSION stays in
    // lockstep with the stdlib that actually ships.
    let ruby_version_file = PathBuf::from("vendor/ruby-stdlib/.ruby-version");
    println!("cargo:rerun-if-changed={}", ruby_version_file.display());
    // Self-heal: track the install root's stamp file. If the user deletes
    // the install root (or all of ~/.monoruby), the stamp disappears, Cargo
    // sees a tracked input change and re-runs this script, repopulating it.
    let stamp = install_root.join(".build-stamp");
    println!("cargo:rerun-if-changed={}", stamp.display());
    // The extensions have their own stamp, tracked for the same reason:
    // `ext/` is written by `install_extensions` rather than staged with
    // the Ruby trees, so deleting it has to re-run this script too.
    println!(
        "cargo:rerun-if-changed={}",
        install_root.join("ext").join(".build-stamp").display()
    );
    // Whether this build put the extensions in the install root — it does
    // not when cross-compiling (see `install_extensions`). Emitted here,
    // before any early return, because every run of this script has to
    // print the whole of its output. `tests/relocatable_install.rs` reads
    // it to tell "the install is missing its extensions" (a regression)
    // from "this build never installed any" (a cross build, where
    // bin/test-aarch64 builds them next to the binary instead).
    println!(
        "cargo:rustc-env=MONORUBY_EXT_INSTALLED={}",
        if cross_compiling() { "0" } else { "1" }
    );

    fs::create_dir_all(&lib_path).unwrap();
    // Start from a clean staging tree (a stale one may linger if a previous
    // build with the same pid crashed mid-install).
    if staging.exists() {
        fs::remove_dir_all(&staging).unwrap();
    }
    for dir in [&staging_lib, &staging_builtins, &staging_stub] {
        fs::create_dir_all(dir).unwrap();
    }

    // Bake the reported Ruby language level from the vendored snapshot's
    // pin marker (`bin/vendor-ruby-stdlib` writes `.ruby-version`) instead
    // of from whatever host `ruby` happens to be on PATH. This keeps the
    // value deterministic and host-independent: the version monoruby
    // reports always matches the stdlib it actually ships. Differential
    // tests should run against a host CRuby of the same pin. When the
    // marker is missing the runtime falls back to its compiled-in default,
    // so the build still succeeds.
    match fs::read_to_string(&ruby_version_file) {
        Ok(s) => {
            let ver = s.trim();
            if !ver.is_empty() {
                println!("cargo:rustc-env=MONORUBY_RUBY_VERSION={ver}");
                // Human-facing breadcrumb of the pin this build reports;
                // the runtime reads the baked-in env var, not this file.
                let _ = fs::write(lib_path.join("ruby_version"), ver);
            }
        }
        Err(_) => {
            println!(
                "cargo:warning=vendored {} missing; RUBY_VERSION falls back \
                 to the compiled-in default",
                ruby_version_file.display()
            );
        }
    }

    // The commit this binary was built from, reported by `-v` /
    // `RUBY_DESCRIPTION` and as `RUBY_REVISION` (CRuby's convention).
    // Best effort: a build from a source tree without git (e.g. a crate
    // tarball) simply omits it.
    emit_git_revision();

    // Best-effort host `RUBY_PLATFORM`. This is the *only* place the build
    // still consults a host `ruby`, and it is purely additive: when no
    // suitable host Ruby is present the runtime derives the platform from a
    // `cfg!`-based default (see `globals::ruby_platform`). Its sole purpose
    // is to recover the macOS Darwin major version (e.g. `arm64-darwin23`),
    // which rubygems keys each gem's built-extension directory on
    // (`extensions/<arch>/<api>/<gem>`); the `cfg!` default omits it. On
    // Linux the `cfg!` default already equals the host string, so a missing
    // host Ruby costs nothing there.
    let mut probed_platform = None;
    if let Some(ruby) = find_ruby()
        && let Ok(output) = Command::new(&ruby)
            .args(["-e", "print(RUBY_PLATFORM)"])
            .output()
        && output.status.success()
    {
        let plat = String::from_utf8_lossy(&output.stdout);
        let plat = plat.trim();
        if !plat.is_empty() {
            println!("cargo:rustc-env=MONORUBY_RUBY_PLATFORM={plat}");
            // Human-facing breadcrumb (mirrors ruby_version above); the
            // runtime reads the baked-in env var, not this file.
            let _ = fs::write(lib_path.join("ruby_platform"), plat);
            probed_platform = Some(plat.to_string());
        }
    }

    for (src, dst) in &sources {
        copy_dir_all(src, dst).unwrap();
    }
    install_platform_header(&staging.join("include"), probed_platform.as_deref());
    install_cruby_header_names(&staging.join("include"));
    // CRuby installs ext/digest's header as `ruby/digest.h`, the API a
    // C extension implements a `Digest::Base` algorithm against (#2393).
    fs::copy(
        "../monoruby_capi/ext/digest/digest.h",
        staging.join("include/ruby/digest.h"),
    )
    .unwrap();
    build_capi_archive(&staging.join("capi"));
    build_capi_stubs_archive(&staging.join("capi"));
    build_capi_extensions(&staging.join("capi"));

    // Content-address the staged tree. When the installed root already
    // holds *identical* content (the common case: rebuilding the same
    // sources under different cargo feature sets, worktrees of the same
    // revision, `cargo test` after `cargo build`, …), skip the swap
    // entirely. A running monoruby resolves the install root file-by-file
    // during startup, so an unnecessary swap is not harmless: the old
    // tree vanishes mid-`require` sequence and the process dies with a
    // spurious LoadError. The stamp stores this hash; it is only
    // rewritten on a real install, so the skip path leaves the tracked
    // stamp untouched and Cargo's fingerprint stable.
    let mut hasher = DefaultHasher::new();
    hash_tree(&staging, &mut hasher).unwrap();
    let tree_stamp = format!("{}:{:016x}", env!("CARGO_PKG_VERSION"), hasher.finish());
    if fs::read_to_string(&stamp).map(|s| s == tree_stamp).unwrap_or(false) {
        let _ = fs::remove_dir_all(&staging);
        // The Ruby trees are already current, but the extensions are
        // Cargo's artifacts rather than ours and may be newer than the
        // copies in `ext/` — install them before taking the skip.
        install_extensions(&install_root);
        return;
    }

    // Swap the fully-staged tree into the versioned install root. `rename`
    // is atomic within a filesystem, so a concurrent reader sees either the
    // prior complete tree or the new one. The prior tree is moved aside
    // with a rename (not deleted in place): the unavailability window for a
    // concurrent reader shrinks to the instant between the two renames
    // instead of a full recursive delete. If the swap races another builder
    // installing the same versioned tree, tolerate the "already present"
    // outcome rather than panicking.
    // `ext/` is not ours: `bin/install` puts the dynamically loaded
    // extensions there after `cargo install` (see `ext::search_dirs`). Carry
    // it over into the new tree, or every reinstall of the Ruby sources
    // would leave the installed binary without `psych.so`,
    // `sqlite3_native.so`, … It is moved in only after the tree was hashed, so
    // it never takes part in the stamp.
    let ext = install_root.join("ext");
    if ext.is_dir() {
        let _ = fs::rename(&ext, staging.join("ext"));
    }
    let trash = lib_path.join(format!(".trash-{}", std::process::id()));
    let _ = fs::remove_dir_all(&trash);
    if install_root.exists() {
        let _ = fs::rename(&install_root, &trash);
    }
    if fs::rename(&staging, &install_root).is_err() {
        // Either a concurrent builder won the swap, or staging and the
        // install root straddle filesystems. Fall back to a copy only if no
        // complete tree is present, then drop staging.
        if !install_root.join(".build-stamp").exists() {
            let _ = copy_dir_all(&staging, &install_root);
        } else if staging.join("ext").is_dir() && !ext.exists() {
            let _ = fs::rename(staging.join("ext"), &ext);
        }
        let _ = fs::remove_dir_all(&staging);
    }
    let _ = fs::remove_dir_all(&trash);

    // Write the stamp last so its presence means a complete install. Its
    // path is tracked above via cargo:rerun-if-changed, so deleting the
    // install root makes the next build re-run this script.
    fs::write(&stamp, tree_stamp).unwrap();

    install_extensions(&install_root);
}

/// Put the dynamically loaded extensions Cargo just built into the
/// install root's `ext/`, where the installed binary looks for them
/// (`ext::search_dirs`).
///
/// They arrive as *artifact dependencies* (`monoruby/Cargo.toml`
/// `[build-dependencies]`): Cargo builds each `cdylib` and names its
/// path in `CARGO_CDYLIB_FILE_<CRATE>`. Copying them here is what makes
/// `cargo install --path monoruby` self-sufficient — it copies only
/// `[[bin]]` targets, so before this an installed monoruby had no
/// `psych_native.so` and could not `require "psych"`, which rubygems
/// does to read any gem's metadata.
///
/// A cross build does not install them: the artifacts are then for the
/// target platform and the install root belongs to the host's binary,
/// which would no longer be able to load them. They go next to the cross
/// binary instead (`target/<triple>/<profile>/`), where it looks first.
fn install_extensions(install_root: &Path) {
    // Cargo names each artifact twice — `CARGO_CDYLIB_FILE_<CRATE>` and
    // its `_<lib name>` suffixed twin — with the same value, so collect
    // the paths and de-duplicate on those rather than on the key's shape
    // (counting underscores in the name would quietly drop an extension
    // crate that has none).
    let mut sources: Vec<(PathBuf, PathBuf)> = std::env::vars()
        .filter(|(key, _)| key.starts_with("CARGO_CDYLIB_FILE_"))
        .filter_map(|(_, path)| {
            let path = PathBuf::from(path);
            let name = PathBuf::from(path.file_name()?);
            Some((path, name))
        })
        .collect();
    // The C extensions built against the C API layer
    // (`build_capi_extensions`) ship the same way.
    sources.extend(capi_extension_files());
    sources.sort();
    sources.dedup();

    if cross_compiling() {
        // Neither kind has a place of its own the cross binary looks in:
        // the C extensions are linked by this script, and an artifact
        // dependency stays under `build/`. Put both next to the binary
        // (`<target dir>/<triple>/<profile>/`, the first directory
        // `ext::search_dirs` names), so that one `cargo build --target`
        // leaves a monoruby that can `require "date"` and `"psych"`.
        let out = PathBuf::from(std::env::var_os("OUT_DIR").unwrap());
        if let Some(dir) = profile_dir(&out) {
            for (src, rel) in sources {
                place_extension(&src, &dir.join(rel));
            }
        }
        return;
    }
    let ext = install_root.join("ext");
    if fs::create_dir_all(&ext).is_err() {
        return;
    }

    let mut installed = vec![];
    for (src, rel) in sources {
        if place_extension(&src, &ext.join(&rel)) {
            installed.push(rel.to_string_lossy().into_owned());
        }
    }
    // Written last, and tracked as an input: deleting `ext/` (or the whole
    // install root) takes the stamp with it, so Cargo re-runs this script
    // and the extensions come back.
    //
    // The profile goes in it because there is one install root per
    // *version*, shared by every build of it, and unlike the Ruby trees
    // these artifacts differ per profile: the last build wins, so a debug
    // `cargo test` leaves debug extensions where a release `bin/install`
    // had put release ones. That is correct but slower, and the stamp is
    // where to look when an installed monoruby is unexpectedly sluggish
    // inside nokogiri or sqlite3. Re-run `bin/install` to put the release
    // ones back.
    installed.sort();
    let profile = std::env::var("PROFILE").unwrap_or_else(|_| "unknown".to_string());
    let _ = fs::write(
        ext.join(".build-stamp"),
        format!("{profile}\n{}", installed.join("\n")),
    );
}

/// Copy the extension `src` to `dst`, creating `dst`'s directory.
///
/// A monoruby running from there may have the old copy open, and Cargo
/// may have hard-linked `dst` to an artifact of its own (a `cargo build
/// -p <extension crate>` does, next to the binary); replacing the
/// directory entry (write beside, rename over) keeps the mapping valid
/// and the artifact untouched where writing in place would not.
fn place_extension(src: &Path, dst: &Path) -> bool {
    let (Some(dir), Some(name)) = (dst.parent(), dst.file_name()) else {
        return false;
    };
    if fs::create_dir_all(dir).is_err() {
        return false;
    }
    let tmp = dir.join(format!(
        ".{}.{}",
        name.to_string_lossy(),
        std::process::id()
    ));
    if fs::copy(src, &tmp).is_err() {
        return false;
    }
    if fs::rename(&tmp, dst).is_err() {
        let _ = fs::remove_file(&tmp);
        return false;
    }
    true
}

/// Compile the C API layer (`monoruby_capi/src/capi.c`) into
/// `<capi dir>/libmonoruby_capi.a`, the archive `RbConfig::CONFIG`'s
/// `LIBRUBYARG` names, so an `extconf.rb` / `gem install` build links the
/// layer into the extension the way one links `libruby` on CRuby
/// (`doc/c_api.md` §3.10; the RbConfig keys are set in
/// `builtins/capi_config.rb`). It is built for the *target* with the C
/// compiler `cc` finds (the same one the vendored C libraries use), so a
/// cross build gets an archive for the target. The archive is never
/// linked into monoruby itself (`cargo_metadata(false)`); it only ships
/// in the install root. A failure to compile it is a warning, not a build
/// failure: the rest of the install stays usable, and the first extension
/// build reports the missing archive.
fn build_capi_archive(capi_dir: &Path) {
    let mut build = cc::Build::new();
    build
        .cargo_metadata(false)
        .cargo_warnings(false)
        .warnings(false)
        .opt_level(2)
        .pic(true)
        .file("../monoruby_capi/src/capi.c")
        .file("../monoruby_capi/src/st.c")
        .include("../monoruby_capi/include")
        .include("../monoruby_ext_sys/include");
    // Every API call reads the layer's thread-local frame pointer, and in
    // a dlopen'ed object the default dialect makes that a __tls_get_addr
    // call each time. TLS descriptors resolve to a static-TLS offset when
    // there is room (the usual case) and keep the dynamic fallback when
    // there is not. aarch64 uses descriptors already.
    if std::env::var("CARGO_CFG_TARGET_ARCH").as_deref() == Ok("x86_64")
        && std::env::var("CARGO_CFG_TARGET_OS").as_deref() == Ok("linux")
    {
        build.flag_if_supported("-mtls-dialect=gnu2");
    }
    match build.try_compile("monoruby_capi") {
        Ok(()) => {
            let out = PathBuf::from(std::env::var_os("OUT_DIR").unwrap())
                .join("libmonoruby_capi.a");
            fs::create_dir_all(capi_dir).unwrap();
            fs::copy(&out, capi_dir.join("libmonoruby_capi.a")).unwrap();
        }
        Err(e) => println!(
            "cargo:warning=libmonoruby_capi.a not built ({e}); \
             C extensions cannot be built with mkmf against this install"
        ),
    }
}

/// Write `include/ruby/monoruby_platform.h`, which `ruby/config.h` reads
/// for `RUBY_PLATFORM`: the string the interpreter reports
/// (`globals::ruby_platform`), so a C extension sees the same platform as
/// Ruby code, the macOS Darwin version included.
fn install_platform_header(include_dir: &Path, probed: Option<&str>) {
    let arch = std::env::var("CARGO_CFG_TARGET_ARCH").unwrap_or_default();
    let os = std::env::var("CARGO_CFG_TARGET_OS").unwrap_or_default();
    let fallback = match (arch.as_str(), os.as_str()) {
        ("aarch64", "macos") => "arm64-darwin",
        ("x86_64", "macos") => "x86_64-darwin",
        ("aarch64", _) => "aarch64-linux",
        _ => "x86_64-linux",
    };
    let platform = probed.unwrap_or(fallback);
    fs::write(
        include_dir.join("ruby/monoruby_platform.h"),
        format!(
            "/* Written by build.rs: RUBY_PLATFORM as this monoruby reports it (ruby/config.h). */\n\
             #define RUBY_PLATFORM \"{platform}\"\n"
        ),
    )
    .unwrap();
}

/// Lay the CRuby public header *names* monoruby has no header of its own
/// for (`monoruby_capi/include/cruby_headers.txt`) into the install's
/// `include/`, each a one-line header that includes `ruby/ruby.h`. An
/// extension's mkmf `depend` file (every gem derived from a CRuby `ext/`
/// ships one) lists them as prerequisites of its objects, and `make`
/// stops on a prerequisite that does not exist. Included directly, each
/// resolves to the whole API, which is where monoruby keeps it.
fn install_cruby_header_names(include_dir: &Path) {
    let list = "../monoruby_capi/include/cruby_headers.txt";
    println!("cargo:rerun-if-changed={list}");
    for name in fs::read_to_string(list).unwrap().lines().map(str::trim) {
        if name.is_empty() || name.starts_with('#') {
            continue;
        }
        let path = include_dir.join(name);
        if path.exists() {
            continue;
        }
        fs::create_dir_all(path.parent().unwrap()).unwrap();
        fs::write(
            &path,
            format!(
                "/* CRuby's {name}: monoruby's C API is all in ruby/ruby.h (doc/c_api.md §3.17). */\n\
                 #include \"ruby/ruby.h\"\n"
            ),
        )
        .unwrap();
    }
}

/// Where `build_capi_extensions` leaves the extensions it links, for
/// `install_extensions` to ship.
fn capi_extensions_dir() -> PathBuf {
    PathBuf::from(std::env::var_os("OUT_DIR").unwrap()).join("capi_ext")
}

/// What `build_capi_extensions` left in `capi_extensions_dir`, each with
/// its path relative to that directory: `digest.so` and, one level down,
/// `digest/md5.so` (`require "digest/md5"`).
fn capi_extension_files() -> Vec<(PathBuf, PathBuf)> {
    let root = capi_extensions_dir();
    let mut files = vec![];
    let Ok(entries) = fs::read_dir(&root) else {
        return files;
    };
    for e in entries.flatten() {
        let path = e.path();
        if path.is_dir() {
            for f in fs::read_dir(&path).into_iter().flatten().flatten() {
                let rel = PathBuf::from(e.file_name()).join(f.file_name());
                files.push((f.path(), rel));
            }
        } else {
            files.push((path, PathBuf::from(e.file_name())));
        }
    }
    files
}

/// Standard-library C extensions taken from CRuby (`monoruby_capi/ext/`,
/// see the README there) and built against the layer the way mkmf would
/// build them -- objects compiled against `monoruby_capi/include`, then
/// linked into a shared object with the layer's archives -- so monoruby
/// ships them as `<install root>/ext/<name>.<DLEXT>`, where `require
/// "<name>"` looks (`ext::find_extension`). Today: `date_core`
/// (`require "date"`, and so `time`, `psych` and rubygems' `gem build`),
/// `stringio` and `zlib` (which rubygems needs to read a `.gem`). `doc/c_api.md` §3.17.
///
/// The `#define`s stand in for the extension's `extconf.rb` probes, for
/// the targets monoruby builds on. Like the layer's archive, a failure to
/// build one is a warning: monoruby stays usable, only that library is
/// missing.
fn build_capi_extensions(capi_dir: &Path) {
    struct Ext {
        name: &'static str,
        dir: &'static str,
        files: &'static [&'static str],
        defines: &'static [&'static str],
        /// Links zlib (`zlib_link`).
        zlib: bool,
        /// Links the system OpenSSL (`openssl_link`); not built without one.
        openssl: bool,
        /// Defines for a build over the system OpenSSL's libcrypto, tried
        /// first when one is found; the extension falls back to the build
        /// without them (its bundled C) when that does not compile or link.
        openssl_variant: &'static [&'static str],
        /// Added to `defines` on Linux / macOS: what `extconf.rb` finds
        /// there, for an extension whose configuration is per platform.
        linux: &'static [&'static str],
        macos: &'static [&'static str],
    }
    const EXTENSIONS: &[Ext] = &[
        Ext {
            name: "date_core",
            dir: "date",
            files: &["date_core.c", "date_parse.c", "date_strftime.c", "date_strptime.c"],
            // `tm_gmtoff` is in every target's `struct tm`.
            defines: &["HAVE_STRUCT_TM_TM_GMTOFF"],
            zlib: false,
            openssl: false,
            openssl_variant: &[],
            linux: &[],
            macos: &[],
        },
        Ext {
            name: "bigdecimal",
            dir: "bigdecimal",
            // `missing.c` includes `missing/dtoa.c`.
            files: &["bigdecimal.c", "missing.c"],
            // What extconf.rb finds on every target monoruby builds for.
            defines: &[
                "HAVE_BUILTIN___BUILTIN_CLZ",
                "HAVE_BUILTIN___BUILTIN_CLZL",
                "HAVE_BUILTIN___BUILTIN_CLZLL",
                "HAVE_FLOAT_H",
                "HAVE_MATH_H",
                "HAVE_STDBOOL_H",
                "HAVE_STDLIB_H",
                "HAVE_RB_COMPLEX_REAL",
                "HAVE_RB_COMPLEX_IMAG",
            ],
            zlib: false,
            openssl: false,
            openssl_variant: &[],
            linux: &[],
            macos: &[],
        },
        Ext {
            name: "stringio",
            dir: "stringio",
            files: &["stringio.c"],
            defines: &[],
            zlib: false,
            openssl: false,
            openssl_variant: &[],
            linux: &[],
            macos: &[],
        },
        // The psych gem 5.3.1's `ext/psych` (what CRuby 4.0.9 bundles) with
        // libyaml 0.2.5 compiled in (`yaml/`, its `yaml.h` next to psych's
        // sources), so no host libyaml is needed. libyaml's own build only
        // adds the version macros a `config.h` would carry.
        Ext {
            name: "psych",
            dir: "psych",
            files: &[
                "psych.c", "psych_emitter.c", "psych_parser.c", "psych_to_ruby.c",
                "psych_yaml_tree.c", "yaml/api.c", "yaml/dumper.c", "yaml/emitter.c",
                "yaml/loader.c", "yaml/parser.c", "yaml/reader.c", "yaml/scanner.c",
                "yaml/writer.c",
            ],
            defines: &[
                "YAML_VERSION_MAJOR=0",
                "YAML_VERSION_MINOR=2",
                "YAML_VERSION_PATCH=5",
                "YAML_VERSION_STRING=\"0.2.5\"",
            ],
            zlib: false,
            openssl: false,
            openssl_variant: &[],
            linux: &[],
            macos: &[],
        },
        Ext {
            name: "zlib",
            dir: "zlib",
            files: &["zlib.c"],
            // What extconf.rb finds in every zlib monoruby links (1.2.9+).
            defines: &[
                "OS_CODE=OS_UNIX",
                "HAVE_CRC32_COMBINE",
                "HAVE_ADLER32_COMBINE",
                "HAVE_TYPE_Z_CRC_T",
                "HAVE_ZLIB_SIZE_T_FUNCS",
            ],
            zlib: true,
            openssl: false,
            openssl_variant: &[],
            linux: &[],
            macos: &[],
        },
        Ext {
            name: "socket",
            dir: "socket",
            files: &[
                "init.c", "constants.c", "basicsocket.c", "socket.c", "ipsocket.c", "tcpsocket.c",
                "tcpserver.c", "sockssocket.c", "udpsocket.c", "unixsocket.c", "unixserver.c",
                "option.c", "ancdata.c", "raddrinfo.c", "ifaddr.c",
            ],
            defines: &[],
            zlib: false,
            openssl: false,
            openssl_variant: &[],
            // `extconf.h` (next to the sources) is what CRuby 4.0.9's
            // extconf.rb finds on Linux (glibc) and on macOS.
            linux: &["_GNU_SOURCE", "RUBY_EXTCONF_H=\"extconf.h\""],
            macos: &["__APPLE_USE_RFC_3542", "RUBY_EXTCONF_H=\"extconf.h\""],
        },
        Ext {
            name: "etc",
            dir: "etc",
            files: &["etc.c"],
            // `extconf.h` (next to the source, with the `constdefs.h` its
            // mkconstants.rb generates) is what CRuby 4.0.9's extconf.rb
            // finds on Linux (glibc) and on macOS. `SYSCONFDIR` is
            // `RbConfig::CONFIG["sysconfdir"]` there; monoruby has no
            // prefix of its own to put an `etc` under.
            defines: &["RUBY_EXTCONF_H=\"extconf.h\"", "SYSCONFDIR=\"/etc\""],
            zlib: false,
            openssl: false,
            openssl_variant: &[],
            // `sched_getaffinity` and `CPU_ALLOC` (`Etc.nprocessors`).
            linux: &["_GNU_SOURCE"],
            macos: &[],
        },
        // CRuby 4.0.9's `ext/cgi/escape` (the cgi gem 0.5.1's), which the
        // vendored `cgi/escape.rb` requires as `cgi/escape.so`.
        Ext {
            name: "cgi/escape",
            dir: "cgi/escape",
            files: &["escape.c"],
            defines: &[],
            zlib: false,
            openssl: false,
            openssl_variant: &[],
            linux: &[],
            macos: &[],
        },
        // CRuby 4.0.9's `ext/digest` (the digest gem 3.2.1): `digest.so`
        // and one extension per algorithm under `digest/`, named as their
        // `require` does (`ext::find_extension`). The algorithms are the
        // bundled C implementations on every target (extconf.rb's
        // `--with-bundled-<name>`; CRuby on macOS takes CommonCrypto's,
        // which answer the same bytes).
        Ext {
            name: "digest",
            dir: "digest",
            files: &["digest.c"],
            defines: &[],
            zlib: false,
            openssl: false,
            openssl_variant: &[],
            linux: &[],
            macos: &[],
        },
        Ext {
            name: "digest/md5",
            dir: "digest/md5",
            files: &["md5init.c", "md5.c"],
            defines: &["HAVE_SYS_CDEFS_H"],
            zlib: false,
            openssl: false,
            openssl_variant: &[],
            linux: &[],
            macos: &[],
        },
        Ext {
            name: "digest/sha1",
            dir: "digest/sha1",
            files: &["sha1init.c", "sha1.c"],
            defines: &["HAVE_SYS_CDEFS_H"],
            zlib: false,
            openssl: false,
            openssl_variant: &[],
            linux: &[],
            macos: &[],
        },
        Ext {
            name: "digest/sha2",
            dir: "digest/sha2",
            files: &["sha2init.c", "sha2.c"],
            defines: &["HAVE_SYS_CDEFS_H"],
            zlib: false,
            openssl: false,
            // libcrypto's `SHA256_*` / `SHA512_*` (`sha2ossl.h`, as the
            // digest gem did before 3.1): its assembly (SHA-NI, AVX2) is
            // 3-6x faster than the bundled C on long input, which Rails'
            // ETag hashes every response body with.
            openssl_variant: &["SHA2_USE_OPENSSL"],
            linux: &[],
            macos: &[],
        },
        Ext {
            name: "digest/rmd160",
            dir: "digest/rmd160",
            files: &["rmd160init.c", "rmd160.c"],
            defines: &["HAVE_SYS_CDEFS_H"],
            zlib: false,
            openssl: false,
            openssl_variant: &[],
            linux: &[],
            macos: &[],
        },
        Ext {
            name: "digest/bubblebabble",
            dir: "digest/bubblebabble",
            files: &["bubblebabble.c"],
            defines: &[],
            zlib: false,
            openssl: false,
            openssl_variant: &[],
            linux: &[],
            macos: &[],
        },
        Ext {
            name: "openssl",
            dir: "openssl",
            files: &[
                "ossl.c", "ossl_asn1.c", "ossl_bio.c", "ossl_bn.c", "ossl_cipher.c",
                "ossl_config.c", "ossl_digest.c", "ossl_engine.c", "ossl_hmac.c", "ossl_kdf.c",
                "ossl_ns_spki.c", "ossl_ocsp.c", "ossl_pkcs12.c", "ossl_pkcs7.c", "ossl_pkey.c",
                "ossl_pkey_dh.c", "ossl_pkey_dsa.c", "ossl_pkey_ec.c", "ossl_pkey_rsa.c",
                "ossl_provider.c", "ossl_rand.c", "ossl_ssl.c", "ossl_ssl_session.c", "ossl_ts.c",
                "ossl_x509.c", "ossl_x509attr.c", "ossl_x509cert.c", "ossl_x509crl.c",
                "ossl_x509ext.c", "ossl_x509name.c", "ossl_x509req.c", "ossl_x509revoked.c",
                "ossl_x509store.c",
            ],
            // `extconf.h` (next to the sources): what CRuby 4.0.9's
            // extconf.rb finds against OpenSSL 3.x.
            defines: &["RUBY_EXTCONF_H=\"extconf.h\""],
            zlib: false,
            openssl: true,
            openssl_variant: &[],
            linux: &[],
            macos: &[],
        },
    ];
    let zlib = zlib_link();
    let openssl = openssl_link();
    let dest = capi_extensions_dir();
    let _ = fs::remove_dir_all(&dest);
    fs::create_dir_all(&dest).unwrap();
    let macos = std::env::var("CARGO_CFG_TARGET_OS").is_ok_and(|os| os == "macos");
    // `ext::DLEXT`: CRuby's own suffix for these libraries (`.bundle` on
    // macOS), and the one `find_extension` looks for (#2342).
    let dlext = if macos { "bundle" } else { "so" };
    for ext in EXTENSIONS {
        if ext.openssl && openssl.is_none() {
            println!(
                "cargo:warning={} not built (no OpenSSL found: install libssl-dev / openssl@3, or set OPENSSL_DIR); its library is unavailable",
                ext.name
            );
            continue;
        }
        let src_dir = PathBuf::from("../monoruby_capi/ext").join(ext.dir);
        println!("cargo:rerun-if-changed={}", src_dir.display());
        // Over libcrypto first when there is an OpenSSL and the extension
        // has such a build; the plain build is the fallback.
        let no_variant: &[&str] = &[];
        let variants: &[&[&str]] = if openssl.is_some() && !ext.openssl_variant.is_empty() {
            &[ext.openssl_variant, no_variant]
        } else {
            &[no_variant]
        };
        for (i, variant) in variants.iter().enumerate() {
            let last = i + 1 == variants.len();
            let with_ssl = ext.openssl || !variant.is_empty();
            let mut build = cc::Build::new();
            build
                .cargo_metadata(false)
                .cargo_warnings(false)
                .warnings(false)
                .opt_level(2)
                .pic(true)
                .include("../monoruby_capi/include")
                .include("../monoruby_ext_sys/include")
                .include(&src_dir);
            let os_defines = if macos { ext.macos } else { ext.linux };
            for d in ext.defines.iter().chain(os_defines).chain(variant.iter()) {
                match d.split_once('=') {
                    Some((k, v)) => build.define(k, v),
                    None => build.define(d, None),
                };
            }
            if ext.zlib
                && let Some(inc) = &zlib.include
            {
                build.include(inc);
            }
            if with_ssl && let Some(ssl) = &openssl {
                for inc in &ssl.include {
                    build.include(inc);
                }
            }
            for f in ext.files {
                build.file(src_dir.join(f));
            }
            let objects = match build.try_compile_intermediates() {
                Ok(objects) => objects,
                Err(e) if last => {
                    println!("cargo:warning={} not built ({e}); its library is unavailable", ext.name);
                    report_compile_errors(&build, &src_dir, ext.files);
                    break;
                }
                Err(_) => continue,
            };
            let so = dest.join(format!("{}.{dlext}", ext.name));
            // `digest/md5`: the subdirectory `require "digest/md5"` looks in.
            fs::create_dir_all(so.parent().unwrap()).unwrap();
            let mut link = build.get_compiler().to_command();
            if macos {
                link.args(["-dynamiclib", "-Wl,-undefined,dynamic_lookup"]);
            } else {
                link.arg("-shared");
            }
            link.arg("-o")
                .arg(&so)
                .args(&objects)
                .arg(format!("-L{}", capi_dir.display()))
                .args(["-lmonoruby_capi", "-lmonoruby_capi_stubs"]);
            if ext.zlib {
                link.args(&zlib.link);
            }
            if with_ssl && let Some(ssl) = &openssl {
                link.args(&ssl.link);
            }
            link.arg("-lm");
            match link.status() {
                Ok(status) if status.success() => break,
                _ if !last => continue,
                Ok(status) => println!("cargo:warning={} not linked ({status}); its library is unavailable", ext.name),
                Err(e) => println!("cargo:warning={} not linked ({e}); its library is unavailable", ext.name),
            }
        }
    }
}

/// After `try_compile_intermediates` failed: compile the extension's
/// files one at a time and print the compiler's error lines as cargo
/// warnings. A successful build script hides the compiler's own output,
/// so without this a platform-only failure (a CI runner the developer
/// cannot reproduce on) shows nothing but the failing command line.
fn report_compile_errors(build: &cc::Build, src_dir: &Path, files: &[&str]) {
    let Ok(compiler) = build.try_get_compiler() else {
        return;
    };
    let out = PathBuf::from(std::env::var_os("OUT_DIR").unwrap()).join("capi_ext_probe.o");
    let mut shown = 0;
    for f in files {
        let Ok(res) = compiler
            .to_command()
            .arg("-c")
            .arg(src_dir.join(f))
            .arg("-o")
            .arg(&out)
            .output()
        else {
            return;
        };
        if res.status.success() {
            continue;
        }
        for line in String::from_utf8_lossy(&res.stderr).lines().filter(|l| l.contains("error")) {
            println!("cargo:warning=  {line}");
            shown += 1;
            if shown >= 20 {
                return;
            }
        }
    }
}

/// Where `openssl.so` finds the system OpenSSL (headers and `-lssl
/// -lcrypto`), in openssl-sys's order: `OPENSSL_DIR` (`<dir>/include`,
/// `<dir>/lib`), then `pkg-config openssl`, then Homebrew's keg-only
/// `openssl@3` (not on pkg-config's default path), then the compiler's
/// own search path, preferring the first OpenSSL 3.x among the last
/// three. `None` when no `openssl/ssl.h` is found: the
/// extension is then not built.
struct OpensslLink {
    include: Vec<PathBuf>,
    link: Vec<std::ffi::OsString>,
}

fn openssl_link() -> Option<OpensslLink> {
    println!("cargo:rerun-if-env-changed=OPENSSL_DIR");
    println!("cargo:rerun-if-env-changed=PKG_CONFIG_PATH");
    let ssl_libs = || vec!["-lssl".into(), "-lcrypto".into()];
    let from_dir = |dir: &Path| {
        let include = dir.join("include");
        include.join("openssl/ssl.h").is_file().then(|| {
            let mut link: Vec<std::ffi::OsString> = vec![format!("-L{}", dir.join("lib").display()).into()];
            link.extend(ssl_libs());
            OpensslLink {
                include: vec![include],
                link,
            }
        })
    };
    if let Some(dir) = std::env::var_os("OPENSSL_DIR") {
        return from_dir(Path::new(&dir));
    }
    let pkg_config = |args: &[&str]| -> Option<Vec<String>> {
        let out = std::process::Command::new("pkg-config").args(args).arg("openssl").output().ok()?;
        out.status
            .success()
            .then(|| String::from_utf8_lossy(&out.stdout).split_whitespace().map(str::to_string).collect())
    };
    let mut found: Vec<OpensslLink> = vec![];
    if let (Some(cflags), Some(libs)) = (pkg_config(&["--cflags-only-I"]), pkg_config(&["--libs"])) {
        let include: Vec<PathBuf> = cflags.iter().filter_map(|f| f.strip_prefix("-I")).map(PathBuf::from).collect();
        if include.iter().any(|i| i.join("openssl/ssl.h").is_file()) || Path::new("/usr/include/openssl/ssl.h").is_file() {
            found.push(OpensslLink {
                include,
                link: libs.into_iter().map(Into::into).collect(),
            });
        }
    }
    for dir in ["/opt/homebrew/opt/openssl@3", "/usr/local/opt/openssl@3"] {
        found.extend(from_dir(Path::new(dir)));
    }
    if Path::new("/usr/include/openssl/ssl.h").is_file() {
        found.push(OpensslLink {
            include: vec![],
            link: ssl_libs(),
        });
    }
    // CRuby 4.0.9's ext/openssl (the openssl gem 4.0.2) and its
    // `extconf.h` are the OpenSSL 3.x build, so a 3.x install wins over a
    // newer one found first: Homebrew's plain `openssl` (what pkg-config
    // finds there) is OpenSSL 4 now, with `openssl@3` installed beside it.
    let major = |l: &OpensslLink| {
        let dirs = l.include.iter().cloned().chain(std::iter::once(PathBuf::from("/usr/include")));
        dirs.map(|d| d.join("openssl/opensslv.h")).find(|h| h.is_file()).and_then(|h| {
            let text = fs::read_to_string(h).ok()?;
            text.lines().find_map(|l| {
                let rest = l.trim_start_matches('#').trim_start().strip_prefix("define OPENSSL_VERSION_MAJOR")?;
                rest.trim().parse::<u32>().ok()
            })
        })
    };
    let pick = found.iter().position(|l| major(l) == Some(3)).unwrap_or(0);
    (pick < found.len()).then(|| found.swap_remove(pick))
}

/// How `zlib.so` gets zlib: the copy libz-sys compiled (`bundled-zlib`,
/// the default: libz-sys's build script leaves `lib/libz.a` and
/// `include/` under the `DEP_Z_ROOT` it hands this script, built with
/// `-fPIC`), linked in statically, or else the platform's (`system-zlib`,
/// or libz-sys found one through pkg-config): `-lz` and its headers.
struct ZlibLink {
    include: Option<PathBuf>,
    link: Vec<std::ffi::OsString>,
}

fn zlib_link() -> ZlibLink {
    println!("cargo:rerun-if-env-changed=DEP_Z_ROOT");
    if let Some(root) = std::env::var_os("DEP_Z_ROOT").map(PathBuf::from) {
        let archive = root.join("lib").join("libz.a");
        if archive.is_file() {
            let include = std::env::var_os("DEP_Z_INCLUDE")
                .map(PathBuf::from)
                .unwrap_or_else(|| root.join("include"));
            return ZlibLink {
                include: Some(include),
                link: vec![archive.into_os_string()],
            };
        }
    }
    ZlibLink {
        include: std::env::var_os("DEP_Z_INCLUDE").map(PathBuf::from),
        link: vec!["-lz".into()],
    }
}

/// Generate and compile `<capi dir>/libmonoruby_capi_stubs.a`: one stub
/// per CRuby public C API function (`monoruby_capi/src/cruby_api.txt`)
/// that the layer does not define, each raising NotImplementedError
/// through `capi_unimplemented` (capi.c) when called. `RbConfig`'s
/// `EXTDLDFLAGS` links it into every extension built with mkmf, so an
/// extension that only *references* such a function still loads and runs
/// everything else; only a call fails, naming the function. mkmf's
/// conftests do not use EXTDLDFLAGS, so `have_func` still answers "no"
/// for them and an extension's `#ifdef HAVE_RB_FOO` fallbacks stay in
/// force (`builtins/capi_config.rb`, `doc/c_api.md` §3.16).
///
/// Only names the layer's archive does not define get a stub, and the
/// stubs are weak besides, so a function the layer defines is always the
/// layer's. Like the layer's archive, a failure to build it is a warning.
fn build_capi_stubs_archive(capi_dir: &Path) {
    let list = "../monoruby_capi/src/cruby_api.txt";
    println!("cargo:rerun-if-changed={list}");
    let names = fs::read_to_string(list).unwrap();
    let out_dir = PathBuf::from(std::env::var_os("OUT_DIR").unwrap());
    // What the layer defines, by symbol: `nm` over the archive just built
    // is exact (it sees `st_hash_end` as the `rb_st_hash_end` the header
    // renames it to). Without `nm`, the source's definitions (the name at
    // column 0, then `(`) stand in; the weak binding and the archive
    // order cover what that misses.
    let mut defined = std::collections::HashSet::new();
    let nm = std::env::var("NM").unwrap_or_else(|_| "nm".to_string());
    let listed = std::process::Command::new(&nm)
        .args(["-g", "--defined-only"])
        .arg(out_dir.join("libmonoruby_capi.a"))
        .output();
    match listed {
        Ok(out) if out.status.success() => {
            for line in String::from_utf8_lossy(&out.stdout).lines() {
                if let Some(name) = line.split_whitespace().nth(2) {
                    defined.insert(name.trim_start_matches('_').to_string());
                }
            }
        }
        _ => {
            for src in ["../monoruby_capi/src/capi.c", "../monoruby_capi/src/st.c"] {
                for line in fs::read_to_string(src).unwrap().lines() {
                    if let Some((name, _)) = line.split_once('(')
                        && !name.is_empty()
                        && name.chars().all(|c| c.is_ascii_alphanumeric() || c == '_')
                        && !name.starts_with(|c: char| c.is_ascii_digit())
                    {
                        defined.insert(name.to_string());
                    }
                }
            }
        }
    }
    let mut src = String::from(
        "/* Generated by build.rs from monoruby_capi/src/cruby_api.txt: the CRuby C API\n\
          * functions the layer (capi.c, st.c) does not define. Each raises\n\
          * NotImplementedError when called. */\n\
         extern void capi_unimplemented(const char *name) __attribute__((noreturn));\n",
    );
    for name in names.lines().map(str::trim) {
        if name.is_empty() || name.starts_with('#') || defined.contains(name) {
            continue;
        }
        src.push_str(&format!(
            "__attribute__((weak, noreturn)) void {name}(void) {{ capi_unimplemented(\"{name}\"); }}\n"
        ));
    }
    let stubs_c = out_dir.join("capi_stubs.c");
    fs::write(&stubs_c, src).unwrap();
    let mut build = cc::Build::new();
    build
        .cargo_metadata(false)
        .cargo_warnings(false)
        .warnings(false)
        .opt_level(2)
        .pic(true)
        .file(&stubs_c);
    match build.try_compile("monoruby_capi_stubs") {
        Ok(()) => {
            fs::create_dir_all(capi_dir).unwrap();
            fs::copy(
                out_dir.join("libmonoruby_capi_stubs.a"),
                capi_dir.join("libmonoruby_capi_stubs.a"),
            )
            .unwrap();
        }
        Err(e) => println!(
            "cargo:warning=libmonoruby_capi_stubs.a not built ({e}); \
             an extension referencing a C API function the layer lacks will not load"
        ),
    }
}

/// Is this build producing artifacts for a platform other than the one
/// it runs on? Cargo tells the build script both.
/// `<target dir>/[<triple>/]<profile>/`, where Cargo puts the binaries,
/// from this build script's OUT_DIR: the parent of the `build/` directory
/// OUT_DIR is in. Counting levels would not do: Cargo has laid `build/`
/// out as `build/<pkg>-<hash>/out` and, with the pinned toolchain, lays
/// it out as `build/<pkg>/<hash>/out`.
fn profile_dir(out_dir: &Path) -> Option<&Path> {
    out_dir
        .ancestors()
        .skip(1)
        .find(|dir| dir.file_name().is_some_and(|name| name == "build"))
        .and_then(Path::parent)
}

fn cross_compiling() -> bool {
    std::env::var("TARGET").ok() != std::env::var("HOST").ok()
}

fn git(args: &[&str]) -> Option<String> {
    let output = Command::new("git").args(args).output().ok()?;
    if !output.status.success() {
        return None;
    }
    let s = String::from_utf8(output.stdout).ok()?;
    let s = s.trim();
    (!s.is_empty()).then(|| s.to_string())
}

/// Bake the HEAD commit hash into `MONORUBY_GIT_REVISION`.
///
/// The script is re-run when HEAD moves: `HEAD` itself changes on a
/// checkout, the branch's loose ref (or `packed-refs`) on a commit. Paths
/// come from `git rev-parse --git-path`, so worktrees resolve HEAD to the
/// per-worktree git dir and refs to the common one. Only existing files are
/// tracked — Cargo re-runs a script on every build for a missing one.
fn emit_git_revision() {
    let Some(rev) = git(&["rev-parse", "HEAD"]) else {
        return;
    };
    println!("cargo:rustc-env=MONORUBY_GIT_REVISION={rev}");
    let mut tracked = vec!["HEAD".to_string(), "packed-refs".to_string()];
    if let Some(r) = git(&["rev-parse", "--symbolic-full-name", "HEAD"])
        && r != "HEAD"
    {
        tracked.push(r);
    }
    for name in tracked {
        if let Some(path) = git(&["rev-parse", "--git-path", &name])
            && Path::new(&path).exists()
        {
            println!("cargo:rerun-if-changed={path}");
        }
    }
}

/// Stable content hash of a directory tree: file names, lengths and bytes,
/// walked in sorted order. Not cryptographic — just a fingerprint to detect
/// "nothing changed" between installs.
fn hash_tree(root: &Path, h: &mut DefaultHasher) -> io::Result<()> {
    let mut entries: Vec<_> = fs::read_dir(root)?.collect::<io::Result<Vec<_>>>()?;
    entries.sort_by_key(|e| e.file_name());
    for e in entries {
        let p = e.path();
        h.write(e.file_name().to_string_lossy().as_bytes());
        if p.is_dir() {
            hash_tree(&p, h)?;
        } else {
            let data = fs::read(&p)?;
            h.write_u64(data.len() as u64);
            h.write(&data);
        }
    }
    Ok(())
}

fn copy_dir_all(src: &Path, dst: &Path) -> io::Result<()> {
    if !fs::exists(dst)? {
        fs::create_dir_all(dst)?;
    }
    for entry in fs::read_dir(src)? {
        let entry = entry?;
        let from = entry.path();
        let to = dst.join(entry.file_name());
        if from.is_dir() {
            copy_dir_all(&from, &to)?;
        } else {
            fs::copy(&from, &to)?;
        }
    }
    Ok(())
}
