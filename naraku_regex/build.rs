//! Build naraku (the git submodule `naraku/`, pinned to one commit) with
//! `cc` and link it statically, and generate the FFI of its public headers
//! with bindgen.
//!
//! What is compiled is what naraku's own `make build/libnaraku.a` compiles
//! (`config.mk`: every `src/**/*.c` but the parts `src/compiler/compiler.c`
//! includes), less `src/prism/`, the regexp checks for the prism parser,
//! which monoruby does not call. `src/onigmo/api.c` is built with
//! `-DNARAKU_ONIGMO_XCHECK` against `csrc/naraku_onigmo_xcheck.h`, so a
//! matching through the Onigmo-compatible API (the C extension layer's
//! `onig_search`) sees `Regexp.timeout` too. Everything is built with
//! `-DNARAKU_XALLOCATOR` against `csrc/naraku_xallocator.h`, which counts
//! the bytes naraku allocates so that the interpreter's collector can.
//!
//! naraku's Makefile builds with `-Werror` and a long warning list; that is
//! for its own development (and GCC 13 trips over it), so none of it is
//! passed here. The flags that matter are `-std=c99` and `-O2`, which is
//! forced even in a debug build: the test suite matches a great many
//! regexps, and an `-O1` engine only makes it slower. `-fno-ipa-ra`, on
//! x86-64, works around a GCC bug (see `compile`).

use std::env;
use std::path::{Path, PathBuf};

fn main() {
    let manifest = PathBuf::from(env::var("CARGO_MANIFEST_DIR").unwrap());
    let naraku = manifest.join("naraku");
    ensure_submodule(&manifest, &naraku);

    println!("cargo:rerun-if-changed=build.rs");
    println!("cargo:rerun-if-changed=wrapper.h");
    println!("cargo:rerun-if-changed=csrc");
    println!("cargo:rerun-if-changed=naraku/include");
    println!("cargo:rerun-if-changed=naraku/src");

    let include = naraku.join("include");
    compile(&naraku, &include, &manifest.join("csrc"));
    bindings(&include, &manifest.join("csrc"));
}

/// A fresh clone has an empty `naraku/` until the submodule is checked
/// out; do it here, as onigmo-regex did for its Onigmo, so that `cargo
/// build` in a plain `git clone` works.
///
/// A new worktree of a clone that is older than the move to monoruby's fork
/// of naraku has the URL of then in `.git/config`, where a commit of the fork
/// may not be found, as right after a push. The `sync` takes the URL in
/// `.gitmodules`.
fn ensure_submodule(manifest: &Path, naraku: &Path) {
    if naraku.join("include/naraku.h").exists() {
        return;
    }
    let submodule = |args: &[&str]| {
        std::process::Command::new("git")
            .arg("submodule")
            .args(args)
            .args(["--", "naraku"])
            .current_dir(manifest)
            .status()
            .unwrap_or_else(|e| panic!("failed to run `git submodule` for naraku: {e}"))
            .success()
    };
    let update = || submodule(&["update", "--init"]);
    let done = update() || (submodule(&["sync"]) && update());
    if !done || !naraku.join("include/naraku.h").exists() {
        panic!(
            "naraku sources are missing in {}; run `git submodule sync naraku_regex/naraku` \
             and `git submodule update --init naraku_regex/naraku`",
            naraku.display()
        );
    }
}

fn sources(dir: &Path, out: &mut Vec<PathBuf>) {
    let mut entries: Vec<_> = std::fs::read_dir(dir)
        .unwrap_or_else(|e| panic!("{}: {e}", dir.display()))
        .map(|e| e.unwrap().path())
        .collect();
    entries.sort();
    for path in entries {
        if path.is_dir() {
            sources(&path, out);
        } else if path.extension().is_some_and(|e| e == "c") {
            out.push(path);
        }
    }
}

fn compile(naraku: &Path, include: &Path, csrc: &Path) {
    let src = naraku.join("src");
    let mut all = vec![];
    sources(&src, &mut all);
    let compiler_parts = [
        src.join("compiler/generated"),
        src.join("compiler/runtime.c"),
    ];
    let prism = src.join("prism");
    let files: Vec<_> = all
        .into_iter()
        .filter(|p| !compiler_parts.iter().any(|c| p.starts_with(c)) && !p.starts_with(&prism))
        .collect();

    let mut cc = cc::Build::new();
    cc.std("c99")
        .include(include)
        .include(csrc)
        .define("NARAKU_ONIGMO_XCHECK", None)
        .define("NARAKU_XALLOCATOR", None)
        .opt_level(2)
        .warnings(false)
        .extra_warnings(false)
        .files(&files)
        .file(csrc.join("xcheck.c"))
        .file(csrc.join("xallocator.c"))
        .file(csrc.join("jit_view.c"));
    if env::var("CARGO_CFG_TARGET_ARCH").as_deref() == Ok("x86_64") {
        // GCC 11.4 (Ubuntu 22.04's) takes the upper halves of the vector
        // registers to be clean after a call that `-fipa-ra` has found not
        // to touch them, and returns without a `vzeroupper` (GCC bug
        // 112891). naraku's AVX2 search for several literals
        // (`ink_teddy_find_avx2`) then leaves them dirty, which slows the
        // SSE code that runs next: `/(?:abc|def)([0-9]+)/` took twice as
        // long on a 100-byte string.
        cc.flag_if_supported("-fno-ipa-ra");
    }
    cc.compile("naraku");
}

fn bindings(include: &Path, csrc: &Path) {
    let bindings = bindgen::Builder::default()
        .header("wrapper.h")
        .clang_arg(format!("-I{}", include.display()))
        .clang_arg(format!("-I{}", csrc.display()))
        .allowlist_function("nk_.*")
        .allowlist_function("onig_.*")
        .allowlist_function("onigenc_.*")
        .allowlist_type("nk_.*")
        .allowlist_type("Onig.*")
        .allowlist_type("regex_t")
        .allowlist_var("nk_encoding_.*")
        .allowlist_var("NK_.*")
        .allowlist_var("Onig.*")
        .allowlist_var("ONIG.*")
        .allowlist_var("naraku_regex_interrupt_hook")
        .allowlist_function("naraku_regex_.*")
        .allowlist_type("naraku_regex_.*")
        .prepend_enum_name(false)
        .derive_default(true)
        .layout_tests(false)
        .parse_callbacks(Box::new(bindgen::CargoCallbacks::new()))
        .generate()
        .expect("unable to generate naraku bindings");
    let out = PathBuf::from(env::var("OUT_DIR").unwrap());
    bindings
        .write_to_file(out.join("bindings.rs"))
        .expect("could not write naraku bindings");
}
