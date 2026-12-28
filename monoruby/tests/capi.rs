//! The CRuby-compatible C API (`monoruby_capi/`, `doc/c_api.md`): one C
//! extension source, written against CRuby's `ruby.h` with nothing
//! monoruby-specific in it, built twice — against the host CRuby's
//! headers and against `monoruby_capi/include` plus the layer's
//! `capi.c` — and driven by the same script on both interpreters. The
//! outputs must be identical.

use std::path::{Path, PathBuf};
use std::process::Command;
use monoruby::tests::ruby_path;

fn manifest_dir() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR"))
}

fn cc() -> String {
    std::env::var("CC").unwrap_or_else(|_| "cc".to_string())
}

fn cxx() -> String {
    std::env::var("CXX").unwrap_or_else(|_| "c++".to_string())
}

/// Whether the C++ compiler runs at all; the C++ fixture is skipped
/// without one.
fn have_cxx() -> bool {
    Command::new(cxx())
        .arg("--version")
        .output()
        .is_ok_and(|o| o.status.success())
}

fn out_dir(flavor: &str) -> PathBuf {
    let dir = PathBuf::from(env!("CARGO_TARGET_TMPDIR"))
        .join("capi")
        .join(flavor);
    std::fs::create_dir_all(&dir).unwrap();
    dir
}

/// The extension sources run on both interpreters, each with its
/// script: the stage 1 surface and the stage 2 one (TypedData, alloc
/// functions, blocks from C, `rb_call_super`, Struct), and the stages
/// after them.
const FIXTURES: [&str; 23] = [
    "capi_hello",
    "capi_data",
    "capi_st",
    "capi_re",
    "capi_time",
    "capi_value",
    "capi_gaps",
    "capi_ids",
    "capi_nogvl",
    "capi_vars",
    "capi_roots",
    "capi_reflect",
    "capi_datatypes",
    "capi_procio",
    "capi_trace",
    "capi_config",
    "capi_builtin",
    "capi_ractor",
    "capi_atomic",
    "capi_errinfo",
    "capi_define",
    "capi_strbuf",
    "capi_iter",
];

/// The C++ extension source, built by the C++ compiler on both sides.
const CXX_FIXTURE: &str = "capi_cxx";

/// Whether the C compiler runs at all: every test here is skipped
/// without one.
fn have_cc() -> bool {
    Command::new(cc())
        .arg("--version")
        .output()
        .is_ok_and(|o| o.status.success())
}

/// `-I` for the layer's headers. The install root comes after the source
/// tree: it has what build.rs writes into the installed copy only
/// (`ruby/monoruby_platform.h`).
fn layer_includes(cmd: &mut Command) {
    let root = manifest_dir().join("..");
    cmd.arg("-I")
        .arg(root.join("monoruby_capi/include"))
        .arg("-I")
        .arg(root.join("monoruby_ext_sys/include"))
        .arg("-I")
        .arg(Path::new(env!("MONORUBY_INSTALL_ROOT")).join("include"));
}

/// The layer itself (`capi.c`, `st.c`) as object files, to link into each
/// fixture: every extension carries its own copy of the layer, but the
/// 13,000 lines need compiling only once. They used to be compiled again
/// for each of the fixtures, in each test process (nextest runs
/// one per test): 150 compilations of `capi.c` a run, 400 seconds of the
/// CI job's test slots. Warnings are errors here, and nowhere else: the
/// archive build.rs makes for `extconf.rb` builds has them off.
///
/// `None` when there is no C compiler. Once per process; the object is
/// written under a name of this process's own and renamed into place, so
/// that a test process linking it at the same moment reads a whole file.
fn layer_objects() -> Option<Vec<PathBuf>> {
    static OBJECTS: std::sync::OnceLock<Option<Vec<PathBuf>>> = std::sync::OnceLock::new();
    OBJECTS
        .get_or_init(|| {
            if !have_cc() {
                return None;
            }
            let dir = out_dir("layer");
            let mut objects = vec![];
            for src in ["capi", "st"] {
                let object = dir.join(format!("{src}.o"));
                let tmp = dir.join(format!("{src}.{}.o", std::process::id()));
                let mut cmd = Command::new(cc());
                cmd.args(["-c", "-fPIC", "-O1", "-Wall", "-Werror"]);
                layer_includes(&mut cmd);
                let status = cmd
                    .arg("-o")
                    .arg(&tmp)
                    .arg(manifest_dir().join(format!("../monoruby_capi/src/{src}.c")))
                    .status()
                    .ok()?;
                assert!(status.success(), "compiling {src}.c failed");
                std::fs::rename(&tmp, &object).unwrap();
                objects.push(object);
            }
            Some(objects)
        })
        .clone()
}

/// The fixtures `names` built against monoruby's headers, in one
/// directory (to be put on `$LOAD_PATH`). `None` when there is no C
/// compiler. Each is built once per test process, and renamed into place
/// like the layer's objects: several tests want the same one, and nextest
/// runs each test in a process of its own, so another may be loading it.
fn build_for_monoruby(names: &[&str]) -> Option<PathBuf> {
    static BUILT: std::sync::Mutex<Vec<String>> = std::sync::Mutex::new(Vec::new());
    let objects = layer_objects()?;
    let dir = out_dir("monoruby");
    let mut built = BUILT.lock().unwrap_or_else(|e| e.into_inner());
    for name in names {
        if built.iter().any(|n| n == name) {
            continue;
        }
        let mut cmd = Command::new(cc());
        cmd.args(["-shared", "-fPIC", "-O1", "-Wall", "-Werror"]);
        layer_includes(&mut cmd);
        let tmp = dir.join(format!("{name}.{}.tmp", std::process::id()));
        let status = cmd
            .arg("-o")
            .arg(&tmp)
            .arg(manifest_dir().join(format!("tests/capi/{name}.c")))
            .args(&objects)
            .status()
            .ok()?;
        assert!(status.success(), "building {name}.c against monoruby_capi failed");
        std::fs::rename(&tmp, dir.join(format!("{name}.so"))).unwrap();
        built.push(name.to_string());
    }
    Some(dir)
}

fn ruby_config(key: &str) -> String {
    let out = Command::new(ruby_path())
        .args(["-e", &format!("print RbConfig::CONFIG[{key:?}]")])
        .output()
        .expect("a host `ruby` is needed to build the CRuby side of the comparison");
    String::from_utf8(out.stdout).unwrap()
}

/// The fixtures `names` built against the host CRuby, as `extconf.rb`
/// would. Each once per test binary, like the monoruby side.
fn build_for_cruby(names: &[&str]) -> PathBuf {
    static BUILT: std::sync::Mutex<Vec<String>> = std::sync::Mutex::new(Vec::new());
    let dir = out_dir("cruby");
    let mut built = BUILT.lock().unwrap_or_else(|e| e.into_inner());
    if names.iter().all(|name| built.iter().any(|n| n == name)) {
        return dir;
    }
    let dlext = ruby_config("DLEXT");
    let includes = [ruby_config("rubyhdrdir"), ruby_config("rubyarchhdrdir")];
    for name in names {
        if built.iter().any(|n| n == name) {
            continue;
        }
        let mut cmd = Command::new(cc());
        cmd.args(["-shared", "-fPIC", "-O1", "-w"]);
        for include in &includes {
            cmd.arg("-I").arg(include);
        }
        if cfg!(target_os = "macos") {
            cmd.args(["-undefined", "dynamic_lookup"]);
        }
        let tmp = dir.join(format!("{name}.{}.tmp", std::process::id()));
        let status = cmd
            .arg("-o")
            .arg(&tmp)
            .arg(manifest_dir().join(format!("tests/capi/{name}.c")))
            .status()
            .unwrap();
        assert!(status.success(), "building {name}.c against CRuby failed");
        std::fs::rename(&tmp, dir.join(format!("{name}.{dlext}"))).unwrap();
        built.push(name.to_string());
    }
    dir
}

fn run(cmd: &mut Command) -> String {
    let out = cmd.output().unwrap();
    let stdout = String::from_utf8_lossy(&out.stdout).into_owned();
    assert!(
        out.status.success(),
        "{cmd:?} failed\n--- stdout\n{stdout}\n--- stderr\n{}",
        String::from_utf8_lossy(&out.stderr)
    );
    stdout
}

fn monoruby(lib: &Path) -> Command {
    let mut cmd = Command::new(env!("CARGO_BIN_EXE_monoruby"));
    cmd.arg("-I").arg(lib);
    cmd
}

#[test]
fn capi_extension_matches_cruby() {
    let Some(mr_dir) = build_for_monoruby(&FIXTURES) else {
        eprintln!("skipped: no C compiler");
        return;
    };
    let cr_dir = build_for_cruby(&FIXTURES);
    for name in FIXTURES {
        compare(name, &mr_dir, &cr_dir);
    }
}

/// The C functions of one extension called through a pointer by another
/// (#3086) and by Fiddle: what they may do, and where exceptions leave them
/// to (#3088).
#[test]
fn capi_function_called_through_a_pointer() {
    let names = ["capi_foreign", "capi_foreign_caller"];
    let Some(mr_dir) = build_for_monoruby(&names) else {
        eprintln!("skipped: no C compiler");
        return;
    };
    let cr_dir = build_for_cruby(&names);
    compare(names[0], &mr_dir, &cr_dir);
    compare("capi_foreign_raise", &mr_dir, &cr_dir);
}

/// The same by the ffi gem (#3106). The gem's Ruby half comes from the host.
#[test]
fn capi_function_called_by_the_ffi_gem() {
    let has_ffi = Command::new(ruby_path())
        .args(["-e", "require 'ffi'"])
        .stderr(std::process::Stdio::null())
        .status()
        .is_ok_and(|s| s.success());
    if !has_ffi {
        eprintln!("skipped: the host Ruby has no ffi gem");
        return;
    }
    let names = ["capi_foreign", "capi_foreign_caller"];
    let Some(mr_dir) = build_for_monoruby(&names) else {
        eprintln!("skipped: no C compiler");
        return;
    };
    let cr_dir = build_for_cruby(&names);
    compare("capi_foreign_ffi", &mr_dir, &cr_dir);
}

/// `tests/capi/<name>.rb` on CRuby with `cr_dir` on `$LOAD_PATH`, and on
/// monoruby (with and without the JIT) with `mr_dir`: the outputs must
/// be identical.
fn compare(name: &str, mr_dir: &Path, cr_dir: &Path) {
    let script = manifest_dir().join(format!("tests/capi/{name}.rb"));
    let expected = run(Command::new(ruby_path()).arg("-I").arg(cr_dir).arg(&script));
    for args in [&[][..], &["--no-jit"][..]] {
        let actual = run(monoruby(mr_dir).args(args).arg(&script));
        if actual != expected {
            let diff: Vec<String> = expected
                .lines()
                .zip(actual.lines())
                .enumerate()
                .filter(|(_, (e, a))| e != a)
                .map(|(i, (e, a))| format!("line {}:\n  cruby:    {e}\n  monoruby: {a}", i + 1))
                .collect();
            panic!(
                "{name}: monoruby {args:?} differs from CRuby ({} vs {} lines)\n{}",
                expected.lines().count(),
                actual.lines().count(),
                diff.join("\n")
            );
        }
    }
}

/// The C++ fixture against monoruby's headers: the layer's C sources
/// compiled by the C compiler, the fixture by the C++ one, linked into
/// one library. `None` without a C++ compiler.
fn build_cxx_for_monoruby() -> Option<PathBuf> {
    if !have_cxx() {
        return None;
    }
    let objects = layer_objects()?;
    let dir = out_dir("monoruby_cxx");
    let mut cmd = Command::new(cxx());
    cmd.args(["-shared", "-fPIC", "-O1", "-Wall", "-Werror"]);
    layer_includes(&mut cmd);
    let status = cmd
        .arg("-o")
        .arg(dir.join(format!("{CXX_FIXTURE}.so")))
        .arg(manifest_dir().join(format!("tests/capi/{CXX_FIXTURE}.cpp")))
        .args(&objects)
        .status()
        .ok()?;
    assert!(status.success(), "building {CXX_FIXTURE}.cpp against monoruby_capi failed");
    Some(dir)
}

/// The C++ fixture against the host CRuby.
fn build_cxx_for_cruby() -> PathBuf {
    let dir = out_dir("cruby_cxx");
    let mut cmd = Command::new(cxx());
    cmd.args(["-shared", "-fPIC", "-O1", "-w"])
        .arg("-I")
        .arg(ruby_config("rubyhdrdir"))
        .arg("-I")
        .arg(ruby_config("rubyarchhdrdir"));
    if cfg!(target_os = "macos") {
        cmd.args(["-undefined", "dynamic_lookup"]);
    }
    let status = cmd
        .arg("-o")
        .arg(dir.join(format!("{CXX_FIXTURE}.{}", ruby_config("DLEXT"))))
        .arg(manifest_dir().join(format!("tests/capi/{CXX_FIXTURE}.cpp")))
        .status()
        .unwrap();
    assert!(status.success(), "building {CXX_FIXTURE}.cpp against CRuby failed");
    dir
}

/// A C++ extension in SWIG's shape (`tests/capi/capi_cxx.cpp`): the
/// ANYARGS overloads of `ruby/backward/cxxanyargs.hpp`, `new` through
/// the alloc function, the hooked globals.
#[test]
fn capi_cxx_extension_matches_cruby() {
    let Some(mr_dir) = build_cxx_for_monoruby() else {
        eprintln!("skipped: no C++ compiler");
        return;
    };
    let cr_dir = build_cxx_for_cruby();
    compare(CXX_FIXTURE, &mr_dir, &cr_dir);
}

/// A library compiled against CRuby's headers is refused with a
/// LoadError (its `rb_*` symbols do not resolve in monoruby), not loaded
/// and run with the wrong value layout.
#[test]
fn capi_cruby_build_is_refused() {
    if !have_cc() {
        eprintln!("skipped: no C compiler");
        return;
    }
    let cr_dir = build_for_cruby(&["capi_hello"]);
    let out = run(monoruby(&cr_dir).args([
        "-e",
        r#"begin; require "capi_hello"; rescue LoadError => e; p e.message.include?("monoruby's C API headers"); end
p defined?(CapiHello)"#,
    ]));
    // On macOS CRuby's DLEXT is `bundle`; `require` looks for that too
    // there, and refuses it the same way.
    assert_eq!(out, "true\nnil\n");
}

/// A CRuby extension linked against the host's shared `libruby` (what
/// CRuby's mkmf links on a `--enable-shared` build) is loadable by
/// `dlopen`, so refusing it must not be done by trying: the answer comes
/// from the file's symbol table, and afterwards neither the library nor
/// `libruby` is mapped into the process (where `/proc/self/maps` can
/// tell). The fixture is linked as one `dlclose` cannot unload (what a
/// C++ runtime does to gosu's), so an opened library would stay visible.
#[test]
fn capi_cruby_build_is_not_opened() {
    if !have_cc() {
        eprintln!("skipped: no C compiler");
        return;
    }
    let libruby = ruby_config("LIBRUBYARG_SHARED");
    if libruby.split_whitespace().next().is_none() {
        eprintln!("skipped: the host CRuby has no shared libruby");
        return;
    }
    let dir = out_dir("cruby_linked");
    let mut cmd = Command::new(cc());
    cmd.args(["-shared", "-fPIC", "-O1", "-w"])
        .arg("-I")
        .arg(ruby_config("rubyhdrdir"))
        .arg("-I")
        .arg(ruby_config("rubyarchhdrdir"));
    if cfg!(target_os = "macos") {
        cmd.args(["-undefined", "dynamic_lookup"]);
    } else {
        cmd.arg("-Wl,-z,nodelete");
    }
    // `LIBRUBYARG_SHARED` names the library; where it is comes from
    // `libdir` (macOS's `-lruby.4.0` has no `-L` of its own).
    let status = cmd
        .arg("-o")
        .arg(dir.join(format!("capi_hello.{}", ruby_config("DLEXT"))))
        .arg(manifest_dir().join("tests/capi/capi_hello.c"))
        .arg(format!("-L{}", ruby_config("libdir")))
        .args(libruby.split_whitespace())
        .status()
        .unwrap();
    assert!(status.success(), "building capi_hello.c against CRuby with libruby failed");
    let out = run(monoruby(&dir).args([
        "-e",
        &format!(
            r#"begin; require "capi_hello"; rescue LoadError => e; p e.message.include?("monoruby's C API headers"); end
maps = File.read("/proc/self/maps") rescue ""
p maps.include?("libruby"), maps.include?({dir:?})"#,
            dir = dir.display().to_string()
        ),
    ]));
    assert_eq!(out, "true\nfalse\nfalse\n");
}

/// Loaded by path, under the name a gem's `require "x/x"` gives, and
/// required once only.
#[test]
fn capi_extension_by_path() {
    let Some(mr_dir) = build_for_monoruby(&["capi_hello"]) else {
        eprintln!("skipped: no C compiler");
        return;
    };
    let so = mr_dir.join("capi_hello.so");
    let out = run(Command::new(env!("CARGO_BIN_EXE_monoruby")).args([
        "-e",
        &format!(
            r#"p require({so:?}); p require({so:?}); p CapiHello.add(1, 2); p $LOADED_FEATURES.grep(/capi_hello/).size"#,
            so = so.display().to_string()
        ),
    ]));
    assert_eq!(out, "true\nfalse\n3\n1\n");
}

/// `tests/capi/capi_errors.c` built as `<dir>/<name>.so`, with `defines`
/// and, unless `layer` is false, the layer's `capi.c`. `None` when there
/// is no C compiler.
fn build_errors(name: &str, defines: &[&str], layer: bool) -> Option<PathBuf> {
    let objects = if layer { layer_objects()? } else { vec![] };
    let dir = out_dir(&format!("errors/{name}"));
    let mut cmd = Command::new(cc());
    cmd.args(["-shared", "-fPIC", "-O1", "-Wall", "-Werror"]);
    layer_includes(&mut cmd);
    let status = cmd
        .args(defines.iter().map(|d| format!("-D{d}")))
        .arg("-o")
        .arg(dir.join(format!("{name}.so")))
        .arg(manifest_dir().join("tests/capi/capi_errors.c"))
        .args(&objects)
        .status()
        .ok()?;
    assert!(status.success(), "building {name} failed");
    Some(dir)
}

/// The API's error paths that CRuby leaves undefined: each one raises
/// instead of crashing, and a registered address is a GC root until it
/// is unregistered.
#[test]
fn capi_api_errors() {
    let Some(dir) = build_errors("capi_errors", &[], true) else {
        eprintln!("skipped: no C compiler");
        return;
    };
    let out = run(monoruby(&dir).args([
        "-e",
        r#"require "capi_errors"
E = CapiErrors
def t = (yield; :ok) rescue [$!.class, $!.message]
p t { E.rstring_ptr(1) }
p t { E.resize(1) }
p t { E.resize("ab".freeze) }
p t { E.cat(nil) }
p t { E.ary_len(1) }
p t { E.ary_push([].freeze) }
p t { E.hash_aset({}.freeze) }
p t { E.define_on("str") }
p E.register
class Str < String; end
p t { E.alloc_on(Str) }
p t { E.alloc_on("str") }
p t { E.undef_alloc_on(1) }
p t { E.data_ptr("str") }
p t { E.data_ptr(E::Bad.new) }
p E.typed?(Object.new), E.typed?(nil)
p $e_raising, defined?($e_raising)
p t { $e_raising = 1 }"#,
    ]));
    assert_eq!(
        out,
        r#"[TypeError, "no implicit conversion of Integer into String"]
[TypeError, "no implicit conversion of Integer into String"]
[FrozenError, "can't modify frozen String: \"ab\""]
[TypeError, "no implicit conversion of nil into String"]
[TypeError, "Array expected"]
[FrozenError, "can't modify frozen Array: []"]
[FrozenError, "can't modify frozen Hash: {}"]
[TypeError, "define_method: class/module expected"]
"registered"
[TypeError, "instances of Str cannot carry a native payload"]
[TypeError, "class_set_alloc: class expected"]
[TypeError, "class_set_alloc: class expected"]
[TypeError, "wrong argument type String (expected Data)"]
[TypeError, "allocator of CapiErrors::Bad did not return a Data object"]
false
false
nil
"global-variable"
[NameError, "$e_raising is a read-only variable"]
"#
    );
}

/// Loader failures: no `Init_<name>`, an `Init_` that raises, and an entry
/// point reporting a newer layer or an unknown status. Each is a
/// LoadError (or the initializer's own exception), never a crash.
#[test]
fn capi_load_errors() {
    let cases: [(&str, &[&str], bool); 5] = [
        ("libcapi_noinit", &["CAPI_NO_INIT"], true),
        ("capi_raises", &["CAPI_INIT_RAISES", "CAPI_INIT=Init_capi_raises"], true),
        ("capi_super", &["CAPI_INIT_SUPER", "CAPI_INIT=Init_capi_super"], true),
        ("capi_newer", &["CAPI_RC=-2", "CAPI_INIT=Init_capi_newer"], false),
        ("capi_status", &["CAPI_RC=5", "CAPI_INIT=Init_capi_status"], false),
    ];
    let mut expected = vec![];
    for (name, defines, layer) in cases {
        let Some(dir) = build_errors(name, defines, layer) else {
            eprintln!("skipped: no C compiler");
            return;
        };
        let so = dir.join(format!("{name}.so")).display().to_string();
        let out = run(monoruby(&dir).args([
            "-e",
            &format!(r##"begin; require {name:?}; rescue ScriptError, StandardError => e; puts "#{{e.class}}: #{{e.message.sub({so:?}, "SO")}}"; end"##),
        ]));
        expected.push(out);
    }
    assert_eq!(
        expected.concat(),
        "LoadError: SO is not a Ruby extension: no Init_libcapi_noinit
RuntimeError: Init failed
RuntimeError: super called outside of method
LoadError: SO was built against a newer monoruby C API than this interpreter provides
LoadError: SO returned 5 from Init_capi_status
"
    );
}

/// An extension built against the layer, on `$LOAD_PATH` under the name
/// of a monoruby stand-in, wins over the stand-in: with the gem's Ruby
/// half next to it, `require "strscan"` loads that `.rb` (which then
/// requires the `.so`), and without one it loads the `.so` itself
/// (`Globals::built_override_of_stand_in`).
#[test]
fn capi_extension_replaces_a_stand_in_of_its_name() {
    let Some(objects) = layer_objects() else {
        eprintln!("skipped: no C compiler");
        return;
    };
    let base = out_dir("stand_in");
    let src = base.join("strscan.c");
    std::fs::write(
        &src,
        "#include <ruby.h>\n\
         void Init_strscan(void) { rb_define_const(rb_cObject, \"MRB_BUILT_STRSCAN\", INT2FIX(1)); }\n",
    )
    .unwrap();
    let with_rb = base.join("with_rb");
    let bare = base.join("bare");
    for dir in [&with_rb, &bare] {
        std::fs::create_dir_all(dir).unwrap();
        let mut cmd = Command::new(cc());
        cmd.args(["-shared", "-fPIC", "-O1", "-Wall", "-Werror"]);
        layer_includes(&mut cmd);
        let status = cmd
            .arg("-o")
            .arg(dir.join("strscan.so"))
            .arg(&src)
            .args(&objects)
            .status()
            .unwrap();
        assert!(status.success(), "building strscan.c against monoruby_capi failed");
    }
    std::fs::write(
        with_rb.join("strscan.rb"),
        "require \"strscan.so\"\nMRB_RUBY_HALF = 1\n",
    )
    .unwrap();
    let script = r#"
        p require("strscan")
        p [defined?(MRB_BUILT_STRSCAN), defined?(MRB_RUBY_HALF), defined?(StringScanner)]
        p $LOADED_FEATURES.select { _1.start_with?($LOAD_PATH[0]) }.map { File.basename(_1) }
    "#;
    let out = run(monoruby(&with_rb).args(["-e", script]));
    assert_eq!(
        out,
        "true\n[\"constant\", \"constant\", nil]\n[\"strscan.so\", \"strscan.rb\"]\n"
    );
    let out = run(monoruby(&bare).args(["-e", script]));
    assert_eq!(out, "true\n[\"constant\", nil, nil]\n[\"strscan.so\"]\n");
}

/// The layer's only `__thread` variable is one pointer (`capi_tp` in
/// `capi.c`), in every extension. glibc gives the modules it `dlopen`s 512
/// bytes of static TLS between them (`glibc.rtld.optional_static_tls`); an
/// extension whose TLS block does not fit in what is left has *every*
/// `__thread` access resolved by `_dl_tlsdesc_dynamic` (18 instructions)
/// instead of `_dl_tlsdesc_return` (3), and `capi.c` reads its current
/// frame on nearly every API call. At the 144 bytes the layer's variables
/// once took, the fourth extension a process loaded and every later one
/// ran ~5% slower (#2623); at 8 bytes 64 extensions fit. Nothing else
/// shows a `__thread` variable added to the layer, so the size of the
/// block is pinned here.
#[test]
#[cfg(target_os = "linux")]
fn capi_extension_tls_block_is_one_pointer() {
    if !monoruby::tests::extensions_installed() {
        return;
    }
    // The size of the PT_TLS segment of an ELF64 file, 0 without one.
    fn tls_size(bytes: &[u8]) -> u64 {
        let u16_at = |o: usize| u16::from_le_bytes(bytes[o..o + 2].try_into().unwrap()) as usize;
        let u32_at = |o: usize| u32::from_le_bytes(bytes[o..o + 4].try_into().unwrap());
        let u64_at = |o: usize| u64::from_le_bytes(bytes[o..o + 8].try_into().unwrap());
        // The program header table (e_phoff, e_phentsize, e_phnum) and, in
        // a header, p_type and p_memsz.
        let (phoff, phentsize, phnum) = (u64_at(0x20) as usize, u16_at(0x36), u16_at(0x38));
        const PT_TLS: u32 = 7;
        (0..phnum)
            .map(|i| phoff + i * phentsize)
            .find(|&ph| u32_at(ph) == PT_TLS)
            .map_or(0, |ph| u64_at(ph + 0x28))
    }
    let ext = monoruby::tests::install_root().join("ext");
    let mut dirs = vec![ext];
    let mut seen = vec![];
    while let Some(dir) = dirs.pop() {
        for entry in std::fs::read_dir(&dir).unwrap_or_else(|e| panic!("{}: {e}", dir.display())) {
            let path = entry.unwrap().path();
            if path.is_dir() {
                dirs.push(path);
                continue;
            }
            if path.extension().is_none_or(|e| e != "so") {
                continue;
            }
            let bytes = std::fs::read(&path).unwrap_or_else(|e| panic!("{}: {e}", path.display()));
            // The extensions that link the layer export its entry point
            // (the Rust ones, over `monoruby_ext`, do not).
            let entry = b"monoruby_capi_init\0";
            if !bytes.windows(entry.len()).any(|w| w == entry) {
                continue;
            }
            assert_eq!(
                &bytes[..5],
                b"\x7fELF\x02",
                "{} is not an ELF64 file",
                path.display()
            );
            let tls = tls_size(&bytes);
            assert!(
                tls <= 8,
                "{}: the TLS block is {tls} bytes; keep the per-thread state of capi.c in \
                 `struct capi_thread`",
                path.display()
            );
            seen.push(path);
        }
    }
    // date_core.so, digest.so and the digests under ext/digest/ at least.
    assert!(seen.len() >= 5, "only {seen:?} link the C API layer");
}
