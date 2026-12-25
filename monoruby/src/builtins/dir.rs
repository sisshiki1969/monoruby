use std::os::unix::fs::DirBuilderExt;
use std::path::PathBuf;

use super::file::FilePath;
use super::*;

//
// Dir class
//

pub(super) fn init(globals: &mut Globals) {
    let klass = globals.define_class_under_obj("Dir").id();
    globals.define_builtin(klass, builtin_sig("glob", GLOB_SIG).class_method());
    globals.define_builtin(klass, builtin_sig("[]", GLOB2_SIG).class_method());
    globals.define_builtin(klass, builtin_sig("home", HOME_SIG).class_method());
    globals.define_builtin(
        klass,
        builtin("pwd", pwd, 0).aliases(&["getwd"]).class_method(),
    );
    globals.define_builtin(klass, builtin_sig("chdir", CHDIR_SIG).class_method());
    globals.define_builtin(klass, builtin_sig("exist?", EXIST_SIG).class_method());
    globals.define_builtin(klass, builtin_sig("mkdir", MKDIR_SIG).class_method());
    globals.define_builtin(klass, builtin_sig("entries", ENTRIES_SIG).class_method());
    globals.define_builtin(klass, builtin_sig("foreach", FOREACH_SIG).class_method());
    globals.define_builtin(
        klass,
        builtin_sig("rmdir", RMDIR_SIG)
            .aliases(&["delete", "unlink"])
            .class_method(),
    );

    // Methods that need libc syscalls or external state. The rest of Dir's
    // surface (initialize/open/read/close/pos/each/children/empty? …) lives
    // in monoruby/builtins/dir.rb so the iterator state can be plain
    // Ruby ivars.
    globals.define_builtin(klass, builtin_sig("fchdir", FCHDIR_SIG).class_method());
    globals.define_builtin(klass, builtin_sig("chroot", CHROOT_SIG).class_method());
    // Behind `Dir#chdir` (dir.rb), which checks the frozen flag first.
    globals.define_builtin(klass, builtin("__chdir", dir_inst_chdir, 0));
    // fd-backed internals for builtins/dir.rb: every Dir instance holds a
    // real O_DIRECTORY descriptor so `fileno`, `Dir.for_fd`, and the
    // close(2)-level double-close detection behave like CRuby's DIR*.
    globals.define_builtin(
        klass,
        builtin_sig("__open_fd", DIR_OPEN_FD_SIG).class_method(),
    );
    globals.define_builtin(
        klass,
        builtin_sig("__close_fd", DIR_CLOSE_FD_SIG).class_method(),
    );
    globals.define_builtin(
        klass,
        builtin_sig("__entries_fd", DIR_ENTRIES_FD_SIG).class_method(),
    );
}

/// Read a directory's entry names (including "." and "..") through a
/// *duplicate* of `fd` so the caller's descriptor position/ownership is
/// untouched, tagging each name with `enc` (or the default external
/// encoding) and transcoding to the default internal encoding when set
/// (entries whose bytes don't convert keep the external tag).
fn read_entries_via_fd(
    globals: &mut Globals,
    fd: i32,
    enc_obj: Option<Value>,
) -> Result<Vec<Value>> {
    // SAFETY: dup(2) then fdopendir(3); the DIR* takes ownership of the
    // dup'd fd and is released with closedir below. readdir entries are
    // copied out before the next readdir call.
    unsafe {
        let dup = libc::dup(fd);
        if dup < 0 {
            let err = std::io::Error::last_os_error();
            return Err(MonorubyErr::errno_with_msg(&globals.store, &err, "readdir"));
        }
        let dirp = libc::fdopendir(dup);
        if dirp.is_null() {
            let err = std::io::Error::last_os_error();
            libc::close(dup);
            return Err(MonorubyErr::errno_with_msg(&globals.store, &err, "readdir"));
        }
        // dup(2) shares the directory offset with the original fd (a
        // previous full listing leaves it at EOF), so always start over.
        libc::rewinddir(dirp);
        let mut names: Vec<Vec<u8>> = vec![];
        loop {
            let ent = libc::readdir(dirp);
            if ent.is_null() {
                break;
            }
            let name = std::ffi::CStr::from_ptr((*ent).d_name.as_ptr());
            names.push(name.to_bytes().to_vec());
        }
        libc::closedir(dirp);
        Ok(names
            .into_iter()
            .map(|n| external_str_with_enc(globals, n, enc_obj))
            .collect())
    }
}

/// Tag one directory entry the way dir.c does, through CRuby's
/// `rb_external_str_with_enc`: a name that is **not** all-ASCII under a
/// US-ASCII target encoding is tagged ASCII-8BIT instead — and skips
/// the `default_internal` conversion — rather than carrying a US-ASCII
/// tag its own bytes are invalid in. Every other case is the ordinary
/// external/internal tagging. The rule is the target encoding's, so it
/// fires for an explicit `encoding: "US-ASCII"` just as it does for a
/// US-ASCII `Encoding.find("filesystem")`.
fn external_str_with_enc(globals: &mut Globals, bytes: Vec<u8>, enc_obj: Option<Value>) -> Value {
    use crate::value::Encoding as E;
    let target = match enc_obj {
        Some(o) => super::io::enc_obj_to_enum(globals, o),
        None => {
            let de = super::io::enc_default_external_obj(globals);
            super::io::enc_obj_to_enum(globals, de)
        }
    };
    if target == Some(E::UsAscii) && !bytes.is_ascii() {
        return super::file::path_value(&bytes, E::Ascii8);
    }
    super::io::tag_with_encs_lossy(globals, bytes, enc_obj, None)
}

/// Resolve an `encoding:` keyword value (`rb_to_encoding`: an Encoding
/// or a name, an unknown name being an `ArgumentError`; nil/absent →
/// None = default external).
fn entries_enc_obj(
    vm: &mut Executor,
    globals: &mut Globals,
    v: Option<Value>,
) -> Result<Option<Value>> {
    match v.filter(|v| !v.is_nil()) {
        Some(v) => super::io::to_encoding_obj(vm, globals, v),
        None => Ok(None),
    }
}

///
/// ### Dir.children
/// - children(path) -> [String]
///
/// Same as `Dir.entries` but excludes the `"."` and `".."` entries.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Dir/s/children.html]
/// List a directory's entry names as raw byte vectors (no "." / "..").
fn read_dir_names(globals: &Globals, path: &RStringInner) -> Result<Vec<Vec<u8>>> {
    use std::os::unix::ffi::OsStrExt;
    let dir = FilePath::new(path);
    let mut result = vec![];
    for entry in std::fs::read_dir(&dir)
        .map_err(|e| MonorubyErr::errno_with_path(&globals.store, &e, "dir_initialize", &dir))?
    {
        let entry = entry.map_err(|e| {
            MonorubyErr::errno_with_path(&globals.store, &e, "dir_initialize", &dir)
        })?;
        result.push(entry.file_name().as_os_str().as_bytes().to_vec());
    }
    Ok(result)
}

///
/// ### Dir.foreach
/// - foreach(path) {|name| ... } -> nil
/// - foreach(path) -> Enumerator
///
/// Yields each entry name (including `"."` and `".."`) under `path` to the
/// block. Without a block, returns an Array (Enumerator is not yet
/// supported).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Dir/s/foreach.html]
#[monoruby_builtin]
fn foreach(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    arg0: Value,
    #[kw(encoding)] enc_val: Option<Value>,
) -> Result<Value> {
    // Without a block, return a (lazy, size-less) Enumerator that replays
    // `Dir.foreach(path)` when iterated — matching CRuby, which defers the
    // directory read (and any ENOENT) until enumeration.
    let Some(bh) = lfp.block() else {
        // The Enumerator replays the keyword as a keyword (#1467),
        // so `encoding:` needs no spare positional to ride in — and
        // `Dir.foreach(path, enc)` is the ArgumentError CRuby raises.
        let method = IdentId::get_id("foreach");
        let kw = match enc_val.filter(|e| !e.is_nil()) {
            Some(e) => {
                let mut map = RubyMap::default();
                map.insert(Value::symbol_from_str("encoding"), e, vm, globals)?;
                Some(Hashmap::new(Value::hash(map)))
            }
            None => None,
        };
        return vm.generate_enumerator_with_kw(method, lfp.self_val(), vec![arg0], kw, pc);
    };
    let path = arg0.coerce_to_path_rstring(vm, globals)?;
    super::file::check_path_encoding(globals, &path)?;
    let enc_obj = entries_enc_obj(vm, globals, enc_val)?;
    let mut names: Vec<Vec<u8>> = vec![b".".to_vec(), b"..".to_vec()];
    names.extend(read_dir_names(globals, &path)?);
    // The block is resolved before the name Strings are made: a `to_proc`
    // it needs runs Ruby, and until they are on the temp stack below
    // nothing roots them.
    let p = vm.get_block_data(globals, bh)?;
    let entries: Vec<Value> = names
        .into_iter()
        .map(|n| external_str_with_enc(globals, n, enc_obj))
        .collect();
    // Root the not-yet-yielded name strings: the block body reaches
    // safepoints, and a bare Rust `Vec<Value>` is invisible to the GC
    // mark phase (caught by the true `gc-stress` mode).
    vm.with_temp_scope(|vm| {
        vm.temp_array_new(entries.len());
        vm.temp_array_extend_from_slice(&entries);
        for name in entries {
            vm.invoke_block(globals, &p, &[name])?;
        }
        Ok(Value::nil())
    })
}

///
/// ### Dir.rmdir / Dir.delete / Dir.unlink
///
/// [https://docs.ruby-lang.org/ja/latest/method/Dir/s/rmdir.html]
#[monoruby_builtin]
fn rmdir(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let rs = arg0.coerce_to_path_rstring(vm, globals)?;
    super::file::check_path_encoding(globals, &rs)?;
    let path = FilePath::new(&rs).without_trailing_slashes();
    std::fs::remove_dir(&path)
        .map_err(|e| MonorubyErr::errno_with_path(&globals.store, &e, "dir_s_rmdir", &path))?;
    Ok(Value::integer(0))
}

///
/// ### Dir.mkdir
///
/// - mkdir(path, mode = 0777) -> 0
///
/// [https://docs.ruby-lang.org/ja/latest/method/Dir/s/mkdir.html]
#[monoruby_builtin]
fn mkdir(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    let rs = arg0.coerce_to_path_rstring(vm, globals)?;
    super::file::check_path_encoding(globals, &rs)?;
    let path = FilePath::new(&rs).without_trailing_slashes();
    let mode = if let Some(m) = arg1 {
        m.coerce_to_int_i64(vm, globals)? as u32
    } else {
        0o777
    };
    match std::fs::DirBuilder::new().mode(mode).create(&path) {
        Ok(()) => Ok(Value::integer(0)),
        Err(e) => Err(MonorubyErr::errno_with_path(
            &globals.store,
            &e,
            "dir_s_mkdir",
            &path,
        )),
    }
}

/// `File::FNM_*` flag bits honoured by `Dir.glob`.
const FNM_NOESCAPE: i64 = 1;
const FNM_DOTMATCH: i64 = 4;
const FNM_CASEFOLD: i64 = 8;

/// Translate `Dir.glob`'s Integer flags into the per-segment matcher
/// flags. macOS's default filesystem is case-insensitive; CRuby
/// compiles with `HAVE_CASEFOLD_FILESYSTEM` there and folds every
/// glob, so mirror that.
fn seg_flags(flags: i64) -> u32 {
    use super::fnmatch as fm;
    let mut f = 0;
    if flags & FNM_DOTMATCH != 0 {
        f |= fm::FNM_DOTMATCH;
    }
    if flags & FNM_NOESCAPE != 0 {
        f |= fm::FNM_NOESCAPE;
    }
    if flags & FNM_CASEFOLD != 0 {
        f |= fm::FNM_CASEFOLD;
    }
    #[cfg(target_os = "macos")]
    {
        f |= fm::FNM_CASEFOLD;
    }
    f
}

#[derive(Debug, Clone)]
struct PathPair {
    /// Filesystem path (used for directory reads / existence checks).
    path: PathBuf,
    /// The user-facing match, built verbatim from the pattern: `.` /
    /// `..` components and doubled slashes are preserved exactly as
    /// written (CRuby glob output). Bytes, as the file names in it are.
    full: Vec<u8>,
}

impl PathPair {
    fn new(path: PathBuf, full: Vec<u8>) -> Self {
        Self { path, full }
    }

    /// Append one output component with a separator (unless at the
    /// very start or just after the slashes of the absolute root). A preceding
    /// [`Self::extra_slash`] shows through as a doubled `/`.
    fn push_out(&mut self, name: &[u8]) {
        if !self.full.iter().all(|&b| b == b'/') {
            self.full.push(b'/');
        }
        self.full.extend_from_slice(name);
    }

    fn push(&mut self, name: &[u8]) {
        use std::os::unix::ffi::OsStrExt;
        self.path.push(std::ffi::OsStr::from_bytes(name));
        self.push_out(name);
    }

    /// An interior empty pattern segment (`a//b`): the extra `/` is
    /// preserved in the output verbatim.
    fn extra_slash(&mut self) {
        self.full.push(b'/');
    }
}

#[derive(Debug, Clone, PartialEq)]
enum PathComponent {
    /// A literal name or single-level glob pattern (matched with
    /// [`super::fnmatch::match_segment`]).
    Name(Vec<u8>),
    /// `..` — go up one directory.
    Parent,
    /// `.` — stay in current directory.
    Current,
    /// An interior empty segment (`a//b`) — preserved in the output.
    ExtraSlash,
    /// A `**` segment followed by `/` — match zero or more directory
    /// levels recursively.
    Globstar,
}

///
/// ### Dir.glob
///
/// - glob(pattern, flags = 0, base: nil, sort: true) -> [String]
/// - glob(pattern, flags = 0, base: nil, sort: true) {|file| ...} -> nil
///
/// `pattern` may be a String or an Array of Strings.
/// Supported flags: `File::FNM_DOTMATCH` (4) — include dot-files in wildcards.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Dir/s/glob.html]
#[monoruby_builtin]
fn glob(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    pat_val: Value,
    arg1: Option<Value>,
    #[kw(base)] base_: Option<Value>,
    #[kw(sort)] sort_: Option<Value>,
    #[kw(flags)] flags_: Option<Value>,
) -> Result<Value> {
    // `flags:` keyword wins over the positional flags argument
    // (core/dir/glob_spec.rb "prefers the keyword argument").
    // (`def self.glob(pattern, _flags = 0, flags: _flags, …)`, read with
    // NUM2INT: a `flags: nil` is a TypeError like any other nil.)
    let flags = if let Some(f) = flags_ {
        f.num2long(vm, globals)?
    } else {
        match arg1 {
            Some(f) => f.num2long(vm, globals)?,
            None => 0,
        }
    };
    let base = if let Some(base) = base_
        && !base.is_nil()
    {
        Some(
            base.coerce_to_path_rstring(vm, globals)?
                .as_bytes()
                .to_vec(),
        )
    } else {
        None
    };
    let sort = validate_sort(globals, sort_)?;

    // Accept a single String pattern or an Array of String patterns.
    // A NUL byte raises ArgumentError; the message differs between the
    // single-String form ("nul-separated glob pattern is deprecated")
    // and the Array form ("path name contains null byte"), matching
    // CRuby.
    let patterns: Vec<(Vec<u8>, crate::value::Encoding)> = if pat_val.is_array_ty() {
        pat_val
            .as_array_inner()
            .iter()
            .map(|v| {
                let s = glob_pattern(vm, globals, *v)?;
                reject_array_pattern_nul(&s.0)?;
                Ok(s)
            })
            .collect::<Result<_>>()?
    } else {
        let s = glob_pattern(vm, globals, pat_val)?;
        reject_single_pattern_nul(&s.0)?;
        vec![s]
    };

    let all_matches = glob_impl(patterns, flags, base, sort)?;

    if let Some(bh) = lfp.block() {
        let data = vm.get_block_data(globals, bh)?;
        for m in all_matches {
            vm.invoke_block(globals, &data, &[Value::string_from_inner(m)])?;
        }
        Ok(Value::nil())
    } else {
        Ok(Value::array_from_iter(
            all_matches.into_iter().map(Value::string_from_inner),
        ))
    }
}

///
/// ### Dir.[]
///
/// - self[*pattern, base: nil, sort: true] -> [String]
///
/// Supported flags: `File::FNM_DOTMATCH` (4) — include dot-files in wildcards.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Dir/s/glob.html]
#[monoruby_builtin]
fn glob2(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] pat_val: Array,
    #[kw(base)] base_: Option<Value>,
    #[kw(sort)] sort_: Option<Value>,
) -> Result<Value> {
    let flags = 0;
    let base = if let Some(base) = base_
        && !base.is_nil()
    {
        Some(
            base.coerce_to_path_rstring(vm, globals)?
                .as_bytes()
                .to_vec(),
        )
    } else {
        None
    };
    let sort = validate_sort(globals, sort_)?;

    // `Dir[pat]` with a single argument behaves like `Dir.glob(pat)`
    // (single-String NUL message); with several it behaves like the
    // Array form.
    let single = pat_val.len() == 1;
    let patterns: Vec<(Vec<u8>, crate::value::Encoding)> = pat_val
        .iter()
        .map(|v| {
            let s = glob_pattern(vm, globals, *v)?;
            if single {
                reject_single_pattern_nul(&s.0)?;
            } else {
                reject_array_pattern_nul(&s.0)?;
            }
            Ok(s)
        })
        .collect::<Result<_>>()?;

    let all_matches: Vec<RStringInner> = glob_impl(patterns, flags, base, sort)?;

    lfp.expect_no_block()?;
    Ok(Value::array_from_iter(
        all_matches.into_iter().map(|s| Value::string_from_inner(s)),
    ))
}

/// Validate a `sort:` keyword argument. CRuby accepts only `true`/`false`
/// (or an absent argument, defaulting to `true`); anything else raises
/// `ArgumentError: expected true or false as sort: <inspect>`.
fn validate_sort(globals: &Globals, arg: Option<Value>) -> Result<bool> {
    match arg {
        None => Ok(true),
        Some(v) if v == Value::bool(true) => Ok(true),
        Some(v) if v == Value::bool(false) => Ok(false),
        Some(v) => Err(MonorubyErr::argumenterr(format!(
            "expected true or false as sort: {}",
            v.inspect(&globals.store)
        ))),
    }
}

/// A single-String glob pattern containing a NUL byte. CRuby reports
/// this with a glob-specific (deprecation) message.
fn reject_single_pattern_nul(s: &[u8]) -> Result<()> {
    if s.contains(&0) {
        return Err(MonorubyErr::argumenterr(
            "nul-separated glob pattern is deprecated",
        ));
    }
    Ok(())
}

/// An Array element / multi-argument glob pattern containing a NUL byte.
/// CRuby reports this with the generic string→path null-byte message.
fn reject_array_pattern_nul(s: &[u8]) -> Result<()> {
    if s.contains(&0) {
        return Err(MonorubyErr::argumenterr("path name contains null byte"));
    }
    Ok(())
}

/// Coerce one glob pattern, keeping its bytes and the encoding it is
/// read in, which tags the results too. An ASCII-incompatible pattern
/// encoding raises CRuby's `Encoding::CompatibilityError` ("… UTF-16BE
/// and US-ASCII"); a US-ASCII one stands for the file-system encoding,
/// or BINARY when that is US-ASCII as well (`rb_glob`'s `enc`).
fn glob_pattern(
    vm: &mut Executor,
    globals: &mut Globals,
    v: Value,
) -> Result<(Vec<u8>, crate::value::Encoding)> {
    use crate::value::Encoding as E;
    let rs = v.coerce_to_path_rstring_allow_nul(vm, globals)?;
    let mut enc = rs.encoding();
    if !enc.is_ascii_compatible() {
        return Err(MonorubyErr::incompatible_encoding(
            &globals.store,
            enc,
            E::UsAscii,
        ));
    }
    if enc == E::UsAscii {
        enc = match super::file::filesystem_encoding(globals) {
            E::UsAscii => E::Ascii8,
            fs => fs,
        };
    }
    Ok((rs.as_bytes().to_vec(), enc))
}

fn glob_impl(
    patterns: Vec<(Vec<u8>, crate::value::Encoding)>,
    flags: i64,
    base: Option<Vec<u8>>,
    sort: bool,
) -> Result<Vec<RStringInner>> {
    let noescape = flags & FNM_NOESCAPE != 0;
    let mut all_matches = vec![];
    for (pattern, enc) in &patterns {
        // Brace alternations expand first, in source order, and each
        // expansion contributes its own (individually sorted) result
        // group — duplicates across groups are kept (CRuby:
        // `Dir.glob("{a,a}")` lists `a` twice).
        for pat in super::fnmatch::expand_braces(pattern, *enc, noescape) {
            let mut matches = vec![];
            process_glob_pattern(&pat, *enc, base.as_deref(), flags, &mut matches)?;
            if sort {
                matches.sort();
            }
            // Matches keep their bytes and inherit the pattern's
            // encoding (glob_spec.rb "preserves the encoding of the
            // path"), valid in it or not (#2243).
            all_matches.extend(
                matches
                    .into_iter()
                    .map(|m| RStringInner::from_encoding(&m, *enc)),
            );
        }
    }
    Ok(all_matches)
}

/// Parse one (brace-free) glob pattern and append matches.
fn process_glob_pattern(
    pattern: &[u8],
    enc: crate::value::Encoding,
    base: Option<&[u8]>,
    flags: i64,
    matches: &mut Vec<Vec<u8>>,
) -> Result<()> {
    use std::os::unix::ffi::OsStrExt;
    if pattern.is_empty() {
        // Empty pattern matches nothing (CRuby behavior).
        return Ok(());
    }

    let mut segments: Vec<&[u8]> = pattern.split(|&b| b == b'/').collect();
    let absolute = segments.len() > 1 && segments[0].is_empty();
    if absolute {
        segments.remove(0);
    }
    // Trailing separators: `a/` matches only directories and the
    // separators are preserved in the output (`a//` → `"a//"`).
    let mut trailing = 0usize;
    while segments.last().is_some_and(|s| s.is_empty()) {
        segments.pop();
        trailing += 1;
    }
    if absolute && segments.is_empty() {
        // The pattern was just "/" (or "//"…).
        matches.push(vec![b'/'; trailing]);
        return Ok(());
    }

    // A relative pattern needs the working directory, which may have
    // been removed under the process (another process cleaning a shared
    // scratch dir): nothing matches then, rather than a panic.
    let cwd = || std::env::current_dir().ok();
    let root = if absolute {
        PathPair::new(PathBuf::from("/"), b"/".to_vec())
    } else if let Some(base) = base {
        let Some(mut p) = cwd() else { return Ok(()) };
        p.push(std::ffi::OsStr::from_bytes(base));
        match p.canonicalize() {
            Ok(p) => PathPair::new(p, vec![]),
            Err(_) => return Ok(()),
        }
    } else {
        let Some(p) = cwd() else { return Ok(()) };
        PathPair::new(p, vec![])
    };

    let mut components: Vec<PathComponent> = vec![];
    for seg in &segments {
        match *seg {
            b"." => components.push(PathComponent::Current),
            b".." => components.push(PathComponent::Parent),
            // Interior empty segment: an extra `/` in the output —
            // except right after `**`, which swallows it
            // (`a/**//b` prints single-slashed).
            b"" => {
                if components.last() != Some(&PathComponent::Globstar) {
                    components.push(PathComponent::ExtraSlash);
                }
            }
            b"**" => components.push(PathComponent::Globstar),
            s => components.push(PathComponent::Name(s.to_vec())),
        }
    }
    // A trailing `**` with no `/` after it behaves like `*` — just this
    // level (CRuby: `Dir.glob("**") == Dir.glob("*")`).
    if trailing == 0 && components.last() == Some(&PathComponent::Globstar) {
        components.pop();
        components.push(PathComponent::Name(b"*".to_vec()));
    }
    // `**//` prints a single trailing slash.
    if trailing > 1 && components.last() == Some(&PathComponent::Globstar) {
        trailing = 1;
    }

    traverse_dir(
        root,
        components,
        trailing,
        base.is_some(),
        Reached::default(),
        matches,
        (seg_flags(flags), enc),
    )
}

/// How the current traversal position was reached — drives CRuby's
/// rules for synthesizing the "." entry (probed on 4.0.2).
#[derive(Debug, Clone, Copy, Default)]
struct Reached {
    /// A wildcard component has matched an entry, or a `**` has
    /// descended a level: the prefix is no longer a concrete
    /// (literal) path.
    wildcard: bool,
    /// A `**` component was crossed (even at zero levels).
    globstar: bool,
}

/// `sf` is the matcher's flags and the encoding the pattern is read in.
fn traverse_dir(
    mut path: PathPair,
    mut glob_rest: Vec<PathComponent>,
    trailing: usize,
    base_given: bool,
    reached: Reached,
    matches: &mut Vec<Vec<u8>>,
    sf: (u32, crate::value::Encoding),
) -> Result<()> {
    use std::os::unix::ffi::OsStrExt;
    let (flags, enc) = sf;
    let dotmatch = flags & super::fnmatch::FNM_DOTMATCH != 0;
    // Whether *path* is an entry its directory was read to find, so that it
    // is known to exist.
    let mut listed = true;
    loop {
        if glob_rest.is_empty() {
            if trailing > 0 {
                // Only directories match a trailing `/`, and the
                // separators show up in the output.
                if path.path.is_dir() {
                    if path.full.is_empty() {
                        // `**/` matching zero levels: with `base:` CRuby
                        // reports the base directory itself as "/";
                        // without it, nothing.
                        if base_given {
                            matches.push(b"/".to_vec());
                        }
                    } else if path.full == b"/" {
                        matches.push(b"/".to_vec());
                    } else {
                        let mut m = path.full.clone();
                        m.extend(std::iter::repeat_n(b'/', trailing));
                        matches.push(m);
                    }
                }
            } else if listed || path.path.symlink_metadata().is_ok() {
                matches.push(path.full);
            }
            return Ok(());
        }
        match glob_rest.remove(0) {
            // Left to the system call that reads the path: what `..` names
            // after a symbolic link is not in the text, and neither is
            // anything below a file.
            PathComponent::Parent => {
                path.push(b"..");
                listed = false;
            }
            PathComponent::Current => {
                path.push(b".");
                listed = false;
            }
            PathComponent::ExtraSlash => {
                path.extra_slash();
            }

            // `**/` — match zero or more directory levels.
            PathComponent::Globstar => {
                // Zero levels: apply remaining components here.
                traverse_dir(
                    path.clone(),
                    glob_rest.clone(),
                    trailing,
                    base_given,
                    Reached {
                        globstar: true,
                        ..reached
                    },
                    matches,
                    sf,
                )?;

                // One or more levels: descend into each subdirectory and
                // keep the `**`. Dot-directories are skipped without
                // FNM_DOTMATCH; symlinked directories are not followed
                // (`file_type` does not traverse the link), like CRuby.
                let entries = match std::fs::read_dir(&path.path) {
                    Ok(e) => e,
                    Err(_) => return Ok(()),
                };
                let mut dirs: Vec<Vec<u8>> = entries
                    .flatten()
                    .filter_map(|e| {
                        let ft = e.file_type().ok()?;
                        if !ft.is_dir() {
                            return None;
                        }
                        let name = e.file_name().as_bytes().to_vec();
                        if name.starts_with(b".") && !dotmatch {
                            return None;
                        }
                        Some(name)
                    })
                    .collect();
                dirs.sort();
                for name in dirs {
                    let mut new_path = path.clone();
                    new_path.push(&name);
                    let mut new_glob = vec![PathComponent::Globstar];
                    new_glob.extend(glob_rest.iter().cloned());
                    traverse_dir(
                        new_path,
                        new_glob,
                        trailing,
                        base_given,
                        Reached {
                            wildcard: true,
                            globstar: true,
                        },
                        matches,
                        sf,
                    )?;
                }
                return Ok(());
            }

            // Literal name or single-level glob pattern for one segment.
            PathComponent::Name(pat) => {
                let entries = match std::fs::read_dir(&path.path) {
                    Ok(e) => e,
                    Err(_) => return Ok(()),
                };
                // The leading-period guard lives in the matcher: `*`
                // skips dot-entries unless the pattern itself starts
                // with `.` or FNM_DOTMATCH is set.
                let mut names: Vec<Vec<u8>> = entries
                    .flatten()
                    .filter_map(|e| {
                        let name = e.file_name().as_bytes().to_vec();
                        super::fnmatch::match_segment(&pat, &name, enc, flags).then_some(name)
                    })
                    .collect();
                // Synthesize "." (read_dir omits it; ".." is never
                // reported, CRuby 3.1+). CRuby's rules, probed on 4.0.2:
                // "." appears only under a concrete (all-literal) prefix
                // — `Dir.glob("nested/*", DOTMATCH)` has "nested/." but
                // `Dir.glob("nest*/*", DOTMATCH)` does not — and, for
                // dot-leading patterns without FNM_DOTMATCH, only when
                // no `**` was crossed (`nested/**/.*` omits "nested/.",
                // `nested/.*` includes it).
                let starts_dot = pat.starts_with(b".");
                let allow_dot =
                    !reached.wildcard && (dotmatch || (starts_dot && !reached.globstar));
                if allow_dot && super::fnmatch::match_segment(&pat, b".", enc, flags) {
                    names.push(b".".to_vec());
                }
                names.sort();
                let pat_meta = super::fnmatch::has_meta(&pat, enc);
                for name in names {
                    let mut new_path = path.clone();
                    new_path.push(&name);
                    traverse_dir(
                        new_path,
                        glob_rest.clone(),
                        trailing,
                        base_given,
                        Reached {
                            wildcard: reached.wildcard || pat_meta,
                            ..reached
                        },
                        matches,
                        sf,
                    )?;
                }
                return Ok(());
            }
        }
    }
}

///
/// ### Dir.home
///
/// - home -> String | nil
/// - [NOT SUPPORTED] home(user) -> String | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Dir/s/home.html]
#[monoruby_builtin]
fn home(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    // With a username argument, return that user's home directory. An unknown
    // user raises ArgumentError (core/dir/home_spec.rb), matching CRuby.
    if let Some(arg) = arg0
        && !arg.is_nil()
    {
        let user = arg
            .coerce_to_path_rstring(vm, globals)?
            .to_str()?
            .to_string();
        let c_user = std::ffi::CString::new(user.as_bytes())
            .map_err(|_| MonorubyErr::argumenterr("user name cannot contain NUL"))?;
        // SAFETY: `getpwnam` reads the passwd DB for the NUL-terminated name
        // and returns a pointer into a static buffer (or null when unknown);
        // we only read `pw_dir` immediately, before any other libc call.
        let dir = unsafe {
            let pw = libc::getpwnam(c_user.as_ptr());
            if pw.is_null() {
                return Err(MonorubyErr::argumenterr(format!(
                    "user {} doesn't exist",
                    user
                )));
            }
            std::ffi::CStr::from_ptr((*pw).pw_dir).to_bytes().to_vec()
        };
        let enc = super::file::filesystem_encoding(globals);
        return Ok(super::file::path_value(&dir, enc));
    }
    let home = match dirs::home_dir() {
        Some(home) => home,
        None => return Ok(Value::nil()),
    };
    // CRuby's `copy_home_path` associates the raw bytes with the
    // filesystem encoding — a plain associate, as `File.readlink` does.
    let enc = super::file::filesystem_encoding(globals);
    Ok(super::file::path_value(
        super::file::pathbuf_bytes(&home),
        enc,
    ))
}

///
/// ### Dir.getwd
///
/// - getwd -> String
/// - pwd -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Dir/s/getwd.html]
#[monoruby_builtin]
fn pwd(_: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    let cwd = std::env::current_dir().unwrap();
    let bytes = super::file::pathbuf_bytes(&cwd);
    // CRuby's `rb_dir_getwd` switches on the filesystem encoding: a
    // US-ASCII one becomes ASCII-8BIT *unconditionally* — whether or
    // not the path is all-ASCII, unlike the directory-entry rule — and
    // every other one is associated as is. The association is plain, so
    // bytes that are invalid under a UTF-8 filesystem encoding stay
    // UTF-8 and invalid rather than falling back to BINARY
    // (core/dir/pwd_spec.rb).
    let enc = match super::file::filesystem_encoding(globals) {
        crate::value::Encoding::UsAscii => crate::value::Encoding::Ascii8,
        e => e,
    };
    Ok(super::file::path_value(bytes, enc))
}

///
/// ### Dir.chdir
///
/// - chdir -> 0
/// - chdir(path) -> 0
/// - chdir {|path| ... } -> object
/// - chdir(path) {|path| ... } -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Dir/s/chdir.html]
#[monoruby_builtin]
fn chdir(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let (path, path_val) = if let Some(path) = arg0 {
        let rs = path.coerce_to_path_rstring(vm, globals)?;
        super::file::check_path_encoding(globals, &rs)?;
        let enc = rs.encoding();
        (
            FilePath::new(&rs),
            super::file::path_value(rs.as_bytes(), enc),
        )
    } else {
        let home = dirs::home_dir().unwrap();
        let v = super::file::path_value(
            super::file::pathbuf_bytes(&home),
            crate::value::Encoding::UTF8,
        );
        (FilePath::new(v.as_rstring_inner()), v)
    };
    if let Some(bh) = lfp.block() {
        // `path_val`, a fresh String, lives only in this local until the
        // block gets it, and a `to_proc` of the block runs Ruby: root it.
        let data = vm.with_temp_scope(|vm| {
            vm.temp_push(path_val);
            vm.get_block_data(globals, bh)
        })?;
        let old_pwd = std::env::current_dir().unwrap();
        match std::env::set_current_dir(&path) {
            Ok(_) => {}
            Err(err) => {
                // The block form fails inside `dir_chdir0`, where the
                // argument form has already reported `chdir_path`.
                return Err(MonorubyErr::errno_with_path(
                    &globals.store,
                    &err,
                    "dir_chdir0",
                    &path,
                ));
            }
        }
        let res = vm.invoke_block(globals, &data, &[path_val]);
        // Restoring the original directory can itself fail (it may have
        // been removed inside the block); CRuby surfaces that Errno
        // (core/dir/chdir_spec.rb "raises an Errno::ENOENT if the
        // original directory no longer exists").
        match std::env::set_current_dir(&old_pwd) {
            Ok(_) => res,
            Err(err) => {
                res?;
                Err(MonorubyErr::errno_with_path(
                    &globals.store,
                    &err,
                    "dir_chdir0",
                    (super::file::pathbuf_bytes(&old_pwd), Encoding::UTF8),
                ))
            }
        }
    } else {
        std::env::set_current_dir(&path)
            .map_err(|e| MonorubyErr::errno_with_path(&globals.store, &e, "chdir_path", &path))?;
        Ok(Value::integer(0))
    }
}

///
/// ### Dir.exist?
///
/// - exist?(path) -> bool
///
/// Returns `true` if the given path exists and is a directory, `false` otherwise.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Dir/s/exist=3f.html]
#[monoruby_builtin]
fn exist(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let rs = arg0.coerce_to_path_rstring(vm, globals)?;
    super::file::check_path_encoding(globals, &rs)?;
    let path = super::file::bytes_to_pathbuf(rs.as_bytes());
    Ok(Value::bool(path.is_dir()))
}

///
/// ### Dir.entries
///
/// - entries(path) -> [String]
///
/// Returns an array containing all of the filenames in the given directory.
/// Includes "." and ".." entries.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Dir/s/entries.html]
#[monoruby_builtin]
fn entries(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    #[kw] encoding: Option<Value>,
) -> Result<Value> {
    let path = arg0.coerce_to_path_rstring(vm, globals)?;
    super::file::check_path_encoding(globals, &path)?;
    let enc_obj = entries_enc_obj(vm, globals, encoding)?;
    let mut names: Vec<Vec<u8>> = vec![b".".to_vec(), b"..".to_vec()];
    names.extend(read_dir_names(globals, &path)?);
    let result: Vec<Value> = names
        .into_iter()
        .map(|n| external_str_with_enc(globals, n, enc_obj))
        .collect();
    Ok(Value::array_from_vec(result))
}

///
/// ### Dir.__open_fd (internal)
///
/// Open `path` with `O_RDONLY|O_DIRECTORY|O_CLOEXEC` and return the fd.
/// `func` is the C function a failure names (`dir_initialize`).
/// Backs `Dir#initialize` in builtins/dir.rb.
#[monoruby_builtin]
fn dir_open_fd(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    func: Option<Value>,
) -> Result<Value> {
    let path = arg0.coerce_to_path_rstring(vm, globals)?;
    let func = func.map(|f| f.to_s(&globals.store));
    super::file::check_path_encoding(globals, &path)?;
    if path.as_bytes().contains(&0) {
        return Err(MonorubyErr::argumenterr("path name contains null byte"));
    }
    let c = std::ffi::CString::new(path.as_bytes().to_vec()).unwrap();
    // SAFETY: open(2) with a NUL-terminated path; the fd's ownership moves
    // to the Ruby-side Dir object (closed via Dir.__close_fd).
    let fd = unsafe {
        libc::open(
            c.as_ptr(),
            libc::O_DIRECTORY | libc::O_RDONLY | libc::O_CLOEXEC,
        )
    };
    if fd < 0 {
        let err = std::io::Error::last_os_error();
        return Err(MonorubyErr::errno_with_path(
            &globals.store,
            &err,
            func.as_deref().unwrap_or("dir_initialize"),
            (path.as_bytes(), path.encoding()),
        ));
    }
    Ok(Value::integer(fd as i64))
}

///
/// ### Dir.__close_fd (internal)
///
/// close(2) a directory fd, surfacing failures the way CRuby's
/// `closedir` does (`Errno::EBADF: Bad file descriptor - closedir`).
#[monoruby_builtin]
fn dir_close_fd(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let fd = arg0.num2long(vm, globals)? as i32;
    // SAFETY: close(2); an invalid fd is reported via errno, not UB.
    let rc = unsafe { libc::close(fd) };
    if rc != 0 {
        let err = std::io::Error::last_os_error();
        return Err(MonorubyErr::errno_with_msg(
            &globals.store,
            &err,
            "closedir",
        ));
    }
    Ok(Value::nil())
}

///
/// ### Dir.__entries_fd (internal)
///
/// Entry names (including "." and "..") of the directory open at `fd`,
/// tagged/transcoded per the optional `encoding` argument.
#[monoruby_builtin]
fn dir_entries_fd(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let fd = arg0.num2long(vm, globals)? as i32;
    let enc_obj = entries_enc_obj(vm, globals, Some(arg1))?;
    let entries = read_entries_via_fd(globals, fd, enc_obj)?;
    Ok(Value::array_from_vec(entries))
}

/// Read the `@path` ivar set by Ruby-side `Dir#initialize`.
fn dir_path_ivar(globals: &Globals, self_: Value) -> Result<FilePath> {
    match globals.store.get_ivar(self_, IdentId::get_id("/__path")) {
        Some(v) if let Some(path) = v.is_rstring() => Ok(FilePath::new(&path)),
        _ => Err(MonorubyErr::ioerr("uninitialized Dir")),
    }
}

//fn dir_check_closed(globals: &Globals, self_: Value) -> Result<()> {
//    let v = globals
//        .store
//        .get_ivar(self_, IdentId::get_id("/__closed"));
//    if v.map(|v| v.as_bool()).unwrap_or(false) {
//        Err(MonorubyErr::ioerr("closed directory"))
//    } else {
//        Ok(())
//    }
//}

///
/// ### Dir#chdir
/// - chdir -> 0
/// - chdir { ... } -> Object
///
/// Changes the working directory to the directory represented by self.
/// Without a block, the change persists until another `chdir` is issued.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Dir/i/chdir.html]
#[monoruby_builtin]
fn dir_inst_chdir(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let path = dir_path_ivar(globals, lfp.self_val())?;
    let saved = if lfp.block().is_some() {
        Some(
            std::env::current_dir()
                .map_err(|e| MonorubyErr::errno_with_msg(&globals.store, &e, "."))?,
        )
    } else {
        None
    };
    std::env::set_current_dir(&path)
        .map_err(|e| MonorubyErr::errno_with_path(&globals.store, &e, "rb_dir_s_chdir", &path))?;
    if let Some(bh) = lfp.block() {
        let result = vm.invoke_block_once(globals, bh, &[lfp.self_val()]);
        if let Some(prev) = saved {
            let _ = std::env::set_current_dir(&prev);
        }
        return result;
    }
    Ok(Value::integer(0))
}

///
/// ### Dir.fchdir
/// - fchdir(fd) -> 0
/// - fchdir(fd) { ... } -> Object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Dir/s/fchdir.html]
#[monoruby_builtin]
fn fchdir(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let fd = arg0.num2long(vm, globals)? as i32;
    let saved = if lfp.block().is_some() {
        Some(
            std::env::current_dir()
                .map_err(|e| MonorubyErr::errno_with_msg(&globals.store, &e, "."))?,
        )
    } else {
        None
    };
    // SAFETY: fchdir(2) is a POSIX system call. Invalid fds surface as EBADF.
    let rc = unsafe { libc::fchdir(fd) };
    if rc != 0 {
        let err = std::io::Error::last_os_error();
        // CRuby tags the SystemCallError message with the syscall name, e.g.
        // "Bad file descriptor - fchdir" (core/dir/fchdir_spec.rb).
        return Err(MonorubyErr::errno_with_msg(&globals.store, &err, "fchdir"));
    }
    if let Some(bh) = lfp.block() {
        let result = vm.invoke_block_once(globals, bh, &[]);
        if let Some(prev) = saved {
            let _ = std::env::set_current_dir(&prev);
        }
        return result;
    }
    Ok(Value::integer(0))
}

///
/// ### Dir.chroot
/// - chroot(path) -> 0
///
/// Changes the root directory for the process. Requires CAP_SYS_CHROOT
/// (typically root); raises `Errno::EPERM` otherwise.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Dir/s/chroot.html]
#[monoruby_builtin]
fn chroot(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let path = arg0.coerce_to_path_rstring(vm, globals)?;
    let c = std::ffi::CString::new(path.as_bytes())
        .map_err(|_| MonorubyErr::argumenterr("path contains NUL byte"))?;
    // SAFETY: chroot(2) is a POSIX system call. Failures surface via errno.
    let rc = unsafe { libc::chroot(c.as_ptr()) };
    if rc != 0 {
        let err = std::io::Error::last_os_error();
        return Err(MonorubyErr::errno_with_path(
            &globals.store,
            &err,
            "dir_s_chroot",
            (path.as_bytes(), path.encoding()),
        ));
    }
    Ok(Value::integer(0))
}

#[cfg(test)]
mod tests;
