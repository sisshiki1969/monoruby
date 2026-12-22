use std::os::unix::ffi::OsStrExt;

use super::*;

/// What `Globals::require_lib` resolved a `require` argument to.
pub(crate) enum RequireLoad {
    /// Not yet loaded: execute this body, then register it in
    /// `$LOADED_FEATURES` under the given canonical path.
    Load(Vec<u8>, std::path::PathBuf),
    /// A native extension (`src/ext.rs`): `dlopen` it and run its
    /// `Init_`, then register it in `$LOADED_FEATURES` under this path.
    Native(std::path::PathBuf),
    /// Provided under this path (`Globals::is_feature_provided`): listed
    /// in `$LOADED_FEATURES`, or a load still *in progress* — on this
    /// thread or another (features register once their body has run,
    /// and are tracked in `Globals::loading_features` until then);
    /// `Executor::require` uses the path to consult the loading registry
    /// and block until the first loader finishes (CRuby's per-feature
    /// load lock).
    AlreadyLoaded(std::path::PathBuf),
    /// A shared library that is not an extension monoruby can load —
    /// most likely one compiled for CRuby, such as a host gem's — and
    /// has no Ruby stand-in. Not registered. `Executor::require` asks
    /// the host-extension hook to rebuild it against the C API layer
    /// and otherwise raises `foreign_extension_error`.
    Foreign(std::path::PathBuf),
}

/// The `LoadError` for a `.so` monoruby cannot load
/// (`RequireLoad::Foreign`). The file exists, so `LoadError#path` is
/// nil, as for CRuby's failed `dlopen`.
pub(crate) fn foreign_extension_error(path: &std::path::Path) -> MonorubyErr {
    MonorubyErr::loaderr(
        format!(
            "cannot load such file -- {} (a C extension must be built against monoruby's C API headers, monoruby_capi/include)",
            path.display()
        ),
        PathBuf::new(),
    )
}

/// The candidate feature paths `require` may load for *path*, in
/// CRuby's priority order. `require` never loads a file under its bare
/// name unless it already ends in `.rb` or `.so`: both `require "x"`
/// and `require "x.ext"` mean `x(.ext).rb` first, then the native
/// variant (which monoruby serves from its stub tree).
fn require_candidates(path: &std::path::Path) -> Vec<PathBuf> {
    match path.extension().map(|e| e.as_bytes()) {
        Some(b"rb") => vec![path.to_path_buf()],
        // `require "x.so"` names the native extension whatever the
        // platform calls it: on macOS CRuby loads `x.bundle` for it, and
        // that is what mkmf built there (strscan's `lib/strscan.rb` asks
        // for `strscan.so`).
        Some(b"so") if cfg!(target_os = "macos") => {
            vec![path.to_path_buf(), path.with_extension("bundle")]
        }
        Some(b"so") => vec![path.to_path_buf()],
        Some(b"bundle") if cfg!(target_os = "macos") => vec![path.to_path_buf()],
        _ => {
            // Appended to the name as the bytes it is: it need not be
            // UTF-8 text (#2235).
            let with = |ext: &str| {
                let mut s = path.as_os_str().to_os_string();
                s.push(ext);
                PathBuf::from(s)
            };
            let mut cands = vec![with(".rb"), with(".so")];
            // CRuby's `DLEXT` on macOS, and so what mkmf names an
            // extension built there (`RbConfig::CONFIG["DLEXT"]`).
            if cfg!(target_os = "macos") {
                cands.push(with(".bundle"));
            }
            cands
        }
    }
}

/// The canonical (symlink-resolved) form of a `$LOAD_PATH` directory,
/// falling back to its lexically-normalized absolute form when the
/// directory doesn't exist. Uncached — callers go through
/// `Globals::canonical_dir_of_path`, which memoizes this.
/// Whether `cand` is a boot-time native feature whose Ruby half a bare
/// request still loads. CRuby lists `pathname.so` in `$LOADED_FEATURES`
/// from the start, yet `require "pathname"` loads `pathname.rb` (the
/// `find` / `rmtree` / `mktmpdir` methods) on top: an extensionless
/// request is only satisfied by a `.so` entry when no `.rb` is found.
/// A no-op stand-in such as a `fiber.rb` on the load path would be found
/// by that search, so the rule is kept to the features that have a real
/// Ruby half.
fn is_boot_native_with_rb_half(cand: &std::path::Path, request: &std::path::Path) -> bool {
    request.extension().is_none() && cand.as_os_str() == "pathname.so"
}

fn canonicalize_dir(dir: &std::path::Path) -> PathBuf {
    std::fs::canonicalize(dir).unwrap_or_else(|_| {
        lexically_normalize(&std::path::absolute(dir).unwrap_or_else(|_| dir.to_path_buf()))
    })
}

/// Expand a leading `~` to `$HOME` (CRuby's `require`/`load` shell
/// expansion). Paths without the tilde come back unchanged.
fn expand_tilde(path: &std::path::Path) -> PathBuf {
    let s = path.as_os_str().as_bytes();
    if s == b"~" || s.starts_with(b"~/") {
        if let Some(home) = std::env::var_os("HOME") {
            let mut out = PathBuf::from(home);
            if s.len() > 2 {
                out.push(std::ffi::OsStr::from_bytes(&s[2..]));
            }
            return out;
        }
    }
    path.to_path_buf()
}

/// Whether the request already names a loadable form (`.rb` / `.so`) —
/// such an as-given name matches `$LOADED_FEATURES` entries verbatim
/// (including manually stored relative forms like `"./x.rb"`), whereas
/// an extensionless request only falls back to its verbatim entry when
/// resolution fails.
fn has_loadable_ext(path: &std::path::Path) -> bool {
    match path.extension().map(|e| e.as_bytes()) {
        Some(b"rb") | Some(b"so") => true,
        Some(b"bundle") => cfg!(target_os = "macos"),
        _ => false,
    }
}

/// The stem of a `.so` candidate that can name an extension monoruby
/// ships (`ext::find_extension`): a bare one (`etc.so`), or one with a
/// single plain directory (`digest/md5.so`, CRuby's layout for an
/// extension of a library's family).
fn bare_native_stem(cand: &std::path::Path) -> Option<String> {
    if cand.extension().map(|e| e.as_bytes()) != Some(b"so") {
        return None;
    }
    let stem = cand.file_stem()?.to_string_lossy().into_owned();
    match cand.parent() {
        None => Some(stem),
        Some(p) if p.as_os_str().is_empty() => Some(stem),
        Some(p) => {
            let mut comps = p.components();
            match (comps.next(), comps.next()) {
                (Some(std::path::Component::Normal(dir)), None) => {
                    Some(format!("{}/{stem}", dir.to_string_lossy()))
                }
                _ => None,
            }
        }
    }
}

/// The stub pin: monoruby's own stand-ins, searched ahead of `$LOAD_PATH`
/// (see `Globals::search_candidate`).
/// The file names (last components) of every stand-in under the stub
/// tree, read once per process: a cheap first test for whether an
/// absolute `require` can name a stand-in at all
/// (`stand_in_override_of_absolute`).
fn stand_in_file_names() -> &'static std::collections::HashSet<std::ffi::OsString> {
    static NAMES: std::sync::OnceLock<std::collections::HashSet<std::ffi::OsString>> =
        std::sync::OnceLock::new();
    NAMES.get_or_init(|| {
        fn walk(dir: &std::path::Path, out: &mut std::collections::HashSet<std::ffi::OsString>) {
            let Ok(entries) = std::fs::read_dir(dir) else {
                return;
            };
            for entry in entries.flatten() {
                let p = entry.path();
                if p.is_dir() {
                    walk(&p, out);
                } else {
                    out.insert(entry.file_name());
                }
            }
        }
        let mut names = std::collections::HashSet::new();
        walk(stub_dir(), &mut names);
        names
    })
}

pub(crate) fn stub_dirs() -> [PathBuf; 2] {
    let stub_root = stub_dir();
    [stub_root.to_path_buf(), stub_root.join(ruby_platform())]
}

impl Globals {
    /// `dir/cand`, if it exists, as the *canonicalized* directory
    /// joined with the candidate as given: CRuby resolves symlinks in
    /// the `$LOAD_PATH` entry but never in the feature name, and that
    /// composite is what lands in `$LOADED_FEATURES`.
    fn probe(&self, dir: &std::path::Path, cand: &std::path::Path) -> Option<PathBuf> {
        if dir.join(cand).exists() {
            Some(self.canonical_dir_of_path(dir).join(cand))
        } else {
            None
        }
    }

    /// The canonical (symlink-resolved) form of a `$LOAD_PATH`
    /// directory, memoized in `canonical_dirs` — see that field for why
    /// this is worth caching and what the cache does not notice.
    fn canonical_dir_of_path(&self, dir: &std::path::Path) -> PathBuf {
        if let Some(canon) = self.canonical_dirs.borrow().get(dir) {
            return canon.clone();
        }
        // Resolved outside the borrow: `canonicalize` is a syscall, and
        // holding a `RefCell` borrow across one is how a re-entrant
        // caller would panic.
        let canon = canonicalize_dir(dir);
        self.canonical_dirs
            .borrow_mut()
            .insert(dir.to_path_buf(), canon.clone());
        canon
    }

    /// `ext::is_capi_extension`, memoized in `capi_extensions` — see that
    /// field for why. Only a native-library path is ever `dlopen`ed, so
    /// any other answers `false` without touching the filesystem.
    fn is_capi_extension(&self, path: &std::path::Path) -> bool {
        if !crate::ext::has_native_lib_ext(path) {
            return false;
        }
        let Some(stamp) = std::fs::metadata(path)
            .ok()
            .and_then(|m| Some((m.modified().ok()?, m.len())))
        else {
            return false;
        };
        if let Some(&(mtime, len, found)) = self.capi_extensions.borrow().get(path)
            && (mtime, len) == stamp
        {
            return found;
        }
        // Asked outside the borrow: `dlopen` runs the library's
        // constructors.
        let found = crate::ext::is_capi_extension(path);
        self.capi_extensions
            .borrow_mut()
            .insert(path.to_path_buf(), (stamp.0, stamp.1, found));
        found
    }

    ///
    /// Load external library.
    ///
    pub(crate) fn require_lib(
        &mut self,
        vm: &mut Executor,
        file_name: &std::path::Path,
        is_relative: bool,
    ) -> Result<RequireLoad> {
        let file_name = &expand_tilde(file_name);
        let path_str = file_name.to_string_lossy();

        // Absolute path: try to load directly. Candidate-major order:
        // the `.rb` verdict (loaded or loadable) is reached before the
        // native variant is even considered, so a stored `x.so` entry
        // doesn't block loading `x.rb` for an extensionless request.
        if path_str.starts_with('/') {
            for cand in require_candidates(file_name) {
                let canon = lexically_normalize(&cand);
                if self.is_feature_provided(&cand) || self.is_feature_provided(&canon) {
                    return Ok(RequireLoad::AlreadyLoaded(canon));
                }
                if canon.is_file()
                    && let Some(built) = self.stand_in_override_of_absolute(vm, &canon)
                {
                    if self.is_feature_provided(&built) {
                        return Ok(RequireLoad::AlreadyLoaded(built));
                    }
                    return self.require_lib_file(built);
                }
                if canon.is_file() {
                    return self.require_lib_file(canon);
                }
            }
            // The reported missing path is the lexically-normalized
            // request: `require_relative "../x"` joins its caller's dir
            // and CRuby reports (and stores in `LoadError#path`) the
            // collapsed form.
            return Err(MonorubyErr::cant_load(&lexically_normalize(file_name)));
        }

        // Relative path (starts with ./ or ../): resolve from CWD.
        if is_relative || path_str.starts_with("./") || path_str.starts_with("../") {
            if has_loadable_ext(file_name) && self.is_feature_provided(file_name) {
                return Ok(RequireLoad::AlreadyLoaded(file_name.into()));
            }
            // Lexically collapse `..` segments (CRuby expand_path
            // semantics): `bar/../x.rb` must resolve even when `bar`
            // doesn't exist on disk.
            let resolved = if let Ok(cwd) = std::env::current_dir() {
                lexically_normalize(&cwd.join(file_name))
            } else {
                file_name.into()
            };
            for cand in require_candidates(&resolved) {
                if cand.is_file() {
                    return self.require_lib_file(cand);
                }
            }
            // An extensionless verbatim entry converts the miss to
            // "already loaded" (require returns false).
            if self.is_feature_provided(file_name) {
                return Ok(RequireLoad::AlreadyLoaded(file_name.into()));
            }
            return Err(MonorubyErr::cant_load(file_name));
        }

        // Bare path: check $LOADED_FEATURES, then search $LOAD_PATH.
        if !is_relative {
            // A verbatim stored entry under a loadable name — including
            // non-canonical spellings like `"code/../code/x.rb"`.
            if has_loadable_ext(file_name) && self.is_feature_provided(file_name) {
                return Ok(RequireLoad::AlreadyLoaded(file_name.into()));
            }
            // An extension monoruby ships, loaded before: it sits in the
            // install root's `ext/`, outside `$LOAD_PATH` and the stub
            // pin (`ext::find_extension`), so neither check below sees
            // it. A feature with no stand-in in front of it — `etc`,
            // which is `etc.so` and nothing else — otherwise repeated
            // the whole search on each `require`, the walk of every host
            // gem `lib/` for an `etc.rb` included (~100 us a call; mail's
            // `Socket.gethostname` requires `etc` per message). Any
            // candidate found loaded answers "already loaded" below, so
            // asking this one first changes nothing but the cost.
            if !self.shipped_extension_features.is_empty() {
                for cand in require_candidates(file_name) {
                    if let Some(p) = self.shipped_extension_features.get(&cand)
                        && self.is_feature_provided(p)
                    {
                        return Ok(RequireLoad::AlreadyLoaded(p.clone()));
                    }
                }
            }
            let entries = self.load_path_entries(vm);
            // For feature matching, `$LOAD_PATH` directories compare in
            // their canonical (symlink-resolved) form.
            let canon_dirs: Vec<PathBuf> = entries
                .iter()
                .map(|d| self.canonical_dir_of_path(std::path::Path::new(d)))
                .collect();
            let bundler_priority = path_str == "bundler" || path_str.starts_with("bundler/");
            // Every candidate is checked against the loaded features
            // before any is searched for (CRuby's `rb_feature_p` runs
            // ahead of the load-path walk): `require "fiber"` with
            // `fiber.so` pre-listed must answer `false`, not load a
            // `fiber.rb` that a load-path dir happens to hold.
            for cand in require_candidates(file_name) {
                if self.is_feature_provided(&cand) && !is_boot_native_with_rb_half(&cand, file_name)
                {
                    return Ok(RequireLoad::AlreadyLoaded(cand));
                }
                // CRuby's feature index: an entry ending in
                // `/{candidate}` whose directory prefix is on the
                // (canonicalized) load path counts as loaded — the
                // `.rb` verdict is reached before the native pass, so
                // a `.rb` loaded through any load-path dir blocks
                // re-loading through another.
                if let Some(hit) = self.feature_suffix_loaded(&cand, &canon_dirs) {
                    return Ok(RequireLoad::AlreadyLoaded(hit));
                }
                // A stand-in from the stub pin, which sits outside
                // `$LOAD_PATH` and so is not in `canon_dirs`. Without
                // this the walk below ran on every repeat — and its stub
                // hit `dlopen`s each same-named host `.so` on
                // `$LOAD_PATH` (`built_extension_on_load_path`): mail's
                // `Socket.gethostname`, which requires `etc` per call,
                // paid ~0.6 ms each time.
                for dir in stub_dirs() {
                    let p = self.canonical_dir_of_path(&dir).join(&cand);
                    if self.is_feature_provided(&p) {
                        return Ok(RequireLoad::AlreadyLoaded(p));
                    }
                }
            }
            for cand in require_candidates(file_name) {
                if let Some(found) = self.search_candidate(&cand, &entries, bundler_priority) {
                    let load = self.require_lib_file(found)?;
                    if let RequireLoad::Native(p) = &load
                        && bare_native_stem(&cand).is_some()
                        && crate::ext::is_extension_path(p)
                    {
                        self.shipped_extension_features.insert(cand, p.clone());
                    }
                    return Ok(load);
                }
            }
            // Resolution failed: an extensionless verbatim entry means
            // "already loaded" (require returns false, not LoadError).
            if self.is_feature_provided(file_name) {
                return Ok(RequireLoad::AlreadyLoaded(file_name.into()));
            }
        }
        Err(MonorubyErr::cant_load(file_name))
    }

    /// `$LOAD_PATH` as paths: String entries verbatim, non-String
    /// entries through the `#to_path` / `#to_str` protocol (CRuby's
    /// `rb_get_path` per entry); unconvertible entries are skipped. An
    /// entry is the bytes it holds, whether they are text of its
    /// encoding or not (#2244).
    pub(crate) fn load_path_entries(&mut self, vm: &mut Executor) -> Vec<PathBuf> {
        let path = |v: Value| -> Option<PathBuf> {
            let s = v.is_rstring_inner()?;
            Some(PathBuf::from(std::ffi::OsStr::from_bytes(s.as_bytes())))
        };
        let raw: Vec<Value> = self.load_path.as_array().iter().copied().collect();
        raw.into_iter()
            .filter_map(|v| {
                if let Some(p) = path(v) {
                    return Some(p);
                }
                let pathed = crate::coerce::check_funcall(vm, self, v, IdentId::TO_PATH)
                    .ok()?
                    .unwrap_or(v);
                if let Some(p) = path(pathed) {
                    return Some(p);
                }
                let s = crate::coerce::check_funcall(vm, self, pathed, IdentId::TO_STR).ok()??;
                path(s)
            })
            .collect()
    }

    /// A `$LOADED_FEATURES` entry that ends in `/{cand}` and whose
    /// directory prefix is one of the (canonicalized) load-path dirs.
    fn feature_suffix_loaded(
        &self,
        cand: &std::path::Path,
        canon_dirs: &[PathBuf],
    ) -> Option<PathBuf> {
        // Bytes: an entry under a directory whose name is not UTF-8
        // counts as well (#2244).
        let suffix = [b"/".as_slice(), cand.as_os_str().as_bytes()].concat();
        let matches = |e: &[u8]| {
            e.len() > suffix.len() && e.ends_with(&suffix) && {
                let prefix = &e[..e.len() - suffix.len()];
                canon_dirs
                    .iter()
                    .any(|d| d.as_os_str().as_bytes() == prefix)
            }
        };
        for v in self.loaded_features.as_array().iter() {
            let Some(e) = v.is_rstring_inner() else {
                continue;
            };
            if matches(e.as_bytes()) {
                return Some(PathBuf::from(std::ffi::OsStr::from_bytes(e.as_bytes())));
            }
        }
        // A file still being required is not listed yet (see
        // `is_feature_provided`), but counts all the same.
        self.loading_features
            .keys()
            .find(|path| matches(path.as_os_str().as_bytes()))
            .cloned()
    }

    pub(crate) fn search_lib(
        &mut self,
        vm: &mut Executor,
        file_name: &std::path::Path,
    ) -> Option<PathBuf> {
        let entries = self.load_path_entries(vm);
        let s = file_name.to_string_lossy();
        let bundler_priority = s == "bundler" || s.starts_with("bundler/");
        for cand in require_candidates(file_name) {
            if let Some(p) = self.search_candidate(&cand, &entries, bundler_priority) {
                return Some(p);
            }
        }
        None
    }

    /// `<dir>/<cand with the native extension suffix>` for the first
    /// `$LOAD_PATH` entry that has one built against monoruby's C API
    /// layer (`ext::is_capi_extension`: it `dlopen`s, so a CRuby `.so`
    /// of the same name, which fails to load, does not count). Only
    /// consulted when a stand-in matched, so the walk costs a `stat` per
    /// entry for a few dozen requires per process.
    fn built_extension_on_load_path(
        &self,
        cand: &std::path::Path,
        entries: &[PathBuf],
    ) -> Option<PathBuf> {
        // What mkmf names the extension (`RbConfig::CONFIG["DLEXT"]`,
        // `startup.rb`, `ext::DLEXT`): `.so`, and `.bundle` on macOS,
        // where a `.so` is still accepted.
        let natives: &[&str] = if cfg!(target_os = "macos") {
            &["bundle", "so"]
        } else {
            &["so"]
        };
        // The install root's `ext/` is on `$LOAD_PATH` too, but its `.so`s
        // are what the stand-ins themselves load (`stdlib/openssl.rb`
        // requires `openssl.so`), not a replacement for them.
        let own = crate::ext::extension_dirs();
        entries.iter().find_map(|lib| {
            if crate::ext::in_extension_dirs(&own, std::path::Path::new(lib)) {
                return None;
            }
            natives.iter().find_map(|ext| {
                let p = self.probe(std::path::Path::new(lib), &cand.with_extension(ext))?;
                self.is_capi_extension(&p).then_some(p)
            })
        })
    }

    /// `<dir>/<cand>` for the first `$LOAD_PATH` entry that is a lib dir
    /// of a gem whose extensions were built against monoruby's C API
    /// layer: `<home>/gems/<name-ver>/lib`, with that gem's extension dir
    /// `<home>/extensions/<platform>/<api>/<name-ver>` also on `$LOAD_PATH`
    /// (rubygems puts it first among the gem's require paths) and holding
    /// a loadable extension. Only consulted when a stand-in matched.
    fn built_gem_file_on_load_path(
        &self,
        cand: &std::path::Path,
        entries: &[PathBuf],
    ) -> Option<PathBuf> {
        entries.iter().find_map(|lib| {
            let lib_path = std::path::Path::new(lib);
            let rb = self.probe(lib_path, cand)?;
            // `.../gems/<name-ver>/lib` → (`...`, `<name-ver>`).
            let mut comps = lib_path.components().collect::<Vec<_>>();
            comps.pop()?; // lib (or whatever require path)
            let gem_dir = comps.pop()?.as_os_str().to_owned();
            if comps.pop()?.as_os_str() != "gems" {
                return None;
            }
            let home: PathBuf = comps.iter().collect();
            let ext_root = home.join("extensions");
            let built = entries.iter().any(|e| {
                let e = std::path::Path::new(e);
                e.starts_with(&ext_root)
                    && e.file_name() == Some(gem_dir.as_os_str())
                    && self.dir_has_capi_extension(e, 3)
            });
            built.then_some(rb)
        })
    }

    /// Whether `dir` (searched `depth` levels down) holds an extension
    /// built against monoruby's C API layer.
    fn dir_has_capi_extension(&self, dir: &std::path::Path, depth: usize) -> bool {
        let Ok(entries) = std::fs::read_dir(dir) else {
            return false;
        };
        for entry in entries.flatten() {
            let p = entry.path();
            if p.is_dir() {
                if depth > 0 && self.dir_has_capi_extension(&p, depth - 1) {
                    return true;
                }
            } else if self.is_capi_extension(&p) {
                return true;
            }
        }
        false
    }

    /// What replaces the stand-in for `cand` (a feature name with its
    /// extension, `json/ext/parser.rb`) when a gem built against
    /// monoruby's C API layer provides it on `$LOAD_PATH`.
    fn built_override_of_stand_in(
        &self,
        cand: &std::path::Path,
        entries: &[PathBuf],
    ) -> Option<PathBuf> {
        // A stand-in that is there because the extension is the slower
        // choice on monoruby, not because it could not be loaded, stays
        // the answer whichever Ruby the extension was built for
        // (`stdlib/racc/cparse.rb`).
        if cand == std::path::Path::new("racc/cparse.rb") {
            return None;
        }
        if let Some(ext) = self.built_extension_on_load_path(cand, entries) {
            // The gem's own Ruby half next to the extension, when the
            // request was for the `.rb` form: strscan's `lib/strscan.rb`
            // requires `strscan.so` and then the Ruby methods
            // (`scan_integer`) on top of it, so it is what
            // `require "strscan"` resolves to on CRuby too.
            if cand.extension().map(|e| e.as_bytes()) == Some(b"rb")
                && let Some(dir) = ext.parent()
                && let Some(rb) = self.probe(dir, cand)
            {
                return Some(rb);
            }
            return Some(ext);
        }
        // The same for a Ruby file of such a gem that has no extension of
        // its own name: json's `lib/json.rb` and `lib/json/common.rb` must
        // come from the gem whose `parser.so` / `generator.so` monoruby
        // built, not from the stand-in tree (another version's Ruby
        // half), once that gem is activated.
        self.built_gem_file_on_load_path(cand, entries)
    }

    /// For an absolute path that a bare feature name resolves through —
    /// `<dir>/<feature>` with `<dir>` monoruby's `lib/` or `stub/`
    /// (build.rs lays `stdlib/` and `gem/` down in both) or a `$LOAD_PATH`
    /// entry — when monoruby has a stand-in for `<feature>`: the file
    /// the bare name resolves to (`search_candidate`'s stub branch), if
    /// that is another file.
    ///
    /// bootsnap resolves every `require` to an absolute path itself, by
    /// `$LOAD_PATH` order and an `.rb` anywhere before any `.so`, so the
    /// stub pin never saw them. Under a bundle that meant
    /// `require "json/ext/parser"` reaching `<root>/lib/json/ext/parser.rb`
    /// (the 2.18.0 stand-in) instead of json 3.x's built `parser.so`, and
    /// `require "sqlite3"` reaching a precompiled sqlite3 gem's
    /// `lib/sqlite3.rb`, whose Ruby half expects that gem's own
    /// `sqlite3_native.so` (built for CRuby), not the stand-in's.
    fn stand_in_override_of_absolute(
        &mut self,
        vm: &mut Executor,
        path: &std::path::Path,
    ) -> Option<PathBuf> {
        // Every `require_relative` comes here too: a file whose name no
        // stand-in has is answered without touching `$LOAD_PATH`.
        if !path
            .file_name()
            .is_some_and(|name| stand_in_file_names().contains(name))
        {
            return None;
        }
        let entries = self.load_path_entries(vm);
        let rels = [lib_dir(), stub_dir()]
            .into_iter()
            .chain(entries.iter().map(|e| e.as_path()))
            .filter_map(|dir| path.strip_prefix(dir).ok())
            .collect::<Vec<_>>();
        for rel in rels {
            if rel.as_os_str().is_empty() {
                continue;
            }
            let Some(stand_in) = stub_dirs().iter().find_map(|dir| self.probe(dir, rel)) else {
                continue;
            };
            let target = self
                .built_override_of_stand_in(rel, &entries)
                .unwrap_or(stand_in);
            return (target != path).then_some(target);
        }
        None
    }

    /// Search one concrete candidate (`x.rb` / `x.so` form) through the
    /// stub pin, the host-bundler override, and `$LOAD_PATH`. The
    /// returned path joins the *canonicalized* directory with the
    /// candidate as given: CRuby resolves symlinks in the `$LOAD_PATH`
    /// entry but never in the feature name, and that composite is what
    /// lands in `$LOADED_FEATURES`.
    fn search_candidate(
        &mut self,
        cand: &std::path::Path,
        entries: &[PathBuf],
        bundler_priority: bool,
    ) -> Option<PathBuf> {
        // Pin monoruby's own C-extension replacement stubs ahead of
        // `$LOAD_PATH`. `~/.monoruby/stub` holds exactly the files
        // monoruby ships in `stdlib/` and `gem/` (json, psych, strscan,
        // stringio, zlib, …) — pure-Ruby replacements for libraries
        // monoruby cannot load as native `.so`. They must win even after
        // rubygems/bundler `activate`s a host gem and unshifts its lib
        // dir to the front of `$LOAD_PATH`; checking them here, outside
        // the (mutable) `$LOAD_PATH` loop, makes the precedence immune to
        // that reordering. Without this, a host C-extension gem (now
        // accepted, since `Gem.extension_api_version` no longer appends
        // `-static`) would shadow the stub and then fail to load its
        // native `.so`.
        //
        // Only this stub root is pinned — NOT the vendored CRuby stdlib
        // snapshot in `~/.monoruby/lib`. That snapshot includes bundler /
        // rubygems, whose loaded *code* version must stay in lockstep
        // with the activated gem *spec* version (bundler raises
        // `CorruptBundlerInstallError` otherwise). Pinning the vendored
        // bundler ahead of the host one would force vendored code while
        // the host spec stays activated, splitting the two. So the
        // vendored snapshot keeps resolving through `$LOAD_PATH` (where it
        // is merely first), letting host activation shadow it consistently.
        for dir in stub_dirs() {
            if let Some(p) = self.probe(&dir, cand) {
                // The stand-in replaces a C extension monoruby could not
                // load. One built *for* monoruby (`gem install` through
                // monoruby's C API layer, `doc/c_api.md` §3.10) can be,
                // and a gem whose extension dir is on `$LOAD_PATH` — an
                // activated gem from monoruby's own gem home — asked for
                // that one, so it wins over the stand-in.
                if let Some(built) = self.built_override_of_stand_in(cand, entries) {
                    return Some(built);
                }
                return Some(p);
            }
        }
        // A bare `.so` candidate (`require "sqlite3_native.so"`, no
        // directory) names a native extension when one of that stem is
        // installed (`lib<stem>.so` next to the binary or in the install
        // root's `ext/`, see `ext::find_extension`), and so does one with
        // one directory for which `<ext dir>/<dir>/<stem>.so` exists
        // (`digest/md5.so`, CRuby's own layout). Only those forms: a
        // gem's own `require "sqlite3/4.0/sqlite3_native"` must keep
        // reaching the `.rb` stand-in (which is what requires the bare
        // `.so`), not jump to the library and skip the Ruby it carries.
        // Asked before the `$LOAD_PATH` walk, so a host CRuby's
        // `digest/md5.so` in its arch dir is never the answer.
        if let Some(stem) = bare_native_stem(cand)
            && let Some(p) = crate::ext::find_extension(&stem)
        {
            // An extension of the same name that a gem built against
            // the C API layer, on `$LOAD_PATH` because the gem is
            // activated, wins over the one monoruby ships — as an
            // activated gem's `strscan.so` wins over CRuby's archdir copy:
            // strscan 3.1.8's `lib/strscan.rb` asks for `strscan.so`.
            if let Some(built) = self.built_extension_on_load_path(cand, entries) {
                return Some(built);
            }
            return Some(p);
        }

        // `bundler` (and everything under `bundler/`) must resolve to the
        // *host* copy whenever one is installed, never the vendored snapshot
        // in `~/.monoruby/lib`. The vendored bundler is only a no-host
        // fallback; its version rarely matches an installed host gemspec, so
        // once it loads, `Bundler.setup`'s
        // `Gem.bin_path("bundler", "bundle", Bundler::VERSION)` raises
        // `GemNotFoundException`. Normally host gem *activation* unshifts the
        // host bundler ahead of the vendored dir, but rubygems' require
        // fast-path skips activation when there are no unresolved deps — e.g.
        // yjit-bench's `--harness=harness-warmup` does `require "benchmark"`
        // before `require "bundler"`, emptying unresolved deps — and the
        // vendored copy, first on `$LOAD_PATH`, then wins. Pin host
        // precedence here so the outcome no longer depends on activation
        // order. When the host has no bundler the normal loop below still
        // falls back to the vendored copy.
        if bundler_priority {
            let vendored_lib = install_root().join("lib");
            for lib in entries {
                let path = std::path::Path::new(lib);
                if path.starts_with(&vendored_lib) {
                    continue;
                }
                if let Some(p) = self.probe(path, cand) {
                    return Some(p);
                }
            }
        }

        // A native candidate that is not loadable by monoruby — a host
        // CRuby's `strscan.so` in its `x86_64-linux` dir, which the probe
        // cache puts on `$LOAD_PATH` — does not stop the walk: the gem
        // monoruby built (`gem install` through its C API layer) may sit
        // further along, and its `lib/strscan.rb` asks for `strscan.so`
        // by that bare name. The first unloadable hit is still the answer
        // when nothing loadable follows, so the LoadError names it.
        let native = matches!(cand.extension().map(|e| e.as_bytes()), Some(b"so" | b"bundle"));
        let mut unloadable = None;
        for lib in entries {
            if let Some(p) = self.probe(std::path::Path::new(lib), cand) {
                if native && !crate::ext::is_extension_path(&p) && !self.is_capi_extension(&p) {
                    unloadable.get_or_insert(p);
                    continue;
                }
                return Some(p);
            }
        }
        if let Some(p) = unloadable {
            return Some(p);
        }

        // Installed-gem fallback (what rubygems' `require` does through
        // `Gem.try_activate` on a miss): the first gem `lib/` holding the
        // file is spliced into `$LOAD_PATH` — so the gem's other files
        // resolve through the ordinary walk from now on — and answers.
        let hit = self
            .gem_lib_dirs
            .iter()
            .position(|lib| std::path::Path::new(lib).join(cand).exists())?;
        let lib = self.gem_lib_dirs.remove(hit);
        let p = self.probe(std::path::Path::new(&lib), cand);
        self.extend_load_path(std::iter::once(lib));
        p
    }

    ///
    /// Load the library if it has never been loaded before.
    ///
    /// If the library was loaded, return the code and canonical path.
    /// Otherwise, returns Ok(None).
    ///
    /// When an error occured in loading, returns Err.
    ///
    fn require_lib_file(&mut self, path: std::path::PathBuf) -> Result<RequireLoad> {
        // CRuby stores the path as passed to `require`, not its
        // symlink-resolved form. `Path::canonicalize` resolves every
        // symlink (e.g. on macOS where `/tmp` is a symlink to
        // `/private/tmp`), which causes `$LOADED_FEATURES.replace($"
        // - ['/tmp/foo.rb'])` to fail to remove the entry and the
        // subsequent re-require to silently no-op. Use `path::absolute`
        // (no symlink resolution) and then collapse `.` / `..`
        // lexically via `lexically_normalize` — `path::absolute` alone
        // keeps `..` on POSIX, so different `..` spellings of the same
        // file would dedup-miss and double-load. This matches CRuby's
        // `File.expand_path` keying while leaving symlinks untouched.
        let canonicalized_path = lexically_normalize(
            &std::path::absolute(&path).unwrap_or_else(|_| path.clone()),
        );
        if self.is_feature_provided(&canonicalized_path) {
            return Ok(RequireLoad::AlreadyLoaded(canonicalized_path));
        }
        if crate::ext::is_extension_path(&canonicalized_path)
            || self.is_capi_extension(&canonicalized_path)
        {
            return Ok(RequireLoad::Native(canonicalized_path));
        }
        let (file_body, _resolved) = if let Some(b"so" | b"bundle") =
            canonicalized_path.extension().map(|s| s.as_bytes())
        {
            let relative = self
                .load_path
                .as_array()
                .iter()
                .filter_map(|entry| {
                    let prefix = std::ffi::OsStr::from_bytes(entry.is_rstring_inner()?.as_bytes());
                    canonicalized_path.strip_prefix(prefix).ok()
                })
                .next()
                .unwrap_or_else(|| canonicalized_path.file_name().unwrap().as_ref());
            // Canonical, as the features of the files they name are
            // (`Globals::probe`).
            let mut lib = lib_dir().join(relative);
            lib.set_extension("rb");
            let mut stub = stub_dir().join(relative);
            stub.set_extension("rb");
            // The stand-in is the very file asking for this extension
            // (`stdlib/socket.rb`'s `require "socket.so"`, when monoruby's
            // own socket extension was not built): running it again under
            // the host library's name would only fail further in.
            let reentrant = self.is_feature_provided(&lib) || self.is_feature_provided(&stub);
            if reentrant || !lib.exists() {
                // No stand-in for it, and it is not an extension built
                // against monoruby's `ruby.h` (`ext::is_capi_extension`
                // said no above): most likely a library compiled for CRuby.
                return Ok(RequireLoad::Foreign(canonicalized_path));
            }
            load_file(&lib)?
        } else {
            load_file(&canonicalized_path)?
        };
        // Return `canonicalized_path` (the `path::absolute` form) rather
        // than `load_file`'s symlink-resolved path: `Executor::require`
        // registers the returned path in `$LOADED_FEATURES` once the body
        // has run, and every lookup above keys on this form (on macOS
        // `/var/folders/..`→`/private/var/folders/..` symlinks the two
        // diverge, and the feature would never be found loaded).
        Ok(RequireLoad::Load(file_body, canonicalized_path))
    }

    ///
    /// Find and read a file for `Kernel#load`, as CRuby's `rb_f_load`
    /// over `rb_find_file` does. Returns the body and the path the file
    /// goes by (`__FILE__`, backtrace lines, warnings):
    ///
    /// - a `~/…`, absolute, or explicitly relative (`./…`, `../…`) name
    ///   is expanded against the current directory and normalized
    ///   (`load "./sub//f.rb"` runs `/dir/sub/f.rb`), symlinks left as
    ///   they are;
    /// - any other name is looked for under each `$LOAD_PATH` entry — the
    ///   entry with its symlinks resolved, the name normalized under it;
    /// - one found nowhere on `$LOAD_PATH` is read relative to the current
    ///   directory and keeps the name *as it was written* (`load "f.rb"`
    ///   runs `f.rb`, `load "sub/../f.rb"` runs `sub/../f.rb`). The
    ///   returned flag is true for this case only.
    ///
    /// Unlike `require_lib`, nothing is added to the name and
    /// `$LOADED_FEATURES` is neither read nor written. A failure names
    /// the file as the caller wrote it.
    ///
    pub(crate) fn find_for_load(
        &mut self,
        vm: &mut Executor,
        given: &std::path::Path,
    ) -> Result<(Vec<u8>, std::path::PathBuf, bool)> {
        let cant_load = |_| MonorubyErr::cant_load(given);
        let expanded = expand_tilde(given);
        let name = expanded.as_os_str().as_bytes();
        if name.starts_with(b"/") || name.starts_with(b"./") || name.starts_with(b"../") {
            let path =
                lexically_normalize(&std::path::absolute(&expanded).unwrap_or(expanded.clone()));
            let (body, _) = read_source_file(&path).map_err(cant_load)?;
            return Ok((body, path, false));
        }
        for lib in self.load_path_entries(vm) {
            if lib.as_os_str().is_empty() {
                continue;
            }
            let lib = std::path::Path::new(&lib);
            let Ok((body, _)) = read_source_file(&lib.join(given)) else {
                continue;
            };
            // `rb_construct_expanded_load_path` keeps each entry's real
            // path; the name under it is only normalized.
            let dir = lib
                .canonicalize()
                .or_else(|_| std::path::absolute(lib))
                .unwrap_or_else(|_| lib.to_path_buf());
            return Ok((body, lexically_normalize(&dir.join(given)), false));
        }
        let (body, _) = read_source_file(given).map_err(cant_load)?;
        Ok((body, given.to_path_buf(), true))
    }
}

///
/// Lexically collapse `.` and `..` components without touching the
/// filesystem (no symlink resolution), mirroring CRuby's
/// `File.expand_path` semantics used to key `$LOADED_FEATURES`.
///
/// `std::path::absolute` makes a path absolute but, on POSIX, keeps `..`
/// to preserve symlink meaning. Two `require_relative` paths that name
/// the same file via different `..` spellings — e.g. `a/fixtures/x` and
/// `a/shared/../fixtures/x` — would then get distinct loaded-feature
/// keys and load the file twice (ruby/spec's `core/struct` fixtures hit
/// exactly this, retriggering `class Honda < Car` and raising
/// "superclass mismatch"). Collapsing `..` lexically here dedups them
/// while still leaving symlinks untouched (so the macOS
/// `/tmp`→`/private/tmp` `$LOADED_FEATURES` removal stays consistent).
///
pub(crate) fn lexically_normalize(path: &std::path::Path) -> std::path::PathBuf {
    use std::path::Component;
    let mut out = std::path::PathBuf::new();
    for comp in path.components() {
        match comp {
            Component::CurDir => {}
            Component::ParentDir => match out.components().next_back() {
                // Drop a preceding normal segment: `a/b/..` -> `a`.
                Some(Component::Normal(_)) => {
                    out.pop();
                }
                // `..` cannot rise above the root; absorb it.
                Some(Component::RootDir) | Some(Component::Prefix(_)) => {}
                // Leading `..` in a relative path: keep it.
                _ => out.push(comp),
            },
            _ => out.push(comp),
        }
    }
    out
}

pub fn load_file(path: &std::path::Path) -> Result<(Vec<u8>, std::path::PathBuf)> {
    read_source_file(path).map_err(|_| MonorubyErr::cant_load(path))
}

///
/// Read a source file, returning the file body and the symlink-resolved
/// path. Unlike `load_file`, an I/O failure is returned as the raw
/// `std::io::Error` — callers that sit outside the VM (the program-file
/// load in `main`) must not produce a `MonorubyErr`, because no frame
/// exists to push a trace onto and a trace-less error cannot be
/// displayed properly.
///
pub fn read_source_file(
    path: &std::path::Path,
) -> std::io::Result<(Vec<u8>, std::path::PathBuf)> {
    // Read the file first; this gives a clear error if the file doesn't
    // exist. Raw bytes, NOT UTF-8-validated: a `# encoding: binary`
    // source may legitimately contain non-UTF-8 bytes in its literals,
    // and prism parses arbitrary bytes under the declared encoding
    // (invalid sequences surface as prism's own "invalid multibyte
    // char" SyntaxError, matching CRuby).
    let mut file_body = Vec::new();
    let mut file = std::fs::OpenOptions::new().read(true).open(path)?;
    file.read_to_end(&mut file_body)?;
    // Try to canonicalize the path for dedup tracking;
    // fall back to the original path if canonicalize fails.
    let resolved_path = path.canonicalize().unwrap_or_else(|_| path.to_path_buf());
    // Closure-measurement hook (Phase 1 of decoupling from a host
    // Ruby): when MONORUBY_TRACE_LOAD is set, emit every resolved
    // load path so the transitive stdlib closure can be captured
    // by running the test/spec suite and filtering paths that
    // resolve under the CRuby $LOAD_PATH vs ~/.monoruby. Gated by
    // an env var so it has zero cost in normal runs.
    if std::env::var_os("MONORUBY_TRACE_LOAD").is_some() {
        eprintln!("MONORUBY_LOADED\t{}", resolved_path.display());
    }
    Ok((file_body, resolved_path))
}
