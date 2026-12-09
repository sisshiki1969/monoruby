#!/bin/bash
# Build the browser demo: monoruby for aarch64 Linux, laid out as a static
# site that boots it on unkernel (a Linux kernel compiled to WebAssembly).
#
#   samples/web/setup.sh [OUT_DIR]
#
# OUT_DIR defaults to target/web (git-ignored). The script
#   1. builds monoruby and its extensions for aarch64-unknown-linux-gnu
#      (a cross build on any other host; bin/setup-aarch64-cross provides
#      the toolchain), and unless JITLOG=0 a second binary with the
#      `jit-log` feature, which the page fetches (a bundle of its own,
#      jitlog.bundle.gz) and runs when its "JIT log" box is ticked,
#   2. stages a relocatable tree in OUT_DIR/tree: the binary, the Ruby
#      trees build.rs installed (builtins, stdlib, stubs), the extensions,
#      and the shared libraries they need (glibc, libgcc), with a launcher,
#   3. packs that tree into OUT_DIR/site/monoruby.bundle.gz (+ an index),
#   4. puts the page, its examples and unkernel's browser files (from npm,
#      the version in UNKERNEL_VERSION) next to it,
#   5. unless DOOM=0, fetches what the Doom example runs, DOOM Ruby
#      (github.com/khasinski/doom at DOOM_COMMIT, GPL-2.0) and Freedoom's
#      levels (FREEDOOM_VERSION, BSD), and packs them as a second bundle,
#      which the page downloads when that example first runs, and
#   6. writes OUT_DIR/site/NOTICE.txt and licenses/: what the site
#      carries, in which version, under which license, and where the
#      source of each part is.
#
# OUT_DIR/site is the whole site, static files only: serve it with
# samples/web/serve.mjs, or publish it as it is (.github/workflows/web.yml
# does, to GitHub Pages). See README.md.
set -euo pipefail

here="$(cd "$(dirname "$0")" && pwd)"
repo="$(cd "$here/../.." && pwd)"
out="${1:-$repo/target/web}"
unkernel="${UNKERNEL_VERSION:-0.3.0-261207-8a09fc1}"
doom_commit="${DOOM_COMMIT:-89c9252980663a00b6f12484ccb4cb559ac79e17}"
freedoom="${FREEDOOM_VERSION:-0.13.0}"
target=aarch64-unknown-linux-gnu

say() { printf '\033[1;34m[web]\033[0m %s\n' "$*"; }
need() {
  if ! command -v "$1" > /dev/null; then
    echo "samples/web/setup.sh: $1 not found${2:+ ($2)}" >&2
    exit 1
  fi
}

cd "$repo"
need node "Node.js, for npm and the packer"
need npm

# ---- 1. build ---------------------------------------------------------
version=$(sed -n 's/^version = "\(.*\)"/\1/p' monoruby/Cargo.toml | head -1)
root="${MONORUBY_INSTALL_ROOT:-$HOME/.monoruby/v$version}"
if [ "$(uname -sm)" = "Linux aarch64" ]; then
  # Native: build.rs installs the extensions into the install root.
  cc=cc
  tool=
  cross=
  bin="target/release/monoruby"
  ext="$root/ext"
else
  # Cross: build.rs leaves the extensions next to the binary.
  cc=aarch64-linux-gnu-gcc
  tool=aarch64-linux-gnu-
  need "$cc" "run bin/setup-aarch64-cross"
  if ! rustup target list --installed 2> /dev/null | grep -qx "$target"; then
    echo "samples/web/setup.sh: rust target $target is not installed (run bin/setup-aarch64-cross)" >&2
    exit 1
  fi
  cross="--target $target"
  bin="target/$target/release/monoruby"
  ext="target/$target/release"
fi
# The logging binary first, so that the plain one is what the target
# directory (and, natively, the install root) is left with. Cargo keeps
# both variants of the crate, so neither build redoes the other's work
# the next time.
mkdir -p "$out"
rm -f "$out/monoruby-jit-log"
if [ "${JITLOG:-1}" != 0 ]; then
  say "building monoruby with the jit-log feature${cross:+ for $target}"
  # shellcheck disable=SC2086
  cargo build --release $cross --bin monoruby --features jit-log
  cp "$bin" "$out/monoruby-jit-log"
fi
say "building monoruby${cross:+ for $target}"
# shellcheck disable=SC2086
cargo build --release $cross --bin monoruby
need "${tool}readelf" "binutils"
need "${tool}strip" "binutils"
if [ ! -d "$root/builtins" ]; then
  echo "samples/web/setup.sh: no install root at $root (build.rs populates it)" >&2
  exit 1
fi

# ---- 2. stage the tree ------------------------------------------------
say "staging $out/tree"
tree="$out/tree"
rm -rf "$tree" "$out/site"
mkdir -p "$tree/bin" "$tree/ext" "$tree/glibc" "$out/site"
cp "$bin" "$tree/bin/monoruby"
for dir in builtins lib stub default_gems; do
  cp -R "$root/$dir" "$tree/$dir"
done
# The extensions: `lib<name>_native.so` (Rust) and `<name>.so`, with one
# directory of them (`digest/`), as `ext::find_extension` looks them up.
(cd "$ext" && find . -maxdepth 2 -name '*.so' -not -path './build/*' -not -path './deps/*' -not -path './incremental/*') |
  while read -r so; do
    mkdir -p "$tree/ext/$(dirname "$so")"
    cp "$ext/$so" "$tree/ext/$so"
  done
find "$tree/bin" "$tree/ext" -type f -exec "${tool}strip" {} +

# The shared libraries the binary and the extensions name, and theirs:
# unkernel's base system is busybox on musl, so the tree brings its own
# glibc and starts the binary through its own dynamic loader.
resolve() { # print the path of a library the toolchain links against
  local path
  path="$("$cc" -print-file-name="$1")"
  [ "$path" != "$1" ] && [ -e "$path" ] && echo "$path"
}
: > "$out/libs.tsv" # name and where it came from, for NOTICE.txt
pending=$(find "$tree/bin" "$tree/ext" -type f)
while [ -n "$pending" ]; do
  next=
  for elf in $pending; do
    for lib in $("${tool}readelf" -d "$elf" 2> /dev/null | sed -n 's/.*(NEEDED).*\[\(.*\)\]/\1/p'); do
      [ -e "$tree/glibc/$lib" ] && continue
      if src="$(resolve "$lib")"; then
        cp -L "$src" "$tree/glibc/$lib"
        printf '%s\t%s\n' "$lib" "$(realpath "$src")" >> "$out/libs.tsv"
        next="$next $tree/glibc/$lib"
      else
        echo "samples/web/setup.sh: warning: $lib (needed by $elf) not found" >&2
      fi
    done
  done
  pending=$next
done
if [ ! -e "$tree/glibc/ld-linux-aarch64.so.1" ]; then
  echo "samples/web/setup.sh: the toolchain's ld-linux-aarch64.so.1 was not found" >&2
  exit 1
fi

# The launcher. MONORUBY_INSTALL_ROOT, because the process's executable
# is the loader, not bin/monoruby; an empty MONORUBY_LOAD_PATH, because
# there is no host CRuby to probe for gems in the guest. MONORUBY_BINARY
# names another build of the interpreter to run on this tree (the page's
# "JIT log" one).
cat > "$tree/monoruby" << 'LAUNCHER'
#!/bin/sh
root="$(cd "$(dirname "$0")" && pwd)"
export MONORUBY_INSTALL_ROOT="$root"
export MONORUBY_LOAD_PATH="${MONORUBY_LOAD_PATH-}"
exec "$root/glibc/ld-linux-aarch64.so.1" --library-path "$root/glibc" "${MONORUBY_BINARY:-$root/bin/monoruby}" "$@"
LAUNCHER
chmod +x "$tree/monoruby"

# ---- 3. pack ----------------------------------------------------------
say "packing $out/site/monoruby.bundle.gz"
node "$here/pack.mjs" "$tree" "$out/site"
# The logging build, alone in a bundle that only a run with "JIT log"
# fetches: it shares everything else with the tree above.
if [ -e "$out/monoruby-jit-log" ]; then
  say "packing $out/site/jitlog.bundle.gz"
  rm -rf "$out/jitlog"
  mkdir -p "$out/jitlog"
  cp "$out/monoruby-jit-log" "$out/jitlog/monoruby"
  "${tool}strip" "$out/jitlog/monoruby"
  node "$here/pack.mjs" "$out/jitlog" "$out/site" jitlog
fi

# ---- 4. the page and unkernel -----------------------------------------
say "fetching unkernel@$unkernel from npm"
npm install --silent --no-save --no-package-lock --prefix "$out/npm" "unkernel@$unkernel"
dist="$out/npm/node_modules/unkernel/dist"
mkdir -p "$out/site/unkernel"
cp -R "$dist/web.mjs" "$dist/_chunks" "$dist/unkernel.wasm" "$out/site/unkernel/"
cp "$here/index.html" "$here/sw.js" "$out/site/"
# The examples the page fetches.
mkdir -p "$out/site/examples"
cp "$here"/examples/*.rb "$out/site/examples/"

# ---- 5. Doom ----------------------------------------------------------
# Kept in OUT_DIR/doom between runs: 24 MB of download the first time.
if [ "${DOOM:-1}" != 0 ]; then
  need git "for DOOM Ruby; DOOM=0 leaves the Doom example out"
  doom="$out/doom"
  mkdir -p "$doom/tree"
  if [ "$(cat "$doom/commit" 2> /dev/null)" != "$doom_commit" ]; then
    say "fetching DOOM Ruby ($doom_commit)"
    rm -rf "$doom/src" "$doom/tree/lib"
    git init -q "$doom/src"
    git -C "$doom/src" fetch -q --depth 1 https://github.com/khasinski/doom.git "$doom_commit"
    git -C "$doom/src" checkout -q FETCH_HEAD
    cp -R "$doom/src/lib" "$doom/tree/lib"
    cp "$doom/src/LICENSE" "$doom/tree/LICENSE-doom-ruby"
    echo "$doom_commit" > "$doom/commit"
  fi
  if [ "$(cat "$doom/freedoom" 2> /dev/null)" != "$freedoom" ]; then
    say "fetching Freedoom $freedoom"
    node "$here/freedoom.mjs" "$freedoom" "$doom/freedoom-$freedoom" freedoom1.wad COPYING.txt
    cp "$doom/freedoom-$freedoom/freedoom1.wad" "$doom/tree/freedoom1.wad"
    cp "$doom/freedoom-$freedoom/COPYING.txt" "$doom/tree/COPYING-freedoom.txt"
    echo "$freedoom" > "$doom/freedoom"
  fi
  say "packing $out/site/doom.bundle.gz"
  node "$here/pack.mjs" "$doom/tree" "$out/site" doom
fi

# ---- 6. the notice ----------------------------------------------------
# The site hands out other people's binaries: the Linux kernel and BusyBox
# in unkernel.wasm (GPL-2.0), the build host's C library (LGPL), DOOM Ruby
# (GPL-2.0). Their licenses ask that the license text and a pointer to the
# source travel with them.
say "writing $out/site/NOTICE.txt"
licenses="$out/site/licenses"
mkdir -p "$licenses/monoruby" "$licenses/unkernel"
cp LICENSE-MIT LICENSE-APACHE "$licenses/monoruby/"
cp "$out/npm/node_modules/unkernel/"{LICENSE,LICENSE-MIT,THIRD-PARTY.md} "$licenses/unkernel/"
commit="$(git rev-parse HEAD 2> /dev/null || echo unknown)"
if [ -n "$(git status --porcelain 2> /dev/null | head -1)" ]; then
  commit="$commit, with local changes"
fi
{
  cat << NOTICE
monoruby in the browser: what this site is made of
==================================================

Built by samples/web/setup.sh of https://github.com/sisshiki1969/monoruby
(commit $commit) on $(date -u +%Y-%m-%d).
Everything is a static file; the license texts are under licenses/.

index.html, examples/
    The page and its examples, part of monoruby (below). The aobench
    example is a color variant of aobench by Syoyo Fujita
    (https://github.com/syoyo/aobench), as its header says.

monoruby.bundle.gz
    monoruby $version for aarch64 Linux: the binary, its extensions and the
    Ruby files it loads. MIT OR Apache-2.0 (licenses/monoruby/).
    Source: https://github.com/sisshiki1969/monoruby at the commit above.
    The tree is what \`cargo install\` installs. It includes the standard
    library and default gems of CRuby $(cat monoruby/vendor/ruby-stdlib/.ruby-version) (Ruby License or
    BSD-2-Clause; monoruby/vendor/ and monoruby_capi/ext/ in the source),
    and its extensions link the C libraries the repository vendors or
    Cargo.lock names (Onigmo, prism, libxml2, libxslt, SQLite, zlib, zstd
    and others, all under permissive licenses that are in their sources).

    glibc/ in the bundle holds the shared libraries the binary needs,
    copied unmodified from the machine that built the site. The file,
    the package it came from (source package and version in brackets),
    and where that package's copyright file is here:

NOTICE
  packages=
  while IFS="$(printf '\t')" read -r lib src; do
    # dpkg knows a file by the path its package installed it at, which on
    # a merged-/usr system may be the one without the /usr.
    pkg="$( (dpkg -S "$src" || dpkg -S "${src#/usr}") 2> /dev/null | head -1 | cut -d: -f1 || true)"
    if [ -n "$pkg" ]; then
      printf '        %-26s %s\n' "$lib" "$(dpkg-query -W -f '${Package} ${Version} [${source:Package} ${source:Version}]' "$pkg")"
      case " $packages " in *" $pkg "*) ;; *) packages="$packages $pkg" ;; esac
    else
      printf '        %-26s %s\n' "$lib" "(no package: $src)"
    fi
  done < "$out/libs.tsv"
  echo
  for pkg in $packages; do
    if [ -e "/usr/share/doc/$pkg/copyright" ]; then
      mkdir -p "$licenses/packages"
      cp -L "/usr/share/doc/$pkg/copyright" "$licenses/packages/$pkg.copyright"
      printf '        licenses/packages/%s.copyright\n' "$pkg"
    fi
  done
  cat << NOTICE

    The C library is the GNU C Library, LGPL-2.1-or-later; libgcc_s is
    GCC's runtime, GPL-3.0-or-later with the GCC Runtime Library
    Exception. Their sources are the source packages named in brackets,
    from the distribution's archive (for Ubuntu,
    https://launchpad.net/ubuntu/+source/<source package>/<version>).
NOTICE
  if [ -e "$out/site/jitlog.bundle.gz" ]; then
    cat << NOTICE

jitlog.bundle.gz
    The same monoruby binary built with its \`jit-log\` feature (the
    page's "JIT log"), from the same source under the same licenses.
NOTICE
  fi
  cat << NOTICE

unkernel/
    unkernel $unkernel, the npm package's browser files, unmodified
    (https://www.npmjs.com/package/unkernel). Its SDK is MIT; unkernel.wasm
    is the Linux kernel with unkernel's patches and a BusyBox userland,
    GPL-2.0. licenses/unkernel/ has the package's LICENSE (the GPL's
    text), LICENSE-MIT and THIRD-PARTY.md, which lists every part and its
    source. The source of all of it, and how it is built:
    https://github.com/pithings/unkernel
NOTICE
  if [ "${DOOM:-1}" != 0 ]; then
    mkdir -p "$licenses/doom"
    cp "$out/doom/tree/LICENSE-doom-ruby" "$out/doom/tree/COPYING-freedoom.txt" "$licenses/doom/"
    cat << NOTICE

doom.bundle.gz
    What the Doom example runs, both unmodified:
    DOOM Ruby, a port of the Doom engine to Ruby by Chris Hasinski,
    GPL-2.0 (licenses/doom/LICENSE-doom-ruby). Source:
    https://github.com/khasinski/doom at commit $doom_commit
    Freedoom $freedoom, the levels and graphics (freedoom1.wad),
    BSD-3-Clause (licenses/doom/COPYING-freedoom.txt). Source:
    https://github.com/freedoom/freedoom at tag v$freedoom
    Doom is a registered trademark of id Software; this site is not
    affiliated with it.
NOTICE
  fi
} > "$out/site/NOTICE.txt"

say "done: $(du -sh "$out/site" | cut -f1) in $out/site"
echo
echo "  node samples/web/serve.mjs $out/site     # then open http://127.0.0.1:8765/"
