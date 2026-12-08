#!/bin/bash
# Build the browser demo: monoruby for aarch64 Linux, laid out as a static
# site that boots it on unkernel (a Linux kernel compiled to WebAssembly).
#
#   samples/web/setup.sh [OUT_DIR]
#
# OUT_DIR defaults to target/web (git-ignored). The script
#   1. builds monoruby and its extensions for aarch64-unknown-linux-gnu
#      (a cross build on any other host; bin/setup-aarch64-cross provides
#      the toolchain),
#   2. stages a relocatable tree in OUT_DIR/tree: the binary, the Ruby
#      trees build.rs installed (builtins, stdlib, stubs), the extensions,
#      and the shared libraries they need (glibc, libgcc), with a launcher,
#   3. packs that tree into OUT_DIR/site/monoruby.bundle (+ an index), and
#   4. puts the page, its examples and unkernel's browser files (from npm,
#      the version in UNKERNEL_VERSION) next to it, and
#   5. unless DOOM=0, fetches what the Doom example runs, DOOM Ruby
#      (github.com/khasinski/doom at DOOM_COMMIT, GPL-2.0) and Freedoom's
#      levels (FREEDOOM_VERSION, BSD), and packs them as a second bundle,
#      which the page downloads when that example first runs.
#
# Serve OUT_DIR/site with samples/web/serve.mjs. See README.md.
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
  say "building monoruby (native aarch64)"
  cargo build --release --bin monoruby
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
  say "building monoruby for $target"
  cargo build --release --target "$target" --bin monoruby
  bin="target/$target/release/monoruby"
  ext="target/$target/release"
fi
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
pending=$(find "$tree/bin" "$tree/ext" -type f)
while [ -n "$pending" ]; do
  next=
  for elf in $pending; do
    for lib in $("${tool}readelf" -d "$elf" 2> /dev/null | sed -n 's/.*(NEEDED).*\[\(.*\)\]/\1/p'); do
      [ -e "$tree/glibc/$lib" ] && continue
      if src="$(resolve "$lib")"; then
        cp -L "$src" "$tree/glibc/$lib"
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
# there is no host CRuby to probe for gems in the guest.
cat > "$tree/monoruby" << 'LAUNCHER'
#!/bin/sh
root="$(cd "$(dirname "$0")" && pwd)"
export MONORUBY_INSTALL_ROOT="$root"
export MONORUBY_LOAD_PATH="${MONORUBY_LOAD_PATH-}"
exec "$root/glibc/ld-linux-aarch64.so.1" --library-path "$root/glibc" "$root/bin/monoruby" "$@"
LAUNCHER
chmod +x "$tree/monoruby"

# ---- 3. pack ----------------------------------------------------------
say "packing $out/site/monoruby.bundle"
node "$here/pack.mjs" "$tree" "$out/site"

# ---- 4. the page and unkernel -----------------------------------------
say "fetching unkernel@$unkernel from npm"
npm install --silent --no-save --no-package-lock --prefix "$out/npm" "unkernel@$unkernel"
dist="$out/npm/node_modules/unkernel/dist"
mkdir -p "$out/site/unkernel"
cp -R "$dist/web.mjs" "$dist/_chunks" "$dist/unkernel.wasm" "$out/site/unkernel/"
cp "$here/index.html" "$out/site/index.html"
# The examples the page fetches: its own, and two of the repository's
# benchmarks as they stand.
mkdir -p "$out/site/examples"
cp "$here"/examples/*.rb benchmark/so_mandelbrot.rb benchmark/app_aobench.rb "$out/site/examples/"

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
  say "packing $out/site/doom.bundle"
  node "$here/pack.mjs" "$doom/tree" "$out/site" doom
fi

say "done: $(du -sh "$out/site" | cut -f1) in $out/site"
echo
echo "  node samples/web/serve.mjs $out/site     # then open http://127.0.0.1:8765/"
