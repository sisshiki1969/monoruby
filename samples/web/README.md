# Sample: monoruby in the browser

A page that runs Ruby programs on monoruby inside a browser tab: the
interpreter, the JIT compiler, threads, `fork`, the C extensions, all of it,
with no server behind the page.

monoruby is not compiled to WebAssembly here, and nothing in it is specific
to the browser. The page boots [unkernel](https://github.com/pithings/unkernel),
a Linux kernel compiled to a WebAssembly module that emulates only the user
program's CPU, and that CPU is aarch64: one of monoruby's two targets. So
the demo runs the ordinary `aarch64-unknown-linux-gnu` build, and the machine
code monoruby's JIT writes at run time is aarch64 code that unkernel's
emulator translates to WebAssembly in turn.

**Live: <https://sisshiki1969.github.io/monoruby/playground/>** (what
[Publishing](#publishing) below puts there).

## Running it

You need Node.js (for `npm` and the scripts; any current version) and, on a
host that is not aarch64 Linux, the cross toolchain:

```sh
bin/setup-aarch64-cross     # qemu-user, aarch64-linux-gnu-gcc, the Rust target
samples/web/setup.sh        # build, stage, pack: target/web/site
node samples/web/serve.mjs  # http://127.0.0.1:8765/
```

`setup.sh` builds monoruby for aarch64 Linux, twice (about four minutes
each the first time; the second build has the `jit-log` feature, for the
page's [JIT log](#the-jit-log), and `JITLOG=0` leaves it out), downloads
unkernel from npm (the version in `UNKERNEL_VERSION`,
pinned in the script; a prerelease, so expect to move it) and what the Doom
example runs (below; `DOOM=0` leaves it out), and writes a static site of
about 46 MB (36 MB without Doom; the bundles are gzipped already):

| File | |
| --- | --- |
| `index.html` | [the page](index.html): an editor with examples, Run / Stop, the output |
| `sw.js` | [a service worker](sw.js) that makes the page cross-origin isolated ([Several CPUs](#several-cpus)) |
| `monoruby.bundle.gz`, `monoruby.index.json` | the monoruby tree as one gzipped file plus an index ([pack.mjs](pack.mjs)): 39 MB, 14 MB packed |
| `jitlog.bundle.gz`, `jitlog.index.json` | the monoruby binary built with `jit-log`, fetched by the page when a program first runs with "JIT log" ticked: 13 MB, 6 MB packed |
| `unkernel/` | unkernel's browser SDK and `unkernel.wasm`, the kernel |
| `examples/` | the longer examples, [this directory's](examples) |
| `doom.bundle.gz`, `doom.index.json` | DOOM Ruby and a Freedoom WAD, fetched by the page when the Doom example first runs |
| `NOTICE.txt`, `licenses/` | what the site carries, under which licenses, and where the sources are ([Licenses](#licenses)) |

Any static file server can serve it, from any path, with no particular
headers; [serve.mjs](serve.mjs) is one with nothing to install. The browser
needs WebAssembly JSPI: Chrome or Edge 137+, Firefox 153+, Safari 27+.

[smoke.mjs](smoke.mjs) runs every example of the page in headless Chromium
and fails unless each exits 0, unless a run with "JIT log" shows a
compilation, unless Doom drew frames in forked processes where it has
several CPUs, and unless the page got several CPUs where the machine has
four threads (it needs the `playwright` package; about
three minutes, most of them aobench). Given a URL instead of a directory,
it tests a site that is already served:

```sh
node samples/web/smoke.mjs
node samples/web/smoke.mjs https://sisshiki1969.github.io/monoruby/playground/
```

## Publishing

[.github/workflows/web.yml](../../.github/workflows/web.yml) builds the
site on a native arm64 runner (no cross toolchain, and `openssl` is in the
tree), runs `smoke.mjs` on it, and commits it to the `gh-pages` branch as
`playground/`, next to the documentation and the benchmark pages, so it is
served at <https://sisshiki1969.github.io/monoruby/playground/>. It runs
when `samples/web/` changes on `master` and when dispatched by hand
(`gh workflow run web.yml`), which is how the published monoruby is brought
up to date: it is not rebuilt on every push, since each build adds about
15 MB to that branch's history. A pull request that touches `samples/web/`
gets the build and the smoke test without the publishing step.

GitHub Pages serves the files as they are, which is all the page needs.
Three details: the branch has a `.nojekyll` file at its root, without which
Pages drops `unkernel/_chunks/` (Jekyll ignores names that start with `_`);
the bundles are gzipped by `pack.mjs` and inflated by the page
(`DecompressionStream`), because a static host compresses text and
JavaScript but not a file of no type it knows; and the headers that
several CPUs need, which Pages cannot be told to send, come from a service
worker (next section).

## How it works

unkernel's base system is busybox on musl, with no Ruby and no glibc, so the
page brings a whole relocatable monoruby tree (the layout `bin/dist` makes,
see `doc/native_extension_loading.md` §7) and mounts it at `/opt/monoruby`:

```
/opt/monoruby/monoruby        the launcher (a shell script)
/opt/monoruby/bin/monoruby    the interpreter, an aarch64 glibc executable
/opt/monoruby/builtins, lib, stub, default_gems
/opt/monoruby/ext             the extensions: date_core.so, stringio.so, zlib.so,
                              psych.so, libsqlite3_native.so, ...
/opt/monoruby/glibc           ld-linux-aarch64.so.1, libc.so.6, libm.so.6, libgcc_s.so.1
```

The launcher starts the interpreter through the tree's own dynamic loader
(`glibc/ld-linux-aarch64.so.1 --library-path glibc bin/monoruby`), and sets
`MONORUBY_INSTALL_ROOT`, because the process's executable is then the loader
and monoruby could not find its tree from its own path.

The page fetches the bundle, inflates it, slices it into an in-memory file system
(unkernel's `MemoryFs`, served to the guest over 9p), boots the kernel, and
for each run writes the program to a fresh directory under `/work` and
spawns `/opt/monoruby/monoruby main.rb` on pipes, appending what arrives on
stdout and stderr to the output.

Standard output that starts as a binary Netpbm image (`P4`, `P5` or `P6`)
is drawn on a canvas instead, row by row as the bytes arrive. Two
examples rely on that (times in headless Chromium, start included):

| Example | Program | Output | Time |
| --- | --- | --- | ---: |
| Mandelbrot in color | [examples/mandelbrot_color.rb](examples/mandelbrot_color.rb) | 600 × 400 PPM | 2.3 s |
| aobench in color | [examples/aobench_color.rb](examples/aobench_color.rb) | 256 × 256 PPM | 74 to 107 s |

The aobench one is `benchmark/app_aobench.rb` with color added (colored
spheres, a checkerboard floor, a sky, and ambient light that carries the
color of what it comes from) and the benchmark's ray counts; it costs what
the benchmark costs, 2.5 to 4 s natively on the same machine. It is all
`Vec.new`, `rand` and `Math.sqrt`, the kind of code the emulator is slowest
on (see below). Its rows appear as they are rendered.

Standard output that starts as a BMP image (uncompressed; 8 bits a pixel
with a palette, or 24 or 32) is drawn too, and every further BMP replaces
the one before, so a program that keeps writing them is animated. With an
example marked `keys` in the page, standard input stays open, and the keys
pressed while the image has the focus arrive on it as lines: `+KeyW` when a
key goes down and `-KeyW` when it comes up, in the names of the browser's
`KeyboardEvent.code`, each followed by the time of the event in
milliseconds on the page's clock (`+KeyW 5120.3`), for a program that reads
them late.

### The JIT log

monoruby's `jit-log` cargo feature makes the JIT report every compilation
on standard error as it happens: which method, block or loop, for which
class of `self`, how many instructions, how many bytes of machine code and
how long it took, and at exit a summary of the time spent compiling, the
recompilations and the guards that were repaired in place. It is a build
option with no switch at run time, so the site carries a second binary,
which the page fetches only when a program first runs with "JIT log"
ticked and starts on the same tree (the launcher runs the binary
`MONORUBY_BINARY` names in place of `bin/monoruby`). Standard error then
goes to a pane of its own below the output, as it arrives; the pane keeps
the last megabyte, since a long run logs much more (the Doom example's
three-second walk compiles about 280 units and logs 0.8 MB).

### Several CPUs

unkernel can boot its SMP kernel on several CPUs, each a WebAssembly
instance in a worker of its own on one shared memory, and the page asks for
half the machine's threads, at most four (`?cpus=N` asks for N; `?cpus=1`
is the kernel on the page's own thread, as before). Shared memory is given
only to a cross-origin isolated page, which takes two response headers
(`Cross-Origin-Opener-Policy: same-origin`, `Cross-Origin-Embedder-Policy:
require-corp`), so the page registers [sw.js](sw.js), a service worker
that adds them to every response within its directory, and loads itself
once more through it. The first visit therefore loads twice, before
anything large is fetched. Where that fails (no service workers, a private
window that refuses them), the page runs on one CPU.

What several CPUs buy is processes: the "Processes in parallel" example
forks one `fib(32)` per CPU, and in headless Chromium four of them took
0.51 s on four CPUs against 1.57 s on one (2026-12-09, a 4-vCPU machine).
Ruby threads do not gain, since monoruby has a global VM lock as CRuby
has: four threads take as long as four runs one after another, on one CPU
or four. A single process pays a little for the SMP kernel (a run of the
"Hello" example went from 2.9 s to 3.5 s), and the kernel no longer shares
the page's thread, so the page stays responsive while a program runs.

### Doom

Those two together are enough of a display and a keyboard for
[DOOM Ruby](https://github.com/khasinski/doom), a port of the 1993 engine
to plain Ruby (software renderer, game simulation and all). On a desktop
its front end is a Gosu window; [examples/doom.rb](examples/doom.rb) is a
front end for this page instead, under 500 lines: it reads the key lines,
hands the engine one `Ticcmd` per tic at 35 tics a second, and writes each
320 × 240 frame as an 8-bit BMP (`framebuffer.pack("C*")` behind a header
that carries the WAD's palette). There is no sound, menu, automap or
intermission screen; a finished level goes straight to the next. The front
end also replaces one method of the engine, the monsters' sight check: the
engine's is flat (only walls and closed doors block it), so a monster in a
pit saw, and shot, a player whom the edge of the floor above hid from it,
and the player was hit by nothing in view. The replacement follows floor
and ceiling heights the way the original game's `P_CheckSight` does.

`setup.sh` fetches the engine from GitHub at a pinned commit
(`DOOM_COMMIT`) and the levels and graphics from the
[Freedoom](https://freedoom.github.io) release (`FREEDOOM_VERSION`,
`freedoom1.wad`, 29 MB; [freedoom.mjs](freedoom.mjs) takes it out of the
zip), and packs both as `doom.bundle.gz`, which the page mounts at `/opt/doom`
the first time the example runs, with both licenses next to them.
`DOOM=0 samples/web/setup.sh` skips all of it; running the example then
fails with a line that says so.

A frame is nearly all drawing: on one CPU, of 123 ms, the renderer takes
112, a tic of the game 5, and the frame's way out (`pack`, the pipe, the
page's canvas) under 1. So where the guest has more than one CPU
([Several CPUs](#several-cpus)), the front end forks a process per frame,
two or three at once: each draws the world as it was when it was forked,
writes its picture after the one before it (a pipe from each to the next
keeps the order) and exits, while the parent goes on with the tics and the
keys. What a child learns is lost with it, the code monoruby's JIT compiled
there above all, so the parent draws the first frames itself, one in
sixteen after that, and a few more whenever a forked frame takes much
longer than those before it, which is what something new in view looks
like. Played from a script for a minute on two CPUs (Node.js, 2026-12-09,
a 4-vCPU machine), that drew 588 and 747 frames against 372 and 437 by one
process, 16 to 18 a second at the end; in headless Chromium on the same
machine the gain was within the noise between runs. `?cpus=1` is one
process, as before.

Keys are read once per frame at worst, and a slow frame is several tics, so
each key event is applied at the tic its time falls in: a key held for a
third of a frame moves the player for a third of that frame's tics.

In headless Chromium the level loads in about 5 s and the first frames take
half a second each while monoruby's JIT compiles the renderer (the compiler
is emulated too); after about 20 s it settles at 6 to 12 frames a second,
depending on the machine more than on anything else. The page shows the
rate (frames it drew, over the last two seconds) in the corner of the image
and in the status line.
Natively the same front end runs at the engine's 35. Per frame, under
unkernel in Node: 83 ms in the renderer (3.6 ms natively), 19 ms packing and
writing the frame, 3.3 ms a tic.

## What to expect

Measured on a 4-vCPU x86-64 machine with unkernel under Node 24
(2026-12-08, one run each; in headless Chromium 158 `fib(32)` took 0.43 s):

| | native x86-64 | qemu-user aarch64 | unkernel | unkernel, `--no-jit` |
| --- | ---: | ---: | ---: | ---: |
| start (`-e ''`) | 0.07 s | 0.92 s | 1.29 s | 1.25 s |
| `fib(32)` | 0.021 s | 0.213 s | 0.268 s | 1.818 s |
| Float loop, 5M iterations | 0.004 s | 0.059 s | 0.052 s | 6.83 s |
| Hash / Array, 200k entries | 0.107 s | 0.527 s | 1.532 s | 3.751 s |
| 1M small arrays (GC) | 0.245 s | 1.408 s | 4.239 s | 7.379 s |

- monoruby's JIT pays off under emulation too: its code runs at about
  qemu-user's speed, 13 times slower than native.
- The runtime's own Rust code is 15 to 20 times slower than native, and
  code that runs only once (the parser and the bytecode compiler, so
  startup and `require`) is the slowest part: 25 standard libraries take
  10 s to load.
- `fork` works, which it does not under qemu-user (monoruby cannot map its
  JIT code region back in the child there).

Not in the tree: `openssl` (a cross build has no aarch64 OpenSSL to link;
a native aarch64 build has it) and host gems (there is no host CRuby in the
guest, so only the standard library and what monoruby vendors).

## Licenses

Nothing of unkernel, DOOM Ruby or Freedoom is checked in: `setup.sh`
downloads them. The generated site hands them out, though, and
`unkernel.wasm` is a Linux kernel with BusyBox (GPL-2.0), `glibc/` in the
bundle is the build host's C library (LGPL) and DOOM Ruby is GPL-2.0, all
of which ask that their license and a pointer to their source go with the
binary, and Freedoom's license (BSD) that its copyright notice go with the
WAD. So `setup.sh` writes `NOTICE.txt`, which names each part, its version
(for the C library, the distribution package it was copied from), its
license and where its source is, and puts the license texts under
`licenses/`; the page links to it. "Doom" is a trademark of id Software; no
part of the original game's data is used.
