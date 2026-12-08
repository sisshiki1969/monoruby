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

## Running it

You need Node.js (for `npm` and the scripts; any current version) and, on a
host that is not aarch64 Linux, the cross toolchain:

```sh
bin/setup-aarch64-cross     # qemu-user, aarch64-linux-gnu-gcc, the Rust target
samples/web/setup.sh        # build, stage, pack: target/web/site
node samples/web/serve.mjs  # http://127.0.0.1:8765/
```

`setup.sh` builds monoruby for aarch64 Linux (about four minutes the first
time), downloads unkernel from npm (the version in `UNKERNEL_VERSION`,
pinned in the script; a prerelease, so expect to move it), and writes a
static site of about 55 MB (about 20 MB over the wire with gzip):

| File | |
| --- | --- |
| `index.html` | [the page](index.html): an editor with examples, Run / Stop, the output |
| `monoruby.bundle`, `monoruby.index.json` | the monoruby tree as one file plus an index ([pack.mjs](pack.mjs)) |
| `unkernel/` | unkernel's browser SDK and `unkernel.wasm`, the kernel |

Any static file server can serve it; [serve.mjs](serve.mjs) is one with
nothing to install. The browser needs WebAssembly JSPI: Chrome or Edge 137+,
Firefox 153+, Safari 27+.

[smoke.mjs](smoke.mjs) runs every example of the page in headless Chromium
and fails unless each exits 0 (it needs the `playwright` package):

```sh
node samples/web/smoke.mjs
```

## How it works

unkernel's base system is busybox on musl, with no Ruby and no glibc, so the
page brings a whole relocatable monoruby tree (the layout `bin/dist` makes,
see `doc/native_extension_loading.md` §7) and mounts it at `/opt/monoruby`:

```
/opt/monoruby/monoruby        the launcher (a shell script)
/opt/monoruby/bin/monoruby    the interpreter, an aarch64 glibc executable
/opt/monoruby/builtins, lib, stub, default_gems
/opt/monoruby/ext             the extensions: date_core.so, stringio.so, zlib.so,
                              libpsych_native.so, ...
/opt/monoruby/glibc           ld-linux-aarch64.so.1, libc.so.6, libm.so.6, libgcc_s.so.1
```

The launcher starts the interpreter through the tree's own dynamic loader
(`glibc/ld-linux-aarch64.so.1 --library-path glibc bin/monoruby`), and sets
`MONORUBY_INSTALL_ROOT`, because the process's executable is then the loader
and monoruby could not find its tree from its own path.

The page fetches the bundle, slices it into an in-memory file system
(unkernel's `MemoryFs`, served to the guest over 9p), boots the kernel, and
for each run writes the program to a fresh directory under `/work` and
spawns `/opt/monoruby/monoruby main.rb` on pipes, appending what arrives on
stdout and stderr to the output.

Standard output that starts as a binary Netpbm image (`P4`, `P5` or `P6`)
is drawn on a canvas instead, row by row as the bytes arrive. That is what
the "Mandelbrot (image)" example relies on: it is `benchmark/so_mandelbrot.rb`
as it stands, which prints a 600 × 600 PBM bitmap (about 2 s here, start
included).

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

Nothing of unkernel is checked in: `setup.sh` downloads it. If you publish
the generated site, note that `unkernel.wasm` is a Linux kernel (GPL-2.0)
and `glibc/` is LGPL, so the page needs to say where their sources are.
