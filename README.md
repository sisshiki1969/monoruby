# monoruby

[![Rust](https://github.com/sisshiki1969/monoruby/actions/workflows/master-status.yml/badge.svg)](https://github.com/sisshiki1969/monoruby/actions/workflows/rust.yml?query=branch%3Amaster)
[![codecov](https://codecov.io/gh/sisshiki1969/monoruby/branch/master/graph/badge.svg?token=vAvpafdKER)](https://codecov.io/gh/sisshiki1969/monoruby)
[![justforfunnoreally.dev badge](https://img.shields.io/badge/justforfunnoreally-dev-9ff)](https://justforfunnoreally.dev)

Ruby implementation with yet another JIT compiler written in Rust.

<!-- BEGIN PORTAL-LINKS: the project portal renders its own link list instead of these two bullets (.github/portal/index.html) -->
- 📊 **[Project portal](https://sisshiki1969.github.io/monoruby/)** — benchmark and ruby/spec dashboards, re-measured on every push to `master` that touches the interpreter.
- 📖 **[Documentation](https://sisshiki1969.github.io/monoruby/docs/)** — [installation and build](https://sisshiki1969.github.io/monoruby/docs/installation.html), [development and build options](https://sisshiki1969.github.io/monoruby/docs/development.html), [benchmark](https://sisshiki1969.github.io/monoruby/docs/benchmarks.html), [compatibility](https://sisshiki1969.github.io/monoruby/docs/compatibility.html) and the full [changelog](https://sisshiki1969.github.io/monoruby/docs/changelog.html), plus architecture overviews and the design documents.
<!-- END PORTAL-LINKS -->

## Features

- Written in Rust from scratch. No dependencies on any other Ruby implementations.
- Fast. Currently, monoruby is comparable to ruby 4.0.9+YJIT/ZJIT on many benchmarks, not just optcarrot.
- Parses Ruby source with [prism](https://github.com/ruby/prism), the official Ruby parser (the original hand-written parser was replaced in May 2026).
- Register-based bytecode.
- Generational mark & sweep garbage collector.
- A compact and fast just-in-time compiler with full backends for x86-64 and aarch64. (internally using dynamic assembler [monoasm](https://github.com/sisshiki1969/monoasm))

## Presentations

- Presentation movie and slides for RubyKaigi2026 is [here](https://rubykaigi.org/2026/presentations/s_isshiki1969.html#day2).
- Presentation movie and slides for RubyKaigi2025 is [here](https://rubykaigi.org/2025/presentations/s_isshiki1969.html#day2).
- Presentation movie and slides for RubyKaigi2024 is [here](https://rubykaigi.org/2024/presentations/s_isshiki1969.html#day2).

## Compatibility

[![ruby/spec pass rate](./doc/rubyspec_stats.svg)](https://sisshiki1969.github.io/rubyspec-stats/)

[ruby/spec](https://github.com/ruby/spec) results from [rubyspec-stats](https://sisshiki1969.github.io/rubyspec-stats/) (updated daily); see [Compatibility](https://sisshiki1969.github.io/monoruby/docs/compatibility.html) for the per-category numbers, how they are measured, and the behaviours that differ from CRuby by design.

Ruby on Rails runs unmodified: [samples/rails](samples/rails/) generates a small blog with a stock `rails new` and runs its tests and server on monoruby.

monoruby also runs in a browser tab, JIT included: [try it](https://sisshiki1969.github.io/monoruby/playground/). [samples/web](samples/web/) boots the aarch64 Linux build on [unkernel](https://github.com/pithings/unkernel), a Linux kernel compiled to WebAssembly.

## Benchmark

[![Speed relative to YJIT](./doc/bench_vs_yjit.svg)](https://sisshiki1969.github.io/monoruby/bench/)

Selected [ruby-bench](https://github.com/ruby/ruby-bench) results from the latest x86-64 run of the [benchmark dashboard](https://sisshiki1969.github.io/monoruby/bench/), as speed relative to CRuby 4.0.9 + YJIT; see [Benchmark](https://sisshiki1969.github.io/monoruby/docs/benchmarks.html) for the methodology.

### Optcarrot

fps (frames per second; higher is better) of [optcarrot](https://github.com/mame/optcarrot) from the start of the run to the 3000th frame of `Lan_Master.nes` — JIT warm-up as well as steady-state speed. A one-off measurement on a single x86-64 machine; see [Benchmark](https://sisshiki1969.github.io/monoruby/docs/benchmarks.html#optcarrot-fps-history) for how to reproduce it.

![optcarrot_fps_history](./doc/optcarrot_fps_history.png)

- ruby 4.0.9 +YJIT +PRISM [x86_64-linux]
- truffleruby 40.0.0 (2026-09-17) like ruby 4.0.2 Oracle GraalVM JVM [x86_64-linux]
- truffleruby 40.0.0 (2026-09-17) like ruby 4.0.2 Oracle GraalVM Native [x86_64-linux]
- monoruby 0.3.0 (revision 0065118e34) [x86_64-linux]

### Other benchmarks

The full ruby-bench suite is re-measured against YJIT and ZJIT on every interpreter change: see the dashboards for [x86-64](https://sisshiki1969.github.io/monoruby/bench/) and [aarch64](https://sisshiki1969.github.io/monoruby/bench-arm64/).

## Prerequisites

### Platform

- x86-64 Linux — the CPU must support AVX (every Intel / AMD x86-64 since 2011 but some low-end Pentium / Celeron / Atom parts); monoruby stops with a message at startup otherwise.
- aarch64 — macOS on Apple Silicon is fully supported (VM + JIT); CI runs natively on GitHub's Apple Silicon (`macos-latest`) runners. Linux arm64 works as well.

## How to run

See [Installation and Build](https://sisshiki1969.github.io/monoruby/docs/installation.html) for prebuilt binaries, platform notes, what the build installs, and the full command-line reference.

(1) Install Rust.

[Check here to install Rust](https://www.rust-lang.org/tools/install) if you have no Rust yet.

_Caution!!_ **only nightly Rust works** for monoruby. You do not have to select the channel yourself: `rust-toolchain.toml` pins the exact nightly the project is tested against, and `rustup` installs and uses it automatically the first time you run `cargo` in the checkout.

(2) Clone this repository.

```sh
git clone https://github.com/sisshiki1969/monoruby.git
cd monoruby
```

(3) Build and run monoruby with Ruby script file.

```sh
cargo run --release -- test.rb
```

(4) or, Launch REPL.

```sh
cargo run --bin irm
```

or

```sh
bin/irm
```

(5) or, install `monoruby` and `irm` onto your `PATH`.

```sh
bin/install    # cargo install + the native extensions (psych, zlib, …)
monoruby test.rb
irm
```

## Using monoruby in GitHub Actions

This repository doubles as a `setup-monoruby` action; the ref after `@` selects the monoruby version:

```yaml
steps:
  - uses: sisshiki1969/monoruby@master # or a release tag
  - run: monoruby my_script.rb
```

It uses a prebuilt release binary when one exists and otherwise builds from source and caches the result.
See [Prebuilt binaries](https://sisshiki1969.github.io/monoruby/docs/installation.html#prebuilt-binaries) for the details and the full list of inputs and outputs.
