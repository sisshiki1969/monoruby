# monoruby

[![Rust](https://github.com/sisshiki1969/monoruby/actions/workflows/rust.yml/badge.svg?branch=master)](https://github.com/sisshiki1969/monoruby/actions/workflows/rust.yml)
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

Conformance with Ruby has improved dramatically over the course of 2026, driven by an extensive [ruby/spec](https://github.com/ruby/spec)-based compliance effort.
As of 2026-12-06, [rubyspec-stats](https://sisshiki1969.github.io/rubyspec-stats/) (daily-updated pass statistics) reports:

| Spec group | Pass rate | Passing / examples |
| --- | ---: | ---: |
| Command-line | **100%** | 175 / 175 |
| Language | **100%** | 2948 / 2948 |
| Core library | **99.9%** | 23257 / 23279 |
| Standard library | **95.8%** | 6347 / 6626 |
| Security | **100%** | 34 / 34 |
| C-API | **87.2%** | 1456 / 1670 |
| **Total** | **98.5%** | 34217 / 34730 |

The core and library specs are also re-run on every interpreter change, with per-category tables, on the project portal's [core](https://sisshiki1969.github.io/monoruby/spec/) and [library](https://sisshiki1969.github.io/monoruby/library/) dashboards.

The [Compatibility](https://sisshiki1969.github.io/monoruby/docs/compatibility.html) chapter of the documentation breaks the numbers down by category, explains how they are measured, and lists the behaviours that differ from CRuby by design.

Ruby on Rails runs unmodified: [samples/rails](samples/rails/) generates a small blog with a stock `rails new` (default Gemfile, Puma, SQLite, Hotwire) and runs its tests and server on monoruby.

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

## Benchmark

Up-to-date benchmark results (ruby-bench, re-measured on every interpreter change) and the ruby/spec compliance dashboards are published on [the project portal](https://sisshiki1969.github.io/monoruby/).

The [Benchmarks](https://sisshiki1969.github.io/monoruby/docs/benchmarks.html) chapter of the documentation explains the measurement methodology and how to reproduce a run locally. The optcarrot chart below is a one-off measurement on a single x86-64 machine.

### Optcarrot benchmark

Several Ruby implementations described below were measured by [optcarrot](https://github.com/mame/optcarrot) benchmark.

#### Optcarrot fps history (0-3000 frames)

The chart shows how the fps (frames per second; the higher the better) of each implementation evolves from the start of the run to the 3000th frame of `Lan_Master.nes`, so it shows the JIT warm-up as well as the steady-state speed.

![optcarrot_fps_history](./doc/optcarrot_fps_history.png)

#### Versions of used Rubies

- ruby 4.0.9 +YJIT +PRISM [x86_64-linux]
- truffleruby 40.0.0 (2026-09-17) like ruby 4.0.2 Oracle GraalVM JVM [x86_64-linux]
- truffleruby 40.0.0 (2026-09-17) like ruby 4.0.2 Oracle GraalVM Native [x86_64-linux]
- monoruby 0.3.0 (revision 0065118e34) [x86_64-linux]

#### How to measure

The chart is produced by [`bin/opt.rb`](bin/opt.rb). It expects:

- an [optcarrot](https://github.com/mame/optcarrot) checkout next to this repository (`../optcarrot`);
- [rbenv](https://github.com/rbenv/rbenv) with the compared Rubies installed (`4.0.9`, `truffleruby+graalvm-40.0.0` and `truffleruby-40.0.0`; edit the `read(...)` lines at the end of the script to compare others), and a `ruby` on `PATH` for the interpreter-only run.

Run it from the repository root:

```sh
git clone https://github.com/mame/optcarrot.git ../optcarrot
bin/opt.rb          # or e.g. `bin/opt.rb --opt`: extra arguments are passed to optcarrot
```

The script installs the current checkout with `cargo install --path monoruby`, then runs

```sh
<ruby> ../optcarrot/bin/optcarrot -b --print-fps-history -f 3000 [ARGS] ../optcarrot/examples/Lan_Master.nes
```

on monoruby, monoruby `--no-jit`, ruby 4.0.9 `--yjit`, `ruby` (no JIT), TruffleRuby (JVM) and TruffleRuby (Native), one after another.
For each it prints the version, the overall fps and the checksum (the checksum must agree across implementations), and at the end it writes `result.csv` in the current directory: one row per frame, one column of fps values per implementation.
The chart above is a line chart of that file.
