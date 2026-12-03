# puma benchmark

Measures [puma](https://puma.io) serving the same apps on **monoruby**,
**CRuby with YJIT** and **CRuby** (the interpreter), and writes a
self-contained HTML report with charts: throughput, latency (p50 / p99,
under load and one request at a time), CPU time per request and memory, for
each app and puma mode.

Two apps are measured:

- **hello**: a Rack lambda returning 14 bytes ([hello/config.ru](hello/config.ru)),
  so that what is measured is puma and the Ruby under it.
- **rails** / **rails_json**: the sample blog of [samples/rails](../../samples/rails)
  in production mode, `GET /posts` (an HTML page with three SQLite queries,
  a CSRF token and a session cookie) and `GET /posts.json`.

in three puma modes by default: `t1` (one thread), `t3` (three threads,
Rails' default) and `w2t3` (cluster mode, two workers × three threads).

## Requirements

- **monoruby**, a release build: `bin/install` puts it on `PATH` (or pass
  `--monoruby target/release/monoruby`).
- **CRuby**, ideally the version monoruby conforms to (4.0.9, see
  `monoruby/vendor/ruby-stdlib/.ruby-version`), built with YJIT (it is when
  `rustc` was on `PATH` at build time). Without YJIT the CRuby+YJIT column is
  left out. The `ruby` that runs `bench.rb` is the CRuby measured, unless
  `--ruby PATH` says otherwise.
- **wrk**: `sudo apt install wrk` (Debian / Ubuntu), `sudo dnf install wrk`
  (Fedora), `brew install wrk` (macOS).
- Linux or macOS. On Linux the report has CPU time split into user and
  system and memory as PSS; elsewhere CPU time is a total and memory is RSS.

`check` tells you what is there and what is missing:

```sh
benchmark/puma/bench.rb check
```

## Running it

```sh
benchmark/puma/bench.rb setup        # once: puma for both Rubies, the two Rails apps
benchmark/puma/bench.rb run --open   # about 45 minutes; opens the report at the end
```

`setup` installs puma for monoruby (through monoruby's own `gem`, so its C
extensions are built against monoruby's C API) and for CRuby, then generates
the sample Rails app twice under `benchmark/puma/work/` (git-ignored): once
with monoruby and once with CRuby, each with its own bundle, and prepares
both for production (`db:prepare`, `assets:precompile`). It takes a few
minutes and is a no-op once done. `--no-rails` installs puma only; the
Rails scenarios are then skipped.

`run` writes `benchmark/puma/results/<date-time>/`:

| File | |
|---|---|
| `report.html` | the report: one file, no external scripts, styles or fonts, so it can be attached or opened offline |
| `results.json` | every measurement (each wrk run, CPU and memory samples, server status) |
| `raw/` | wrk's own output for every run, and each server's log |

The report and `results.json` are rewritten after every scenario, so a run
stopped with Ctrl-C still leaves a report of what it measured.
`bench.rb report DIR` rebuilds `DIR/report.html` from `DIR/results.json`.

### Shorter runs

```sh
benchmark/puma/bench.rb run --quick                    # 3 rounds of 5 s: about 12 minutes
benchmark/puma/bench.rb run --apps hello --configs t1  # one scenario
benchmark/puma/bench.rb run --rubies mono,yjit         # leave CRuby's interpreter out
```

### Options

| Option | Default | |
|---|---|---|
| `--apps LIST` | `hello,rails,rails_json` | `rails_json` runs only the first config unless `--configs` is given |
| `--configs LIST` | `t1,t3,w2t3` | `tN` = single mode, N threads; `wMtN` = M workers × N threads |
| `--rubies LIST` | `mono,yjit,cruby` | |
| `--rounds N` | 5 | rounds, interleaved across the Rubies |
| `--duration SEC` | 10 | each wrk run |
| `--warmup SEC` | 20 | load per server before measuring, for the JITs |
| `--connections N`, `--wrk-threads N` | 16, 2 | the loaded run |
| `--no-latency-run` | | skip the one-connection run (halves the time) |
| `--quick` | | `--rounds 3 --duration 5 --warmup 5` |
| `--monoruby PATH`, `--ruby PATH`, `--wrk PATH` | from `PATH` | also `MONORUBY` / `CRUBY` in the environment |
| `--port N` | 9201 | one port per Ruby from there |
| `--boot-timeout SEC` | 300 | how long a server may take to answer its first request |
| `--work DIR`, `--rails-mono DIR`, `--rails-cruby DIR` | `work/blog-*` | where the Rails apps are |
| `--out DIR` | `results/<date-time>` | |
| `--open` | | open the report when done (`open` / `xdg-open`) |

## How it measures

For each scenario (app × puma mode) one server per Ruby is started side by
side, each on its own port, in production mode and with an empty puma
config ([puma_config.rb](puma_config.rb)) so that only the command line sets
threads and workers. Each server gets `--warmup` seconds of load. Then, for
`--rounds` rounds, every server in turn gets `--duration` seconds of
`wrk -t2 -c16` and then the same with one connection. Interleaving the
rounds spreads a slow period of the machine over all Rubies; the report
shows the median round, with min–max whiskers on throughput.

- **CPU time per request** is the server processes' CPU time (all workers)
  across each loaded run, divided by its requests. It leaves wrk out, so it
  is the steadiest number of the lot.
- **Memory** is summed over the server and its workers after each round,
  largest sample shown. On Linux it is PSS, which splits the pages forked
  workers share; RSS (in parentheses) counts them once per process.
- **Latency** percentiles are wrk's, which corrects for coordinated
  omission: one long pause counts as the many requests that would have
  queued behind it, so p99 shows rare pauses (GC, say) prominently.

Getting steady numbers:

- wrk runs on the same machine as the servers. With few cores, a cluster
  config and wrk compete for them; compare Rubies within one report rather
  than reports from different machines.
- Close what else is running, keep a laptop on mains power, and on Linux
  consider the `performance` CPU governor. Expect ±10–15% between runs of
  the same thing anyway; that is why rounds are interleaved.
- `check` warns when the monoruby is a debug build, or when its install
  root holds debug extensions (a debug `cargo test` puts them there;
  `bin/install` puts release ones back).

## Troubleshooting

- **A server does not come up**: the last lines of its log are printed, and
  the whole log is `raw/server-<scenario>-<ruby>.log`. The other Rubies
  are still measured, and the report lists the failure at the top.
- **`puma is not installed`**: run `setup`, or the `gem install` command
  the message shows.
- **`port N is in use`**: an earlier run's server may still be alive, or
  pick other ports with `--port`.
- **The Rails apps are not set up**: the Rails scenarios are skipped with a
  note (an error if `--apps` names them). Run `setup`; to regenerate an
  app, delete its directory under `work/` first.
- **A response that is not HTTP 200** (a Rails error page, a redirect) is
  flagged at the top of the report: such numbers are not comparable.
