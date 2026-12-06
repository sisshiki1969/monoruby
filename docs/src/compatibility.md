# Compatibility

monoruby aims at CRuby 4.0 compatibility, and measures it against
[ruby/spec](https://github.com/ruby/spec) — the executable specification
suite CRuby itself is tested with. The suite is re-run on every push to
`master` that touches the interpreter, and the results are published as live
dashboards.

## Dashboards

| Dashboard | Scope |
| --- | --- |
| [ruby/spec core](https://sisshiki1969.github.io/monoruby/spec/) | The `core/` group — the built-in classes and modules |
| [ruby/spec library](https://sisshiki1969.github.io/monoruby/library/) | The `library/` group — the standard library |
| [rubyspec-stats](https://sisshiki1969.github.io/rubyspec-stats/) | Daily pass rates for monoruby against CRuby |

Each dashboard carries a per-category table, a history chart, and the raw
`latest.json` / `data/history.csv` behind it. The core dashboard also
publishes per-branch pages for branches under active spec work.

## Where things stand

As of 2026-12-06, [rubyspec-stats](https://sisshiki1969.github.io/rubyspec-stats/)
reports:

| Spec group | Examples (CRuby) | Passing | Pass rate |
| --- | ---: | ---: | ---: |
| Command-line | 175 | 175 | **100%** |
| Language | 2946 | 2948 | **100%** |
| Core library | 23279 | 23257 | **99.9%** |
| Standard library | 6626 | 6347 | **95.8%** |
| Security | 34 | 34 | **100%** |
| C-API | 1670 | 1456 | **87.2%** |
| **Total** | 34730 | 34217 | **98.5%** |

rubyspec-stats runs every implementation against the same ruby/spec checkout
and divides by the number of examples CRuby runs (or the implementation's
own count, if that is larger), so an example monoruby never reaches — a spec
file that crashes or times out before its examples run — counts as a failure.
That is why its `library` rate is lower than the portal's library dashboard,
which divides by the examples that actually ran (6347 / 6389, 99.3%, at commit
`0065118` on 2026-12-04).

Both the core and library numbers are the result of a sustained compliance
push through 2026 (portal dashboards; examples that ran):

| Date | Commit | Group | Examples | Pass rate |
| --- | --- | --- | ---: | ---: |
| 2026-04-27 | `7d2dd48` | `core` | 22520 | 59.5% |
| 2026-08-31 | `a13bfe0` | `core` | 23029 | 97.6% |
| 2026-11-08 | `ebfcdca` | `core` | 23264 | 99.6% |
| 2026-12-04 | `0065118` | `core` | 23292 | **99.9%** |
| 2026-07-22 | `f27e893` | `library` | 5334 | 57.6% |
| 2026-11-08 | `ebfcdca` | `library` | 6384 | 98.5% |
| 2026-12-04 | `0065118` | `library` | 6389 | **99.3%** |

`library` was the frontier: it went from 57.6% to over 99% of the examples
that run in 2026, and the step that did most of the work was the
CRuby-compatible C API layer landed in October. Libraries CRuby backs with a
C extension now run that extension rather than a stand-in. The C-API group
measures that layer directly, by building ruby/spec's own C extensions
against it.

The per-category breakdown, with a history chart for each, is on the
[core](https://sisshiki1969.github.io/monoruby/spec/) and
[library](https://sisshiki1969.github.io/monoruby/library/) dashboards.

## How the numbers are produced

Both dashboards come from the same workflow shape
(`.github/workflows/spec-core.yml` and `spec-library.yml`):

- Every `*_spec.rb` under the group is run through `mspec`, category by
  category, in batches of 10 files.
- Each batch runs under a hard 60-second deadline with `timeout -k 5`. The
  `-k` matters: monoruby installs its own `SIGTERM` handler which is deferred
  to a VM poll point, so a process stuck in a blocking read never dies to a
  plain `TERM`.
- A killed batch prints no summary line, which would lose the tally for all
  ten files, so the batch is re-run one file at a time — completing files are
  counted after all, and the hanging file is pinned down and recorded in
  `data/timeouts.csv`. Both groups currently record **zero** timeouts.
- `--excl-tag fails` excludes examples tagged in this repository's
  `spec/tags/`. Tags are reserved for examples that hang, and there are
  **none** at present, so the published pass rate is an unfiltered one.

How hanging examples are found and tagged is written up in [ruby/spec hang
countermeasures](design/ruby_spec_skip_tags.md). The structural hangs are
gone: a blocking read parks the calling thread on an fd poll with the GVL
released instead of blocking the process, so specs like `core/io/copy_stream_spec.rb` and
`core/io/select_spec.rb` run to completion.

## Running the specs yourself

ruby/spec and mspec are cloned alongside the monoruby checkout, not inside
it. See [Development and Build Options →
ruby/spec](development.md#rubyspec) for the layout and the commands.

## Deliberate differences from CRuby

A few behaviours differ by design rather than by omission:

- **TracePoint is not implemented.** Compiled code speculates on its absence.
- **Backtraces are formatted lazily.** Raise, unwind and catch record what is
  needed; the backtrace string is not built until something asks for it. See
  [Exception handling](design/exception_handling.md).
- **The garbage collector is non-moving**, single-threaded and
  stop-the-world, and generational. Compiled code relies on
  objects not moving. See [GC — mechanism and
  implementation](design/gc.md).
- **Threads are real kernel threads behind a GVL.** Each Ruby `Thread` is an
  OS thread that holds a global lock while it runs Ruby, releasing it at
  safepoints (with 10 ms time-slice preemption) and around blocking
  syscalls. See [Thread / Fiber / non-blocking IO /
  preemption](design/threads.md).

C extensions are not on this list: monoruby ships a CRuby-compatible C API
layer. an extension written for CRuby is rebuilt
against monoruby's headers (API- rather than ABI-compatible) and loaded by a
plain `require`, `extconf.rb` + `make` and `gem install` work against it, and
CRuby's own `ext/date`, `ext/stringio`, `ext/zlib`, `ext/socket`,
`ext/openssl`, `ext/etc` and `ext/bigdecimal` are built from upstream source.
The layer is documented in [CRuby-compatible C API layer](design/c_api.md) and
[Native extension loading](design/native_extension_loading.md).
