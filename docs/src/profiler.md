# Built-in Profiler

monoruby carries a profiler of its own, behind the `prof` Cargo feature. It
answers the questions that come up when tuning a Ruby program on monoruby, or
monoruby itself:

- which Ruby methods the time goes to, and in which part of the runtime it is
  spent — JIT-compiled code, the interpreter, builtins, the garbage collector,
  the JIT compiler, the parser, `malloc`;
- what allocates objects, and what the collector costs;
- what the JIT compiles, how long each compile takes, and what it compiles
  more than once;
- who calls `malloc`, from Ruby and from Rust.

The result is a text report and a self-contained HTML page with a time line,
flame graphs and sortable tables. This page is the introduction;
[The built-in profiler — reference](design/profiler.md) has every table, how
a sample is taken, and the limits.

## Quick start

```sh
cargo build --release --features prof

# The report on stderr
MONORUBY_PROF=cpu target/release/monoruby script.rb

# The report, the HTML page and the folded stacks in files
MONORUBY_PROF=cpu MONORUBY_PROF_OUT=/tmp/p target/release/monoruby script.rb
#   -> /tmp/p.txt          the report
#      /tmp/p.html         the viewer: open it in a browser
#      /tmp/p.cpu.folded   folded stacks (flamegraph.pl, inferno, speedscope)
```

`MONORUBY_PROF` selects what to measure, as a comma-separated list:

| Mode | Measures |
| --- | --- |
| `cpu` | Samples the Ruby stack and the PC 1000 times a second |
| `alloc` | Counts every object allocation by class and by allocating method, and records the stack of one in every 64, picked at random |
| `malloc` | Counts every `malloc` / `free` and records the Ruby stack and the Rust call site of one `malloc` in every 64, picked at random |
| `all` | All three |

JIT compiles and garbage collections are timed in every mode.

A binary built without the feature has none of this code. A `prof` binary that
is not asked to profile (`MONORUBY_PROF` unset) runs within ±0.4% of a plain
release build, measured in instructions, so it can serve as the everyday
binary.

## An example: optcarrot

The page below is a real one, written by

```sh
MONORUBY_PROF=all MONORUBY_PROF_INLINE=1 MONORUBY_PROF_OUT=optcarrot \
    monoruby bin/optcarrot -b --frames 600 examples/Lan_Master.nes
```

and embedded as it came out. It is live: drag over the time line, switch
tabs, click a frame of the flame graph.
**[Open it in a tab of its own](profiler/optcarrot.html)** for the full
width.

<iframe src="profiler/optcarrot.html" title="monoruby profiler viewer: 600 frames of optcarrot" loading="lazy" style="width: 100%; height: 860px; border: 1px solid var(--table-border-color); border-radius: 6px;"></iframe>

Things to try in it:

- **Drag over the first 300 ms of the time line.** Every table and flame
  graph on the page is recomputed for just that part, and it is a different
  program from the steady state: optcarrot is building its lookup tables
  (`Array#transpose`) while its first frames run, the JIT compiler takes a
  fifth of the samples, and JIT code under a third of them, against more
  than four fifths in the rest of the run. A click, or *Whole run*, clears
  the selection.
- **Click *JIT compile* in the legend above the time line.** The other
  categories turn gray and the compiler's share stands on the baseline, so the
  bursts of compiling are easy to find: most of them in the first 320 ms,
  a tall one at about 860 ms, and one at the very end. A second click
  brings the other categories back.
- **[Flame graph](profiler/optcarrot.html#flame).** Ruby frames are neutral;
  the colored frame under each stack is the category the sample was counted in.
  `Optcarrot::PPU#render_pixel` is in italics and marked `[inlined]`: the JIT
  compiled it into `main_loop`'s block without a frame, and
  `MONORUBY_PROF_INLINE=1` shows it as a frame anyway. Switch the selector
  from *CPU time* to *Objects allocated* or *malloc bytes*, or switch to
  **Callers** to turn the graph over and see who is responsible for the `[GC]`
  category.
- **[Methods](profiler/optcarrot.html#methods).** Self and total per method,
  sortable, with the self time's mix of categories as a bar. Selecting a row
  shows the method's callers and callees.
- **[JIT](profiler/optcarrot.html#jit).** Every compilation unit with its
  samples, code size and compile time, and the methods compiled more than
  once.
- **[Objects & GC](profiler/optcarrot.html#objects)** and
  **[malloc](profiler/optcarrot.html#malloc)**. Allocations by class and by
  method, every collection timed, and `malloc` by Ruby method and by Rust
  call site.

The page is one file with the run's data in it (about 270 KB here, 80 KB of
it the viewer), so it needs no server and no network and can be attached to
an issue or archived as it is. The same run's text report is
[optcarrot.txt](profiler/optcarrot.txt).

## A second example: timings alone

The yellow banner at the top of the page above is there for a reason:
counting objects turns the JIT's inline allocation off, so every allocation
takes the slower runtime path and the CPU times are no longer those of a
normal run. For timings, profile `cpu` in a run of its own:

```sh
cd benchmark
MONORUBY_PROF=cpu MONORUBY_PROF_OUT=aobench-cpu monoruby app_aobench.rb
```

**[Open the aobench page](profiler/aobench-cpu.html)** (110 KB), or read
[its text report](profiler/aobench-cpu.txt), which starts like this (the
lines of each table's caption left out):

```text
---- CPU: 3068 samples, each Ruby thread's wall clock at 1000 Hz ----
sampled run: 3.077 s wall, 3.049 s CPU; one sample = 1.000 ms of one thread's wall clock, while it runs

where the time went
  category                             samples       %
  JIT code                                1664   54.2%
  VM interpreter                             1    0.0%
  JIT stubs / invokers / wrappers          133    4.3%
  builtins / runtime (Rust, libc)         1150   37.5%
  GC                                        78    2.5%
  JIT compile                               24    0.8%
  malloc / free                             17    0.6%
  outside Ruby (no Ruby frame)               1    0.0%

methods by self time (top 30)
     self      %   total      %    jit    vm  stub native    gc  ...  method
     1170  38.1%    2731  89.0%    511     0    17    617    25  ...  block (2 levels) in Scene#ambient_occlusion (app_aobench.rb:205)
     1086  35.4%    1087  35.4%    772     0    75    196    43  ...  Sphere#intersect (app_aobench.rb:75)
      314  10.2%     314  10.2%    266     0    30     11     6  ...  Plane#intersect (app_aobench.rb:106)
      217   7.1%     217   7.1%      4     0     7    206     0  ...  Kernel#rand (native)
```

Every sample is in exactly one category, and a method's self time is split by
category: `Sphere#intersect` spent 772 of its 1086 samples in its own compiled
code, 196 in the runtime and 43 in the collector, which ran for the vectors
it allocates. `Kernel#rand` is a native method and a frame of its own.

## A third example: a server's threads

A program with threads is profiled the same way: every thread that runs
Ruby has a sampling timer of its own, and on the wall clock each wait —
for the GVL, in a call that released it, parked in `sleep` / `Queue` /
`Mutex` / `join` / IO — is recorded whole, with the stack it waited at and
how long it took. The page below is puma serving the "hello" app of
`benchmark/puma/` with three worker threads, under five seconds of `wrk`
load:

```sh
cd benchmark/puma/hello
MONORUBY_PROF=cpu MONORUBY_PROF_OUT=puma-hello \
    monoruby "$(ruby -e 'print Gem.bin_path("puma", "puma")')" \
    -t 3:3 -b tcp://127.0.0.1:9292 config.ru
# in another shell, then Ctrl-C the server
wrk -t2 -c16 -d5s http://127.0.0.1:9292/
```

**[Open the puma page on its Threads tab](profiler/puma-hello.html#threads)**
(360 KB), or read [its text report](profiler/puma-hello.txt).

<iframe src="profiler/puma-hello.html#threads" title="monoruby profiler viewer: puma with three worker threads" loading="lazy" style="width: 100%; height: 1280px; border: 1px solid var(--table-border-color); border-radius: 6px;"></iframe>

What it shows:

- **Threads over time** has one lane per thread, colored by what the thread
  was doing in each part of the run: running (by category, as in the time line)
  or waiting (by kind). The three workers (`puma srv tp 001` … `003`) and
  the reactor are purple most of the time: *waiting for the GVL*. Each
  worker ran for 1.0–1.3 s of the 5.1 s and waited for the GVL for
  2.8–3.1 s, more than twice as long; the reactor waited 3.5 s. Four busy
  threads share one GVL, so each spends most of its life waiting for its
  turn: the server is bound by the work done under the GVL, not by the
  number of threads.
- **The table under it** sums the same per thread: running, *GVL wait*,
  *Blocked* (in a call without the GVL, the reactor's `NIO::Selector#select`)
  and *Parked* (a worker waiting for the next request in `Thread.__stop`,
  the main thread in `Thread#join`). Running plus waiting is the thread's
  whole life. Click a row, or pick a thread in the menu at the top, and
  every tab is narrowed to that thread.
- **The *Waits* button at the top** takes the waits out again, so the time
  line, the flame graph and the methods show the running samples alone —
  where the CPU time went, as on a single thread. With them in, the flame
  graph shows *which* call each wait came from: switch it to
  **Callers** to start from the `waiting for the GVL` frame.
- **The text report** has a *waits* section, by kind and by method and call
  site, and a *threads* table; `PREFIX.wait.folded` has the wait stacks in
  microseconds. The running samples' top method is
  `BasicSocket#setsockopt`, 15% of them: puma uncorks the socket
  (`TCP_CORK` off) after each response, and that call is where the kernel
  sends the response and wakes the client, on CRuby just as here.

## Options

| Variable | Meaning | Default |
| --- | --- | --- |
| `MONORUBY_PROF` | Comma list of `cpu`, `alloc`, `malloc`, or `all` | (off) |
| `MONORUBY_PROF_OUT` | Write `PREFIX.txt`, `PREFIX.html` and `PREFIX.{cpu,alloc,malloc,wait}.folded` | report on stderr, nothing else |
| `MONORUBY_PROF_INLINE` | `1`: show callees the JIT inlined without a frame as frames of their own, marked `[inlined]` | (off: counted as the method they were inlined into) |
| `MONORUBY_PROF_CLOCK` | `wall`: each Ruby thread's wall clock while it runs, at a high resolution, and every wait (for the GVL, blocked, parked) recorded whole. `cpu`: each Ruby thread's own CPU time, at the kernel tick's resolution (often 4 ms), without waits | `wall` |
| `MONORUBY_PROF_HZ` | Sampling rate | 1000 |
| `MONORUBY_PROF_ALLOC_EVERY` | Record the stack of one object allocation in every N, picked at random within each block of N (the counts are exact regardless) | 64 |
| `MONORUBY_PROF_MALLOC_EVERY` | Record the stacks of one `malloc` in every N, picked the same way | 64 |
| `MONORUBY_PROF_TOP` | Rows per table of the text report (the HTML page has them all) | 30 |
| `MONORUBY_PROF_BUF_MB` | Sample buffer, reserved lazily; samples past it are counted as dropped | 512 |

## Good to know

- **Profile `cpu` and `alloc` separately** when the timings matter, as above.
  `MONORUBY_PROF_INLINE=1` does not change what `cpu` costs measurably.
- **The report is written at process exit**, after `at_exit` handlers and
  finalizers. `exit!`, `exec` and a crash write nothing, and a forked child
  writes nothing either.
- **`cpu` is Linux only**, and a `prof` build has so far been tried on Linux
  only (x86-64, and aarch64 under qemu); the other modes do not depend on the
  OS.
- **Several threads**: every thread that runs Ruby is sampled, and every
  record knows the thread it was made on; see [the puma
  example](#a-third-example-a-servers-threads). Native threads that never
  run Ruby are not sampled.
- **Waits are not sampled** — a signal would cut a thread's wait short and
  change what the program does — but recorded whole, by `cpu` on the wall
  clock only: `MONORUBY_PROF_CLOCK=cpu` has the running samples alone, and
  a run without `cpu` (`alloc` or `malloc` alone) records no waits. Recording
  them costs a little: the puma server above served about 7% fewer
  requests a second on the wall clock than unprofiled, 2% fewer on the CPU
  clock.
- **`SIGPROF` belongs to the profiler** while `cpu` is on: a Ruby
  `trap("PROF")` would replace its handler.
- The profiler complements the older measurement features rather than
  replacing them: `profile` (deopt sites and recompile reasons), `jit-log`,
  `deopt`, `gc-log` and `perf` — see
  [Development and Build Options](development.md#cargo-features).

The three example pages were written by monoruby 0.3.0 at commit `9b527f1`
on x86-64 Linux, puma 8.1.4 for the third; the numbers in them are that
machine's.
