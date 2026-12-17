# The built-in profiler (`--features prof`)

A profiler for tuning monoruby itself: which Ruby methods the time goes to,
and in which part of the runtime (JIT code, the interpreter, builtins, GC,
the JIT compiler, the parser, `malloc`); what allocates objects; what the
collector costs; what the JIT compiles and recompiles; and who calls
`malloc`. The code is `monoruby/src/prof.rs`.

It complements the older measurement features rather than replacing them:
`profile` (deopt sites, recompile reasons, method caches), `jit-log`
(per-unit compile logs), `deopt`, `gc-log` (exit totals and the
`malloc` size-class histogram) and `perf` (a perf map for `perf record`).

## Enabling it

```sh
cargo build --release --features prof
MONORUBY_PROF=cpu target/release/monoruby script.rb        # report on stderr
MONORUBY_PROF=all MONORUBY_PROF_OUT=/tmp/p target/release/monoruby script.rb
#   -> /tmp/p.txt, /tmp/p.html (the viewer: open it in a browser),
#      /tmp/p.cpu.folded, /tmp/p.alloc.folded, /tmp/p.malloc.folded
```

A build without the feature has none of this code. A `prof` build that is
not asked to profile anything (`MONORUBY_PROF` unset) differs from a plain
release build by one relaxed load per `malloc` / `free` and per phase
change; measured with cachegrind it is within ±0.4% Ir of master
(so_nbody +0.38%, binarytrees −0.20%, both mostly code layout).

| Variable | Meaning | Default |
|---|---|---|
| `MONORUBY_PROF` | Comma list of `cpu`, `alloc`, `malloc`, or `all` | (off) |
| `MONORUBY_PROF_CLOCK` | `wall`: every thread that runs Ruby, each on a high-resolution wall-clock timer of its own while it runs, and every wait (for the GVL, in a call without it, parked) recorded whole ([below](#waits-the-wall-clock-mode)). `cpu`: CPU time, every thread that runs Ruby, each on its own CPU clock (one `CLOCK_THREAD_CPUTIME_ID` timer per thread), but only as fine as the kernel tick (often 4 ms, i.e. ~250 Hz); no waits | `wall` |
| `MONORUBY_PROF_HZ` | Sampling rate | 1000 |
| `MONORUBY_PROF_ALLOC_EVERY` | Record the whole stack of one object allocation in N, picked at random in each run of N (the per-class / per-method counts are exact regardless) | 64 |
| `MONORUBY_PROF_MALLOC_EVERY` | Record the stacks of one `malloc` in N, picked the same way | 64 |
| `MONORUBY_PROF_OUT` | Write the report to `PREFIX.txt`, [the viewer](#the-viewer-prefixhtml) to `PREFIX.html` and the stacks to `PREFIX.{cpu,alloc,malloc}.folded` | stderr, nothing else |
| `MONORUBY_PROF_INLINE` | `1`: show frameless-inlined callees as frames of their own (see [below](#frameless-inlined-callees-monoruby_prof_inline1)) | (off) |
| `MONORUBY_PROF_TOP` | Rows per table | 30 |
| `MONORUBY_PROF_BUF_MB` | Sample buffer (reserved lazily; samples past it are counted as dropped) | 512 |

The `.folded` files are Brendan Gregg's folded-stack format: feed them to
`flamegraph.pl`, `inferno-flamegraph` or speedscope. In the CPU stacks the
last two frames are the category (`[jit]`, `[vm]`, `[native]`, `[gc]`, …) and,
for samples outside generated code, the native function the PC was in.

## The viewer (`PREFIX.html`)

With `MONORUBY_PROF_OUT`, the run also writes `PREFIX.html`: the same
profile as a page to explore in a browser. It is one self-contained file
— the page (`monoruby/src/prof/viewer.html`, compiled into a `prof`
binary) with the run's data in it — so it needs no server and no network,
and can be copied, attached or archived as it is. Light and dark follow
the system (or the button at the top right).

Three pages to try, written by real runs (optcarrot with all three
profiles, aobench with `cpu` alone, a puma server with three worker
threads), are on the documentation site:
<https://sisshiki1969.github.io/monoruby/docs/profiler.html>.

- **Time line** (when `cpu` is on) — the run cut into up to 300 equal spans
  of wall time, each drawn as its CPU samples' mix of categories, with the
  objects allocated and the bytes `malloc`ed in each below. **Drag over a
  part of it** and every table and flame graph on the page is recomputed for
  that part: the warm-up apart from the steady state, one GC burst, the
  stretch where the JIT was compiling. A click, or *Whole run*, clears the
  selection. **Click a category in the legend** to pick it out: it moves to
  the bottom of each bar in its own color, so its share reads off the axis,
  and the other categories turn gray; a second click (or Escape) brings them
  back.
- **Thread** (the menu at the top, when more than one thread ran Ruby)
  — look at one thread: the time line and every tab are recomputed for
  its records alone, as for a part of the run.
- **Overview** — the totals, the categories, the hottest methods, the most
  allocated classes, the collector.
- **Flame graph** — of CPU time, objects allocated, `malloc` calls or
  `malloc` bytes. Ruby frames are neutral; the colored frame under each
  stack is what the sample *was*: its category and, outside generated code,
  the Rust / C function the PC was in (for objects, the class; for
  `malloc`, the Rust call site). A frameless-inlined callee is in italics
  and marked `[inlined]`. Click a frame to zoom into it, type in the box
  to highlight frames by name (and read off their share), and switch to
  **Callers** to turn the graph over: leaves at the top, their callers
  below — who is responsible for `memmove`, or for the `[GC]` category.
- **Threads** (when more than one thread ran Ruby) — one row per
  thread: its name (`Thread#name` when it ended, else its block's
  location), its OS thread id, the part of the time line it ran in, its
  CPU samples with their mix of categories, its objects and `malloc`s, and in
  the wall-clock mode how long it ran, waited for the GVL, was blocked in
  a call without it and was parked. Above the table, **Threads over
  time** draws one lane per thread across the run, each bucket colored by
  what the thread was doing: running (by category) or waiting (by kind). Click
  a row or a lane to pick the thread out (the same as the menu). The flame
  graph's **Threads as roots** splits the graph by thread.
- **Waits** (the button at the top, in the wall-clock mode) — waits are
  part of the time line, the flame graph and the tables, as categories of
  their own; *hidden* leaves the running samples alone, as a CPU-clock
  profile would show them.
- **Methods** — self and total per method for the same four measures,
  sortable, with the self time's mix of categories as a bar. Selecting a
  method shows its callers, its callees and what its self time (or its
  allocations) consisted of; *Show in flame graph* highlights it there.
- **Native functions**, **JIT** (every compilation unit with its samples,
  code size and compile time; what was compiled more than once; the
  frameless-inlined callees), **Objects & GC**, **malloc** — the report's
  other tables, sortable.

The numbers are the report's: the page computes them from the same
records. Two things differ. The object tables are the exact counts for
the whole run, but for a selected part of the run they are estimates from
the sampled stacks (one allocation in `MONORUBY_PROF_ALLOC_EVERY`), and
the page says so. And nothing is cut to `MONORUBY_PROF_TOP` rows.

The data is the stacks themselves, not the tables: every distinct stack
once per thread (`View` in `prof.rs` describes the format), and per bucket
of the time line how often each occurred. A record's bucket is the time it
was made at, so the records of every thread line up whatever clock the
samples were taken on; the number of buckets comes from the number of CPU
samples, so the time line needs `cpu`, and without it there is one bucket
and no time line. Sizes are modest: the page of a
600-frame optcarrot run with all three profiles is about 250 KB, 80 KB of
it the viewer.

The report is written at process exit, after `at_exit` handlers and
finalizers. `exit!`, `exec` and a crash write nothing; a forked child
writes nothing either (only the process that started profiling reports).

## What the report contains

Every table starts with its title, a caption (the lines starting with
`# `: what the rows are and how to read the columns) and its column
heads. `grep -v '^  #'` drops the captions.

### `cpu`

- **where the time went** — every sample put in one category, in this order
  of precedence: the runtime *phase* the thread was in (GC, JIT compile,
  parse / bytecodegen, the global allocator, the profiler's own
  bookkeeping), else where the PC was: the VM's code ("VM interpreter"), a
  JIT unit's code ("JIT code"), elsewhere in JIT memory ("JIT stubs /
  invokers / wrappers" — the native-method wrappers live there), or
  outside it ("builtins / runtime": Rust and libc).
- **methods by self time** — self is the newest Ruby frame (a native
  method such as `Array#sort` is a frame of its own), split by category;
  total is every sample with the method anywhere on the stack.
- **methods by total time**.
- **JIT units by samples in their code** — which compiled units the JIT
  time is spent in, with their code size.
- **native functions by self samples** — the symbol the PC was in, for
  every sample outside generated code, tagged with its category.

### Threads

When more than one thread ran Ruby, the report ends with a **threads**
table: per thread, its CPU samples by category, its objects (exact) and
`malloc` calls (estimated), when it ran and its name. Every record carries
the number of the OS thread it was made on (0 for the main thread, then 1,
2, … in the order the Ruby threads started; records of threads that never
ran Ruby, such as the allocator's, form a row of their own). The other
tables are the sum over all threads. In the wall-clock mode the table also
has each thread's time waiting for the GVL (`gvl`), in a call without it
(`blocked`) and parked (`parked`): with its samples, that is the thread's
whole life.

### Waits (the wall-clock mode)

In the wall-clock mode every thread that runs Ruby is sampled on its own
wall clock while it runs, and every time it waits the wait is recorded
once, whole: its kind, its Ruby stack when it began and how long it took.
A waiting thread is not signalled — a `SIGPROF` would end its `poll` or
futex wait early (`EINTR`) and change what the program does — so its
timer is paused for the wait and resumed with the countdown it had left,
which keeps a thread that runs in stretches shorter than the interval (a
server's request between two waits) sampled for the time it runs. The
kinds are:

| Kind | Where |
|---|---|
| waiting for the GVL | `Gvl::acquire`'s slow path and `Gvl::yield_now`, while another thread holds it |
| blocking call without the GVL | `scheduler::without_gvl`: a syscall that blocks in the kernel (`flock`, `waitpid`, `getaddrinfo`) or a blocking extension call, which may also be computing |
| sleep / Queue / Mutex / ConditionVariable | parked (`scheduler::park`) in `sleep`, `Thread.stop`, `Queue#pop`, `Mutex#lock`, `ConditionVariable#wait`; and the `nanosleep` of `sleep` when no other thread exists |
| Thread#join / #value | parked in a join |
| waiting for IO | parked until an fd is ready (`IO#read`, `IO.select`, `accept`); and, when no other thread exists, an IO operation on an fd that was not ready when it started (the operation itself blocks: the wait includes it) |

The report's **waits** section has the waits by kind (count, total, mean
and longest) and by method and call site, and `PREFIX.wait.folded` has
their stacks in microseconds; the report's other CPU tables are the
running samples alone. In the page's time line, flame graph and methods
tables, a wait counts as the samples it would have been had the
thread been sampled (its duration over the interval), in its kind's category,
spread over the buckets it spans, so a thread's running and waiting add up
to its time. The page's *Waits* button takes them out again.

### JIT

Every compile (with or without `cpu`): count, loop compiles, abandoned
compiles, total compile time and code size; the slowest compiles; and the
units compiled more than once, with their total time — the recompiles. A
unit is a method or one of its loops for one class of self; a loop is
named by the line it starts at (`[loop at line 4]`), so the loops of one
method are told apart and only a loop compiled again is a recompile.

### `alloc` and GC

Object allocations counted exactly by class, by allocating method (the
newest Ruby frame when `RValue::pack` runs), and by both. Every collection
is timed (with or without `alloc`): minor and major separately, mark and
sweep, objects marked per collection. A collection leaves most of its
sweep to be done lazily, page by page as the allocator needs cells (and the
rest of it before the next collection marks); that sweeping is the `lazy`
row, timed per stretch, so the GC total is the pauses plus the lazy sweep,
as `GC.total_time` counts it.

**`alloc` changes the code being measured.** The JIT's inline allocation
(`emit_cell_acquire`) never calls into the runtime, so with `alloc` on it
is not emitted and every allocation takes the runtime path. Counts are
exact; time is not representative (binarytrees at depth 18 runs 2.2×
slower). Profile `cpu` in a separate run.

### `malloc`

Exact counts and bytes of `malloc` / `free` through the global allocator,
and for one `malloc` in every N its Ruby stack and its native call chain: the
estimated calls and bytes by Ruby method, and by Rust call site (the first
native frame that is not allocator plumbing — `alloc::`, `core::`,
`hashbrown::`, `smallvec::`, …).

## Frameless-inlined callees (`MONORUBY_PROF_INLINE=1`)

A callee the JIT inlined without a frame (frameless specialization,
`jitgen/compile/frameless_call.rs`) has no control frame, so the frame
walk cannot see it. By default its time, allocations and
`malloc`s are reported against the method whose frame it ran in, and the
callee's own row only holds what it did while it still had a frame (in the
interpreter, or from a call site that was not inlined). A small row for a
getter says nothing about how much time is spent in it.

With `MONORUBY_PROF_INLINE=1` the callee gets a frame in the report:

```
methods by self time:
     self      %   total      %    jit  ...  method
      151  33.7%     151  33.7%    151  ...  V#dot (inl.rb:4)
      129  28.8%     448 100.0%    129  ...  Object#work (inl.rb:13)
       85  19.0%     121  27.0%     85  ...  V#each2 (inl.rb:7)
       36   8.0%      36   8.0%     36  ...  block in Object#work (inl.rb:18)

frameless-inlined callees by self samples, callee <- the method it ran in:
      151  33.7%  V#dot (inl.rb:4) <- Object#work (inl.rb:13)
       36   8.0%  block in Object#work (inl.rb:18) <- V#each2 (inl.rb:7)
```

- **methods by self / total time**, the allocation tables and `malloc`'s
  "by Ruby method" count an inlined callee like a called one. A method's
  row is the sum of its framed and its inlined executions.
- **frameless-inlined callees by self samples** is the inlined part
  alone, per (callee, method whose frame it ran in). A callee nested in
  another frameless callee is listed under the method that has the frame.
- In the folded stacks the callee is a frame marked `[inlined]`.
- "JIT units" is unchanged: the callee's code is part of the unit.

How: the JIT reports the address range of every frameless body it emits
(main and cold page), with the callee and the function whose frame the
body runs in. Bodies nest as the inlining does. Each CPU sample,
allocation and sampled `malloc` records its *site*: the PC if it is in
JIT memory, otherwise the first return address into JIT memory on the
native frame-pointer chain (looked for up to 64 frames up), which is the
call from generated code into the runtime. At exit a site inside a body
gives the chain of callees, applied only if the sample's newest Ruby
frame is the function the body was compiled into.

What it costs: nothing when off. When on, the JIT records two address
pairs per frameless body; a CPU sample walks a few more native frames; an
object allocation walks the native stack up to the JIT frame (a loop
that does nothing but allocate ran 38% more instructions under
`alloc` with it than without; more on a fiber's stack, where every read
is probed). `malloc` and `cpu` do not change measurably.

What it cannot tell:

- An object the escape analysis kept virtual in the callee and
  materialized after the body returned (an Array the callee returns,
  stored by the caller) is allocated by the caller's code, and is charged
  to the caller.
- A sample in the few instructions around the body (filling the callee's
  window, restoring the caller's float registers) is the caller's.
- Callees inlined by other means (attribute readers and writers, the
  builtin methods the JIT expands inline) have no body of their own and
  stay with the caller.

## How a sample is taken

Each OS thread knows the `Executor` running on it: `prof::start` sets it
for the main program, `prof::enter_thread` for a native thread's body, and
`prof::set_executor` follows every fiber switch (`Fiber#resume` /
`#transfer`, the enumerator fibers). Each thread
also carries a phase byte, set by guards around `Allocator::gc`, the JIT
compile in `Codegen::compile`, the parser and `bytecode_compile`, and the
global allocator.

A sample is the phase, the PC, the `FuncId` of every Ruby frame (the `cfp`
chain, read from the executor's `cfp` field; each control frame points at
its local frame, whose `Meta` holds the `FuncId`) and up to 8 native
return addresses (the frame-pointer chain, which `-Cforce-frame-pointers`
keeps intact, generated code included; the workspace's `Cargo.toml` sets it
in its profiles, because a `RUSTFLAGS` or a `target.<triple>.rustflags`
would replace a `build.rustflags` in `.cargo/config.toml` rather than add
to it, and without frame pointers every wait's site and `malloc` call site
is `<unknown>`). It goes into a lock-free,
lazily-committed buffer and is decoded only at exit.

The CPU sample is taken inside the `SIGPROF` handler, so it may interrupt
any instruction. A call publishes its control frame before it stores the
frame's `lfp`, so for two instructions the newest frame holds a stale
`lfp`. The handler therefore reads through a fault-free reader: addresses
in the interrupted thread's own stack directly, anything else (heap
frames, a fiber's stack) after probing it with `process_vm_readv`, which
fails instead of faulting. A stale `FuncId` that names no function is
dropped at report time. The allocation hooks are called synchronously,
where frames are consistent, and read directly.

PCs are classified at exit, when every region is known: the VM's code
(`vm_code_position`), each JIT unit's main and cold ranges (recorded when
the unit is compiled; old code is never reused, so the ranges stay
unique), and the rest of the JIT pages (`JitMemory::include`). Native PCs
are symbolized from the executable's own `.symtab` (which `backtrace`
alone misses for LLVM's `.llvm.*` local symbols), then with `backtrace`,
then as `object+offset`.

## Limits

- The sampled stacks of objects and `malloc`s are one event in N, picked
  at random within each run of N events (a thread's own sequence, with
  a fixed seed per thread). Taking every N-th instead would lock onto a
  program that repeats itself with a period sharing a factor with N — an
  A and a B allocated in turn, N = 2, and every sample is a B — however
  long it ran. Each sample stands for N events, so the estimates are
  unbiased, but they are estimates: a class with few allocations can be
  missed or over-counted by one sample's N.
- A sample reads the interrupted thread's frames directly on its own
  stack, the running fiber's stack and the running executor; anything
  else (a frame captured on the heap, the native chain past the stack) is
  probed with `process_vm_readv`. Where that call is unavailable (some
  sandboxes answer `ENOSYS` or `EPERM`) those reads fail, the samples can
  show fewer Ruby frames or none ("outside Ruby"), and the report and the
  page say how many samples were affected.
- A record keeps at most 256 Ruby frames, the newest. A deeper stack is
  cut: its root is a `[truncated: more callers]` frame, and the report
  (and the page) says how many stacks were cut.
- Frameless-inlined callees have no frame, so their time and allocations
  go to the method they were inlined into unless `MONORUBY_PROF_INLINE=1`
  is set. A method JIT unit that inlines callees shows up as one row in
  "JIT units" either way.
- Both clocks sample every thread that runs Ruby (the main program and
  each `Thread`'s body): each such thread arms a timer of its own
  (`prof::enter_thread`, deleted by `prof::leave_thread`), on
  `CLOCK_MONOTONIC` in the wall-clock mode and on its CPU clock with
  `MONORUBY_PROF_CLOCK=cpu`, whose `SIGPROF` is directed at that thread
  and unblocked there. A process-wide timer would not do: a `Thread`'s
  kernel thread blocks the asynchronous signals so that process-directed
  ones reach the main thread, so every sample of a server (puma) used to
  land in the main thread's `Thread#join`. Native threads that never run
  Ruby are not sampled.
- Waits cost a record each. On a puma "hello" server (3 workers, about
  9,000 waits a second) the wall-clock mode served 7% fewer requests a
  second than the same binary unprofiled, the CPU clock (no waits) 2%
  fewer. A program with one thread pays only for its own sleeps and IO
  waits.
- A "blocking call without the GVL" is time off the GVL, not necessarily
  idle: an extension that releases the GVL to compute is in it too.
- The program's boot (`Executor::init`'s prelude) runs before the timer is
  armed; its `malloc`s are sampled, with no Ruby frame.
- `SIGPROF` belongs to the profiler while `cpu` is on; a Ruby
  `trap("PROF")` would replace its handler.
- Linux only for `cpu` (it reads the signal context and uses
  `timer_create` / `process_vm_readv`); `alloc`, `malloc`, GC and JIT do
  not depend on the OS, though a `prof` build has so far been tried on
  Linux only (x86-64, and aarch64 under qemu).
