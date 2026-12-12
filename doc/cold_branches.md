# Branch counts and cold branch sides

A frameless call (a callee compiled into its caller with no frame of its
own) is refused when anything in the callee needs a frame: a `Fiber.yield`,
a call that may raise through it, a non-frameless callee of its own. Often
that thing sits on a branch side that almost never runs. optcarrot's
`PPU#wait_one_clock` is the example the work started from:

```ruby
def wait_one_clock
  @hclk += 1
  Fiber.yield if @hclk_target <= @hclk
end
```

It is called about 62 million times in a run and reaches `Fiber.yield`
about 5,000 times, yet every call paid for a frame. This document describes
how the interpreter counts branch sides, how the JIT leaves a cold side to
the interpreter so that such a callee can be frameless, and how it notices
when a side changes temperature.

## 1. Counts in the bytecode

`CondBr` / `CondNotBr` and their fused-compare forms (opcodes 4, 5, 12, 13,
`Bytecode::is_counted_branch`) had an unused second word. The interpreter
now counts in it: a `u32` at byte offset 8 (`BRANCH_TAKEN_COUNT`) for the
taken side and one at offset 12 (`BRANCH_NOT_TAKEN_COUNT`) for the
fall-through. The x86-64 handlers add one with a single `addl` on each
side (`vm_condbr`, `vm_condnotbr`); aarch64 uses a load / add / store
(`a64_count_branch`). `NilBr` is not counted: no case was found where
pruning it would make a callee frameless.

Two classifications read the counts:

- **cold** (`Bytecode::cold_branch_side`): a side that ran at most once in
  2^`COLD_BRANCH_SHIFT` (1024) executions, while the other side ran at
  least `COLD_BRANCH_MIN_WARM` (16) times. A never-run side of a branch that
  itself never ran is not cold: there is nothing to judge by.
- **watchable** (`Bytecode::watch_branch_side`): not cold, but rare — at
  most one in 2^`WATCH_BRANCH_SHIFT` (8) executions of a branch that ran
  at least `COLD_BRANCH_MIN_WARM` times.

## 2. Pruning a cold side

When a frameless compile fails, `try_frameless_iseq` (and
`try_frameless_yield`) look at where it failed: the compile records the
basic block that needed a frame (`FramelessPolicy::violation_at`). If the callee
has a cold side and that block cannot be reached once the cold edges are
cut (`reached_when_pruned`), the compile is tried once more with
`prune_cold_branches` set (`pruning_may_help`). Otherwise there is no
retry, so a callee that pruning cannot help costs nothing extra.

In a pruned compile, the cold side of each counted branch is not compiled
(`JitContext::cold_side` → `ColdSide::Prune`). The branch becomes
`AsmInst::ColdBranch`: the warm side counts itself inline (two
instructions) and falls through, and the cold side goes to an
out-of-line stub that counts the cold side and then leaves:

- through a **recompile exit** (`RecompileReason::ColdBranch`) once the
  counts no longer call the side cold — the side has started to run, and
  the recompile compiles it;
- through a plain **deopt** otherwise — an occasional visit to a cold side
  costs one side exit, not a recompile.

The exit resumes the interpreter at the side's first instruction (the
branch destination, or the instruction after the branch for a pruned
fall-through), with the abstract state of that side.

The memo of failed frameless compiles (`frameless_failed`) keys on the
callee's cold sides too (`frameless_site`), so a failure remembered while a
side was warm does not stop a later compile, made after it has turned
cold, from trying again.

## 3. Watching a rare side

Counts stop moving once the code that runs a branch is compiled, so a side
that was warm when the unit was compiled stays warm on paper for good.
optcarrot shows why that matters: `wait_one_clock` yields once in 17 calls
while the game boots, which is when the caller is compiled, and once in
12,000 after.

So a callee that failed to be frameless only because of a rare side
(`watch_may_help`: the violating block is cut off once the cold *and* the
watchable sides are pruned) is specialized framed instead of called, with
`AsmInfo::watch_branches` set. Its watchable branches compile both sides,
count both inline, and send the rare side through a stub that goes on to
the side (`ColdExit::Watch`) until the counts call it cold, and then takes
the recompile exit. The recompiled unit finds the side cold and compiles
the callee frameless. The decision is remembered with the failure
(`frameless_failed` / `FramelessPolicy::rejected` carry a flag), so every call
site of the callee in the unit watches, not just the first.

Watching is limited to those callees on purpose: watching every
frameless-shaped framed callee, and specializing every callee with a rare
branch, cost up to +2.2% Ir on ruby-bench (lee, rubykon, liquid-render,
activerecord) in compile time and inline counting.

## 4. Cost and effect

Measured with cachegrind (4 iterations), inside one binary with the whole
mechanism switched on and off, so that no difference in rustc's code for
the rest of the runtime gets in:

| benchmark | Ir change |
|---|---|
| optcarrot | −4.87% |
| rubyboy | +0.04% |
| chunky-png | +0.07% |
| rubykon | +0.13% |
| lee | +0.23% |

Across a wider set compared with the base build (tinygql, graphql,
ruby-lsp, activerecord, railsbench, erubi-rails, hexapdf, binarytrees,
sudoku) the differences are within ±0.5%, most of it in non-JIT Rust code
(`HashRef::get` alone differs by 28M Ir on rubykon between two builds with
the mechanism off); the liquid benchmarks vary by ±1.5% between runs of
the same binary.
