# Integer value ranges in the JIT

The JIT's abstract state knows that a slot holds a fixnum
(`LinkMode::S(Guarded::Fixnum)`), and for a constant it knows the value.
In between it used to know nothing: `i` in `while i < a.size` was "some
fixnum", so `a[i]` still tested for a negative index and `i += 1` still
tested for overflow. This document describes the small range lattice that
now rides beside a fixnum slot, what produces facts for it, and the two
checks it removes.

Code: `codegen/jitgen/state/int_range.rs` (the lattice, transfer functions,
narrowing), `state/slot.rs` (storage), `state/join.rs` (merges),
`state/binop.rs` and `builtins/{array,string,numeric/integer}.rs`
(producers), `compile.rs` `emit_cond_branch` (narrowing at a branch),
`state/index.rs` and the backends (consumers). Tests:
`monoruby/tests/jit_int_range.rs` and the unit tests in `int_range.rs`.

## 1. The lattice

```rust
struct IntRange { bits: u8, below: bool }
```

- `bits == 0`: the sign is unknown.
- `bits in 1..=62`: the value is in `[0, 2^bits)`. Every non-negative
  fixnum is below `2^62`, so `bits == 62` (`IntRange::NONNEG`) means "non-
  negative, nothing more".
- `below`: the value is less than some fixnum, so `value + 1` is still a
  fixnum. A loop test `i < n` leaves it on `i`; `bits <= 61` implies it.

There is no lower bound beyond the sign, and no exact upper bound beyond a
power of two. That is deliberate. The loop JIT's back-edge fixpoint
(`compile/loop_analysis.rs`) re-walks a loop until the head state stops
changing and gives up the compile when it does not converge within its
budget. An exact bound that a loop body moves by one each iteration (`i
>= 0` joined with `i - 1`, say) never converges, which is exactly what the
prototype measured on nbody before the lower bound was dropped. With only
`bits` (which only grows at a join) and `below` (which only goes false),
the lattice is finite and every chain is short, so no widening is needed.
The transfer functions keep it that way by sending any operation that can
grow a value (`+`, `*`, `<<`) straight to `NONNEG`.

A range is stored only on an `S(Fixnum)` slot (`Slot::range`). Any change
of the slot's `LinkMode` resets it to unknown, so a redefinition, a
discard or a guard that re-proves the slot never carries a stale fact.
A fixnum constant (`LinkMode::C`) answers its exact range on demand
(`IntRange::of_const`).

The range takes part in everything a slot's mode takes part in:

- **join** (`join_with`): the per-slot join of the two ranges, applied
  after the mode join. Two *different constants* join to their sign only
  (`NONNEG` or unknown): the first walk of a loop's fixpoint sees the
  entry's `i = 0` and the back edge's `i + 1` folded to `1`, and an exact
  `[0, 2)` would only be the first step of a climb that costs the
  fixpoint one more walk (a whole walk over the loop body, for most loops
  of a program; lee's compile time rose 17% before this rule).
- **equiv** (the back-edge convergence test): two states with different
  ranges are different states.
- **the specialized-call memo** (`memo_eq` / `memo_hash`) and
  `JitArgumentInfo`: an argument's range at the call site is carried into
  the specialized callee's entry state, and is part of the callee's
  identity, so a call with an unproven argument gets its own body.

## 2. Producers

| Operation | Result range |
|---|---|
| fixnum constant `c` | `of_const(c)` |
| `dst = src` (a `Mov`, `copy_slot`) | `src`'s range |
| `Array#size` / `#length` | `[0, 2^60)` (an array of 8-byte values cannot be longer) |
| `String#bytesize` | `NONNEG` |
| `x & y` | the narrower non-negative side |
| `x \| y`, `x ^ y` | the wider side, if both are non-negative |
| `x >> k` (constant `k >= 0`) | `bits - k`, if `x` is non-negative |
| `x << k`, `x >> y` | `NONNEG` if `x` is (the shift deopts on overflow and keeps the sign) |
| `x % c` (constant `c > 0`) | `[0, c)` — Ruby's `%` takes the divisor's sign |
| `x % y` | `y`'s range, if `y` is non-negative |
| `x[i]`, `x[lo..hi]` | `[0, 2)`, `[0, mask]` |
| `x + y`, `x * y`, `x.succ`, `x + k` (`k >= 0`) | `NONNEG` if both are |
| `x / y` | `x`'s bits, if both are non-negative |
| `x - y` | unknown |

## 3. Narrowing at a branch

An integer compare that feeds a conditional branch on its flags
(`integer_cmp_inline` → `gen_cmp_integer_flags` →
`JitContext::set_cond_flags_int_cmp`) records its operands in a
`CmpOperands`: their slots, the local each is a live copy of, and their
ranges and constants *at the compare*. The compare's result temporary may
reuse an operand's slot, so by the branch those facts may be gone from the
state; capturing them first keeps the branch independent of that.

`emit_cond_branch` then applies `IntRange::narrow` to each side: the
taken side learns `x <kind> y`, the fall-through side its negation. Both
operands are narrowed (the right one with the flipped relation), and so
is the local each one copies — `while i < n` compiles to a compare of a
temporary copy of `i`, and the fact is wanted on `i` itself. A copy
source is only named while the copy is live (`SlotState::copy_source`),
so the local cannot have been reassigned in between.

| Proven | Fact |
|---|---|
| `x < c` | `below`; `[0, c)` if `x` was non-negative |
| `x <= c` | `below` if `c` is not the largest fixnum; `[0, c]` if non-negative |
| `x >= c` (`c >= 0`), `x > c` (`c >= -1`) | `NONNEG` |
| `x == c` | `of_const(c)` |
| `x < y` | `below`; `y`'s bits if `x` was non-negative |
| `x <= y` | `y`'s `below`; `y`'s bits if non-negative |
| `x >= y`, `x > y` with `y` non-negative | `NONNEG` |

The result is met with what was already known.

## 4. Consumers

**Array index (stage 1).** `Array#[]` / `#[]=` with a runtime index whose
range is non-negative use `ArrayIndexKind::NonNegFixnum`: the index is
untagged and bounds-checked as before, but the sign test and the
`index += length` fix-up are not emitted (x86-64: `testq; js` and its cold
block; aarch64: `cmp; b.pl` and the inline normalization).

**Overflow check (stage 3).** `IntegerBinOpReg` / `IntegerBinOpImm` carry
a `no_overflow` flag, set when

- `x + y`: both non-negative and both below `2^61`;
- `x - y`: both non-negative (the difference is above `-2^62`);
- `x + 1`: `x` is `below`;
- `x + k`, `k > 0`: `x` below `2^61` and `k < 2^61`;
- `x - k`, `k > 0`: `x` non-negative and `k < 2^61`.

The backends then emit no `jo` / `b.vs`; on x86-64 the register add with
its retag becomes one `lea`. The deopt snapshot is still taken, since the
operand guards of the same instruction use it.

## 5. What it does not do

- No lengths. A fact like "`i < a.size`, so `a[i]` is in bounds" would
  need the array's identity and a proof that nothing resized it between
  the compare and the access; that was stage 4 of the study and is not
  implemented.
- No exact lower bounds, so `x - 1` after `x > 0` is unknown, not
  non-negative.
- Float, Bignum and Rational values have no range.

The pull request that introduced the lattice records its measurements
(Ir, wall time, code size, compile time) on ruby-bench.
