# The `&block` parameter

How a named `&block` parameter is represented, and why. The scheme is
CRuby's (`getblockparam` / `setblockparam` / `getblockparamproxy` with the
`VM_FRAME_FLAG_MODIFIED_BLOCK_PARAM` flag), with the flag folded into the
parameter's local slot.

## The problem

A block is passed as a *block handler* in the frame (`LFP_BLOCK`): a fixnum
proxy naming the caller's block literal, a `Proc`, or a `Symbol` for `&:sym`.
`yield` and `&block` forwarding use the handler as it is. Turning it into a
`Proc` object (heap-promoting the caller's frame) is only needed when the
parameter is used as a *value*, so that is done lazily.

But the parameter is also an ordinary local variable: `block = ... unless
block`, `block ||= proc { }`, an assignment from a nested block. A reference
cannot be classified "before / after assignment" lexically (loops, one branch
of a conditional, closures created earlier), so the representation has to be
dynamic.

## The representation

Every named `&block` parameter (not an anonymous `&` or `...`) owns a local
slot, right after the parameters (`ISeqInfo::block_param_slot`). The
prologue (`InitMethod`, the VM's `clear_block_param` / the JIT's
`init_func`) clears it to 0 — `Option<Value>::None`, the same "no value was
ever put here" a not-given optional argument has — meaning "not assigned;
the frame's block handler is the value". A `Value` is never 0, so an
assignment can never be mistaken for the empty state.

| operation | bytecode | what it does |
|---|---|---|
| assignment (`block = v`, from this frame or a nested block) | a plain local store | the slot is no longer 0 |
| read as a value (`block`, `block.call`) | `BlockArg(dst, outer, slot)` | the slot's value if non-zero; else the handler materialized into a `Proc` (`Executor::block_param_proc`), **cached back into `LFP_BLOCK`** so every read answers the same object (`b.equal?(b)`) |
| truth test (`if block`, `unless block`, `block ? a : b`, `while block`, an operand of `&&` / `\|\|` in a condition) | `BlockParamTruth(dst, outer, slot)` | the slot's value if non-zero; else `true` / `nil` by whether the frame has a block. **No Proc** |
| `block.call(args)` (also `block&.call`, `block.()`) | `BlockParamYields` + `BlockParamRecv` + a `yield` and a call (below) | a block literal or a `&:sym` is yielded to. **No Proc** |
| `&block` forwarding | `BlockArgProxy(dst, outer, slot)` | the slot's value if non-zero; else the handler, a proxy re-encoded with the extra frame depth: +1 for `outer == 0`, and for a nested block the live control frames between it and the method, counted at run time (`Executor::forward_block_param`), so forwarding never materializes a Proc or promotes a frame (it falls back to the Proc only when the depth overflows a proxy) |
| `yield` / `block_given?` | unchanged | the frame's block handler, never the local (CRuby: `yield` after `b = proc {}` still calls the original block) |
| `binding.local_variable_get(:block)` | `Binding#local_variable_get` | an empty slot answers `block_param_proc` |

`outer` is the frame depth (a nested block reads its method's parameter),
`slot` the parameter's slot in that frame; `slot == 0` is an anonymous
parameter (no slot, no check). Bytecodegen never emits a plain slot read for
the parameter's name (`refer_local` / `refer_dynamic_local_read` answer
`None` for it), so the empty slot is never observed by Ruby code. The GC
already skips empty slots (a not-given optional argument is one too).

## Without the Proc: the truth test and `block.call`

Making the Proc is not just an allocation: it moves the **caller's** frame
to the heap, and a heap frame cannot run compiled code (the JIT addresses
locals off `rbp`). After `def each(&block); return to_enum unless block; …`
the caller's remaining loops ran interpreted, 213 instructions per iteration
against 17 (#2615). The two commonest uses of the parameter need no Proc, as
in CRuby (`getblockparamproxy`).

**The truth test.** Where the parameter is the whole of a condition
(`gen_opt_condbr`), `BlockParamTruth` answers the assigned value, or `true` /
`nil` for an empty slot. `!block`, `block.nil?` and `block || x` as a value
still read it with `BlockArg`.

**`block.call(args)`.** A call of `call` on the parameter of the method the
code is in (also from a nested block), with no block argument of its own, is
compiled as both a `yield` and a call, chosen at run time:

```
  %c = block_param_yields            ; can this be a yield?
  %r = block_param_recv              ; the receiver, if it cannot
  <arguments>
  condnotbr %c, call
  %dst = yield <arguments>
  br merge
call:
  %dst = %r.call(<arguments>)
merge:
```

`BlockParamYields` is `true` when the slot is empty, the handler is a block
literal's proxy or a bare Symbol, and `Proc#call` is the builtin. A handler
that is already a `Proc` takes the call: it may carry a singleton `call`,
and nothing is saved by yielding to it. `BlockParamRecv` answers a
placeholder (`true`) under the same condition and `BlockArg`'s answer
otherwise, so the receiver of the call is evaluated before the arguments as
written, and a Proc is made exactly when the call is the one that runs.

*`Proc#call` is the builtin* is `Store::proc_call_redefined`, a flag that
only ever goes up: `ClassInfoTable::check_proc_call` looks at every method
defined in or removed from `Proc` or a module in its ancestry, every
`include` / `prepend`, and every refinement of `Proc` (a refinement is not
resolved per call site here: one that exists anywhere turns the yield off
everywhere). Compiled code tests the byte inline.

The JIT folds what it knows: `BlockParamYields` is `false` in a method
specialized for "no block", and a slot the state holds a literal for answers
from the literal. A `block_param_recv` whose slow path would have to make
the Proc deopts instead (`runtime::block_param_recv_ready`): compiled code
never moves its own caller's frame.

Not counted in `ISeqInfo::has_block_arg`: neither instruction reads the
handler as a value, so a method using only these can still be specialized
for its block.

Nor do they keep a small method from running without a frame of its own
(`compile/frameless_call.rs`, "A `&block` parameter"). A method that only
tests or calls its parameter and never assigns it — itself or from a block
in it — is inlined at a call site that passes a literal block or none, and
there the call site answers all three at compile time: `if blk` is a
constant, and `blk.call(x)` is the `yield` alone, behind one inline test
that `Proc#call` is still the builtin (`AsmInst::GuardProcCall`, whose exit
recompiles the unit once the mark is up). A method that assigns the
parameter keeps its frame and reads the slot as above.

Measured (instructions per call, release, JIT warm): `def f(x, &b) =
b.call(x)` with a block literal 1,141 → 108 with the instructions above and
→ 35 frameless (`def f(x) = yield(x)` is 32); `def f(x, &b) = yield(x)`
77 → 33; `b ? yield(x) : 0` 93 → 34; the caller's loop after
`(1..3).map { }` 213 → 17.

## Cost

Nothing changes for a method that only `yield`s. A method that names its
block pays one store at entry and one test-for-zero per reference; repeated
value reads got cheaper (one `Proc` per frame instead of one per read).

## In the JIT

The abstract state cannot hold 0 as a constant (`Value` is non-zero), and
reusing the `LinkMode::None` of a not-given optional argument would drag the
parameter into every join / bridge / write-back rule written for arguments.
So `SlotState::new_method` starts the slot as plain `S`: the memory slot is
the authority, and `BlockArgProxy` / `BlockArg` always test it at run time
(`Codegen::block_arg_proxy`, both backends), except that a literal the state
knows was assigned on the path folds to it. The "no block given" nil folding
of a forwarded block is kept only for an anonymous `&` / `...` (no slot, so
nothing can be assigned), which is the case it was written for.
