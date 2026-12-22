# Calling a block the JIT did not inline

What `yield` and `Proc#call` cost when the block's body is not compiled
into the caller, and how both reach the block without a trip through Rust.
The inlined cases (a specialized or frameless `yield`,
`compile/frameless_call.rs`) are not the subject here.

## Which block

`yield` calls the handler in the block slot (`LFP_BLOCK`) of the frame the
block was given to: the running frame, or for a `yield` written inside a
block, the end of its outer chain (`Lfp::yield_home`). The handler is one
of (see [`block_param.md`](block_param.md)):

| handler | what the call needs | resolved by |
|---|---|---|
| a `Proc` | its outer frame (always a heap frame) and FuncId, both fields of the object | machine code |
| a proxy, the block literal of a caller: the Fixnum `(FuncId << 16) + depth` | the literal's frame, `depth` control frames above the frame holding the handler | machine code |
| a `Symbol` (`&:sym`) | the per-symbol frame; the named method is called from the yielding frame | `runtime::get_yield_data` |
| any other object | `to_proc`, cached back into the block slot | `runtime::get_yield_data` |
| none | `LocalJumpError` | `runtime::get_yield_data` |

A proxy's frame cannot be remembered from one `yield` to the next: a Proc
or a Binding made in the literal's method moves that frame to the heap, and
the control frame's LFP slot is then the only pointer to the live copy. So
every `yield` to a proxy walks the control frames again.

## `yield_block` / `yield_proxy`

One stub per backend (`gen_yield_block`, `a64_gen_yield_block`), called by
the VM's `yield` handler and by the JIT's generic `yield`:

```text
yield_block:                      ; in: the running frame
    home = frame; while home.outer: home = home.outer
    h = home.block
    if h is a Proc:  return (h.outer, h.func_id)     ; FuncId 0 for Symbol#to_proc
    if h is a proxy: goto yield_proxy
    return 0                                         ; ask get_yield_data
yield_proxy:                      ; in: home, h
    cfp = executor.cfp; while cfp.lfp != home: cfp = cfp.prev   ; 0 at the end
    repeat depth(h) times: cfp = cfp.prev                       ; 0 at the end
    return (cfp.lfp, func_id(h))
```

This is `Executor::get_block` + `resolve_block_target` for the two
handlers that need loads only. A control-frame chain that ends before the
frame is found belongs to a fiber (the rest is the parent's) or a thread:
the stub answers 0 and the caller asks the helper, which crosses over. The
JIT's `yield` keeps the test for a Proc in the method's own frame in line
and calls `yield_proxy` directly for a proxy found there.

Per call, against the helper (`get_yield_data` 61 instructions,
`get_block_data` 34, `resolve_block_target` 34): `n.times { }` from a
method that is not compiled went from 221 to 98 instructions an iteration,
a `yield` inside a block from 468 to 218, and the interpreter's `yield`
(`--no-jit`) from 373 to 253.

## `Proc#call` as a yield

A `yield` to a Proc and `Proc#call` are the same operation, so the JIT
compiles `recv.call(..)` on a Proc with no block (`.()`, `[]`, `yield`,
`===` too) as the generic `yield` with the Proc read from the receiver's
slot instead of the block slot (`builtins::proc::proc_call_inline`,
`AsmInst::Yield { proc: Some(slot), .. }`). The block frame is built on the
caller's frame; the native method's frame, its argument Array and the
block invoker are gone, and a call with exactly the block's plain
parameters copies its arguments straight into the new frame. A lambda
checks its arity in its own entry, as it does for `yield`.

`f.call(x)` went from 314 to 106 instructions (26.8 ns to 5.8 ns; CRuby
49.2 ns, YJIT 36.9 ns). `Proc#call` never showed in a backtrace, and in
trace mode (`:c_call`) no compiled code runs, so a block Proc's call reads
the same from outside.

Two calls stay the native method:

- one that passes a block (`f.call(x) { }`, `f.call(x, &b)`): a `yield`
  has no block to hand on;
- one on a `Symbol#to_proc` Proc. It has no block body, it calls the
  named method, and `__callee__` in that method reads the Symbol off the
  `Proc#call` frame below it (`builtins/kernel.rs` `dispatched_name`). The
  class of the receiver does not tell the two kinds of Proc apart, so the
  compiled yield starts with a guard (`guard_block_proc`: a Proc whose
  FuncId is not `Symbol#to_proc`'s body) that deopts. The exit is the one
  a declining pure helper takes (`JitContext::pure_helper_miss`,
  `RecompileReason::ImpureHelper`): a site that keeps meeting such Procs
  is stamped, and its recompile leaves the call to the method.
