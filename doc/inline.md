# Inline asm functions

- A builtin that is small and called often costs more to call than to run. An *inline generator* registered with such a builtin emits its body straight into the caller's compiled code instead.
- A generator works on the JIT's abstract state: it can read what is known about the operands, fold the call to a constant, or emit code.
- Inlining is a *trial*: a generator that finds it cannot handle the call site returns `false`, and everything it did to the state and the IR is rolled back. The site then compiles as an ordinary call.

## Registering a generator

```rust
globals.define_builtin(
    ARRAY_CLASS,
    builtin_sig("<<", SHL_SIG).inline(inline_gen2!(array_shl)),
);
```

There are three kinds (`InlineFuncInfo` in `executor/inline.rs`, the types in `globals.rs`):

| type | for | fired from |
|---|---|---|
| `InlineGen` | ordinary methods, and `[]` / `[]=` | `compile_method_call`, `fire_index_inline`, `fire_binary_inline` |
| `InlineGenBinary` | numeric binary operators and comparisons | `fire_binary_inline` (no class-version guard, under the basic-op license), and `compile_method_call` for explicit sends such as `1.+(2)` |
| `InlineGenUnary` | numeric unary operators | `fire_unary_inline`, and `compile_method_call` |

## The signature of `InlineGen`

```rust
fn(
    &mut AbstractState,
    &mut AsmIr,
    &JitContext,
    &Store,
    CallSiteId,
    Option<CachedClass>,   // the receiver's class
    Option<CachedClass>,   // the first argument's class
) -> bool
```

By the time a generator runs, the call site has been resolved to its method, under a class-version guard or, for the operators fired directly, under the basic-op license (`doc/bop_redefinition.md`). A class is `None` where the site could not prove it (a dispatch arm that covers several classes, the class-set guard). A generator whose code depends on the class must then return `false`; one that only looks at the receiver's `Value` representation can ignore it.

The rollback is in `JitContext::inline_asm` (`codegen/jitgen/compile/method_call.rs`):

```rust
let state_save = state.clone();
let ir_save = ir.save();
if f(state, ir, self, &self.store, callid, recv_class, arg_class) {
    true
} else {
    *state = state_save;
    ir.restore(ir_save);
    self.clear_cond_flags();
    false
}
```

## Writing a generator

- Return `true` if inlining succeeded, otherwise `false`.
- Take the operands from the caller's slots through the call site (`&store[callid]`: `recv`, `args`, `pos_num`, `dst`).
- Check the shape of the site first. `is_simple()` means no keyword, splat or block argument.
- Prefer the typed `AsmIr` methods (`guard_frozen`, `array_len_fixnum`, `is_nil_to_bool`, …): they are lowered once for both architectures (`doc/lir.md`).
- Where machine code is needed, `AsmIr::inline()` takes a closure `|gen, store, labels, base| { .. }` that emits it. Call a `Codegen::emit_*` method there, defined for each architecture under `codegen/arch/<arch>/compile/`. `inline_keeping_ivar_base()` is the form for code that does not disturb the cached `self` ivar table.
- Around a call into Rust, save the live FP registers (`state.get_using_fpr(..)`, `ir.fpr_save` / `ir.fpr_restore`).
- Store the result with `AbstractState::def_reg2acc(ir, GP, dst)` (`def_rax2acc` for `rax`), or `def_C` when it is a constant. JIT code has no accumulator register; the names are historical. `dst` is `None` when the result is unused.

## Example: `nil?`

```rust
pub(super) fn kernel_nil(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    let CallSiteInfo { recv, dst, .. } = *callsite;
    if state.is_nil(recv) {
        if let Some(dst) = dst {
            state.def_C(dst, Immediate::bool(true));
        }
    } else if state.is_not_nil(recv) {
        if let Some(dst) = dst {
            state.def_C(dst, Immediate::bool(false));
        }
    } else if let Some(dst) = ctx.wants_cond_flags(dst) {
        state.flush_gp(ir);
        state.load(ir, recv, GP::Rdi);
        ir.cmp_imm_flags(GP::Rdi, crate::value::NIL_VALUE as i32);
        state.def_C(dst, Immediate::nil());
        ctx.set_cond_flags(dst, jitgen::CondFlags::Int(crate::ast::CmpKind::Eq));
    } else {
        state.load(ir, recv, GP::Rdi);
        ir.is_nil_to_bool(GP::Rax, GP::Rdi);
        state.def_rax2acc(ir, dst);
    }
    true
}
```

- If the site is not simple, return `false`: an ordinary call is compiled.
- If the state already knows whether the receiver is `nil`, the answer is a constant and no code is emitted.
- If only the following conditional branch reads the answer (`if x.nil?`), leave it in the condition flags.
- Otherwise compare at run time and define `dst` from `rax`.

## Array concatenation

[`array_add_gen`](../monoruby/src/builtins/array.rs) inlines a simple
`Array#+` send when both operands are exact Arrays. The normal send guards
the receiver and method definition. An argument guard miss returns to the
VM. Once the call site has also seen an argument requiring conversion,
the generator declines. The builtin performs `to_ary` before borrowing
the input slices because conversion can mutate the receiver or run GC.

Both paths use [`ArrayInner::concat_slices`](../monoruby/src/value/rvalue/array.rs).
The result owns its storage even for overlapping views or an empty suffix.
It copies the Value slots and preserves the identity of each element.
Up to `ARRAY_INLINE_CAPA` elements (currently five) fit inline. Larger
results reserve the combined length once and adopt the resulting vector.
Allocation errors reach the ordinary JIT error exit.

Run [jit_array_add.rb](../benchmark/jit_array_add.rb) in separate processes
for each profile. Use `inline` and `spill` for the five/six element boundary,
`view` for overlapping slices, `prefix` and `suffix` for one empty operand, and
`coerce` for implicit conversion.

## A conditional helper for `String#+@`

[`string_unary_gen`](../monoruby/src/builtins/string.rs) accepts a simple
zero-argument call when the receiver class is exactly `String`. The normal
method guard also covers calls in a PIC arm. A subclass or an arm that
only proves a set of classes uses the ordinary method call.

The generated code tests the header on every execution because the same
receiver can become frozen after compilation. When both `FROZEN` and
`MUTATION_CHECK` are clear, it returns the receiver directly. Otherwise
it calls the shared `string_uplus` helper. That helper duplicates frozen
and chilled strings and returns a temporarily locked mutable string
unchanged. A temporary lock shares the `MUTATION_CHECK` bit with chilled
strings, so testing that bit alone cannot decide whether to copy.

The [benchmark](../benchmark/jit_string_uplus.rb) takes one profile per
process. Use `alternating` for mutable and frozen strings at one call site
and `mixed` for a site that also sees integers.

## Interned strings in `String#-@` and `String#dedup`

Both names use the same inliner and the same receiver guard as `String#+@`.
The generated code tests `FSTR_BIT` in `ty_flags` and returns the receiver
directly if it is already interned. A frozen copy can have the same bytes
as an existing fstring while still being a different object. The frozen
bit alone therefore cannot justify returning the receiver.

For other strings, the JIT calls the builtin's `string_uminus_value`
helper. It looks up mutable strings by content and registers eligible
frozen strings, preserving the identity of frozen strings with instance
variables. Subclass calls follow normal method dispatch.

The [benchmark](../benchmark/jit_string_uminus.rb) keeps a canonical
string alive so that `frozen` measures repeated lookups of a distinct
copy. Use `fstring` and `dedup` for direct returns, `mutable` for content
lookups, `alternating` for both paths, and `mixed` for an Integer/String PIC.

## String concatenation

[`string_add_gen`](../monoruby/src/builtins/string.rs) uses the ordinary
send's receiver and method-version guards. It requires an exact String
receiver. The argument may be a String subclass because `to_str` is
unnecessary for any value with String storage. Which guard the argument
gets depends on what the site has seen. While every class known or
observed is String itself, it is the class guard: that one tells the
abstract state what it proved, so an argument that does not change in a
loop is guarded once. Once a subclass has been observed it is the object
type guard, which preserves the argument's Ruby class and is repeated on
every iteration. A subclass that first arrives at a String-only site
misses the class guard once and the site is recompiled. Ordinary sends such as `a.+(b)`
can use a statically known argument even when the polymorphic cache
has no argument information. Observed non-String arguments disable
specialization so the builtin can run `to_str` before reading the receiver.

The guarded helper cannot re-enter Ruby, so its error exit permits
frameless calls. An encoding error restores the omitted `String#+`
backtrace entry using the builtin's original function ID. That is done
in a cold function of its own, and `string_add` has the concatenation in
line, so a successful call is one frame that saves nothing for the
error's sake.

Both paths use [`RStringInner::concat`](../monoruby/src/value/rvalue/string.rs).
A nonempty suffix uses the same encoding and code range rules as `<<`.
The result buffer holds up to 32 bytes inline and otherwise allocates
space for both inputs at once. An empty suffix keeps the clone path so
a shared view can retain its root. The result is always a fresh String.
An exact-fit heap buffer can require another allocation for a subsequent
`<<`, for example when appending one byte to a 130-byte result.

Run [jit_string_add.rb](../benchmark/jit_string_add.rb) once per profile.
The `spill` case crosses the inline limit by one byte, `heap` concatenates
two long strings, and `coerce` exercises the ordinary method call.
