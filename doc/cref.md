# CREF — Class Reference / Constant Reference

CREF is the runtime data structure that records the *lexical* environment
needed by Ruby semantics that aren't local-variable lookup:

| Operation | Reads from CREF |
|---|---|
| `module Foo; end` / `class Foo; end` | parent for the new module/class |
| `def foo; end` | default definee (`cref->klass`) |
| `Foo` (unqualified constant) | lexical scopes to walk in order |
| `Foo = 1` (unqualified assignment) | enclosing class for the new constant |
| `public` / `private` / `protected` / `module_function` | flags toggled on the innermost CREF |
| `Module.nesting` | walk of the lexical chain |
| `using Foo` | refinement set (monoruby keeps it on the iseq, `doc/refinements.md`) |

This document describes how CRuby implements CREF and how monoruby's
implementation differs. Read it together with
`monoruby/src/executor/class_context.rs` (`ScopeWord`,
`Executor::def_scope`, …) and CRuby's `vm.c` / `vm_insnhelper.c` /
`eval_intern.h` (`rb_cref_t`, `vm_cref_push`, …).

---

## CRuby

### Layout

`rb_cref_t` is a heap-allocated `imemo` object (`method.h`):

```c
typedef struct rb_cref_struct {
    VALUE flags;                 // imemo header + CREF flags
    VALUE refinements;           // Hash[refined_class] => refinement_module
    VALUE klass_or_self;         // T_CLASS / T_MODULE / T_OBJECT (singleton)
    struct rb_cref_struct *next; // outer CREF
    const rb_scope_visibility_t scope_visi;  // method_visi (3 bits) + module_func (1 bit)
} rb_cref_t;
```

Three single-bit flags live in `flags`
(`eval_intern.h`):

| Flag | Set by | Means |
|---|---|---|
| `CREF_FL_PUSHED_BY_EVAL` | `class_eval { … }`, `class_exec`, `instance_eval { … }`, `instance_exec`, `Kernel#eval` (no binding) | "this CREF is a runtime override, not a real lexical scope" |
| `CREF_FL_SINGLETON` | `instance_eval` family | "klass_or_self is the *receiver*; promote to its singleton when needed for `def`" |
| `CREF_FL_OMOD_SHARED` | refinement set sharing | refinements hash is borrowed from outer cref |

### Storage

A CREF is linked-list-shaped (`next`) and **owned by the frame's local
environment**. The environment pointer (`ep`) holds the CREF as one of
its slots; `vm_get_cref(ep)` returns it. Each call frame can have its
own CREF chain — there is no VM-wide stack.

### Lifecycle

1. **Toplevel**: `vm_cref_new_toplevel` builds the initial CREF
   `(rb_cObject, METHOD_VISI_PRIVATE, FALSE, NULL, FALSE, FALSE)`. If
   `Kernel#load(path, true)` was used, an additional CREF for the
   wrapper module is pushed on top.

2. **`class Foo … end` / `module Foo … end` / `class << obj … end`**:
   the `defineclass` instruction (`insns.def:802`) pushes a *new* cref
   with `pushed_by_eval = FALSE`, `klass_or_self = Foo`, and chains it
   to the previous CREF. Singleton class form sets `singleton = TRUE`.

3. **`def foo; end`**: reads the current CREF
   (`vm_get_cbase(ep) → CREF_CLASS_FOR_DEFINITION`). The new method
   lands on `cref->klass` (or its singleton if `CREF_FL_SINGLETON`).
   The method's iseq captures the same CREF chain in its environment
   so unqualified constants and `super` resolve relative to where the
   method was *defined*, not where it was *called*.

4. **`module_eval { … }` / `class_eval { … }` / `module_exec` /
   `class_exec`**: `yield_under(self, FALSE, …)` pushes a new CREF
   with `pushed_by_eval = TRUE`, `klass_or_self = self`,
   `singleton = FALSE`. The flag means: `def` inside the block lands
   on `self`, but constant lookup / `module Foo; end` skips this CREF
   (it's not a lexical scope).

5. **`instance_eval { … }` / `instance_exec`**:
   `yield_under(self, TRUE, …)` — same as above but with
   `singleton = TRUE`, so `def` lands on the singleton class of the
   receiver.

6. **`module_eval(string)` / `class_eval(string)`**: `eval_under` —
   `vm_cref_push(self, NULL, FALSE /* pushed_by_eval */, singleton)`.
   Note that the string form sets `pushed_by_eval = FALSE` because the
   parsed string-eval iseq runs in this CREF's lexical scope (whereas
   the block form has its own captured CREF and only needs the
   runtime override).

7. **`Kernel#eval(string)`** (no binding):
   ```c
   /* vm_eval.c:2009 */
   if (!cref && block.as.captured.code.val) {
       rb_cref_t *orig_cref = vm_get_cref(vm_block_ep(&block));
       cref = vm_cref_dup(orig_cref);
   }
   ```
   The caller's CREF is **duplicated** (`vm_cref_dup`) before the eval
   body runs. Setting `module_function` / `private` / `…` inside the
   eval mutates the duplicate's `scope_visi`; the outer CREF is
   untouched.

8. **`Kernel#eval(string, binding)`**: `binding.cref` is used directly.

### Visibility / module_function toggle

`vm_cref_set_visibility` (`vm_method.c:2244`) writes to the *innermost
non-eval* CREF's `scope_visi`:

```c
static void
vm_cref_set_visibility(rb_method_visibility_t method_visi, int module_func)
{
    rb_scope_visibility_t *scope_visi = (rb_scope_visibility_t *)&rb_vm_cref()->scope_visi;
    scope_visi->method_visi = method_visi;
    scope_visi->module_func = module_func;
}
```

`module_function` (no args) sets `(METHOD_VISI_PRIVATE, TRUE)`;
`public`/`private`/`protected` set their visibility *and* clear
`module_func` to `FALSE`. This is why `module_function; def t1; end;
public; def t2; end` produces a regular `t2` — `public` is a state
machine reset, not just a visibility change.

### Constant lookup

`vm_get_ev_const` (`vm_insnhelper.c:1100`) walks the CREF chain, but
**skips eval-pushed entries** when computing the lexical chain:

```c
while (root_cref && CREF_PUSHED_BY_EVAL(root_cref)) {
    root_cref = CREF_NEXT(root_cref);
}
```

This is what makes `module Foo; end` / `X = 1` inside `class_exec`
fall back to the *block's captured* CREF, not the runtime receiver.

### Refinements

Each CREF carries its own `refinements` hash (lazily shared with
parent CREFs via `CREF_FL_OMOD_SHARED`). `using Foo` populates the
*current* CREF's hash; the lookup walks the chain.

monoruby keeps refinements apart from the rest of the cref: the activated set is an interned id in a cell of the body's own iseq
(`ISeqInfo::refinements`), seeded from the enclosing scope and updated by
`using`. See `doc/refinements.md` §6.3 and §7.

---

## monoruby

There is no cref object. What CRuby keeps in one is split by what it
depends on:

| Part of the cref | Where monoruby has it |
|---|---|
| constant scopes (`Module.nesting`, `Foo`, `X = 1`) | the iseq: `ISeqInfo::lexical_context` |
| refinements | the iseq: `ISeqInfo::refinements` |
| default definee, default visibility, `module_function` | the **frame**: found by `Executor::def_scope` |

### The definition scope of a frame

`Executor::def_scope(lfp)` (`executor/class_context.rs`) answers with the
definee, the default visibility, the `module_function` flag, and the frame
whose toggles these are. It walks from the frame outward through the frames
it is *written* in (`Lfp::outer`), never through its callers. So a proc
defines where it was made, whoever calls it and when, as CRuby's does by
capturing the environment that has the cref (#2688).

Most of the answer is in the frames themselves:

| Frame | Definee | Default visibility |
|---|---|---|
| block | that of its `outer` | that of its `outer` |
| block of `class_eval`, `class_exec`, `Class.new`, `refine`, …; body of `class_eval "…"` | its `self` | public |
| block of `instance_eval`, `instance_exec`; body of `instance_eval "…"` | the singleton class of its `self`, made when something is defined | public |
| body of `eval "…"` without a Binding | that of its `outer` | starts as that of its `outer` (in a method: as that of the scope the method's `def` ran in, below), its own from there on |
| body of `eval "…", binding` | that of its `outer`, the Binding's frame | the same, shared |
| class body | its `self` | public |
| method | the definee its own `def` had (below) | public, no toggle |
| toplevel | Object, or the module of `load(path, true)` | private |

A `define_method`'d body is a block here: a `def` in it goes where the
block was written, not to the class the method is on.

A method body has no toggle, and a `def` written in it is public. But in
CRuby the method runs under the cref its `def` ran under — the very one,
shared with the class body or toplevel — and two things read its default
visibility: an `eval` without a Binding called in the method, whose copy
of the cref starts with it, and the Binding of a `Method#to_proc` proc,
which is handed that cref. So

```ruby
def top = eval("def x = 1")          # at the toplevel: x is private
class C
  def a = eval("def y = 1")
  private                            # y is private: what the body said last
end
```

The frame of that body is usually gone when the method runs, so the last
word of a body's run is also kept on its iseq (`ISeqInfo::standing_toggle`,
written by every bare `private` / `public` / `module_function`, forgotten
when the body runs again), and `Executor::standing_default` answers from
it: before any toggle, private for a toplevel and public otherwise. A
method defined by a method has the home of the outer one
(`DefScope::home_func`), as CRuby's nested `def` shares the cref (#3321).

### `ScopeWord`

What the code of a frame does not tell is how the frame was entered, and
which of `private` / `module_function` ran in it. That is the `ScopeWord`:
the kind (`SelfClass`, `SelfSingleton`, `Inherit`), the visibility and the
`module_function` flag, encoded as a Fixnum in the frame's `LFP_SVAR` slot.

- The class is not in it: in every frame entered by the eval family it is
  the frame's `self`. Being a Fixnum, the word needs no GC marking and no
  write barrier.
- It is written by the block invoker for a given `self`
  (`block_with_self`), the one way into a block for the eval family:
  `Executor::invoke_block_with_self` takes it as an argument and hands it
  to the invoker in `Executor::block_scope`. Every other frame starts with
  the slot at zero, "no word".
- A `private` in a frame without a word (a class body, a toplevel) writes
  one of kind `Inherit`.
- The slot's other use is the `$~` / `$_` container Array of a frame that
  is its own svar scope (`doc/stack_frame.md`). A frame with both keeps the
  word as the container's third element. `Lfp::scope_word` and
  `Lfp::set_scope_word` read and write either form.
- It is copied with the frame when a closure captures it, so a toggle made
  after the block returned (`q = -> { private }`) still acts on the scope,
  and everything that shares the scope sees it.

### Methods

The frame of a method has no `outer`. Where a `def` in its body goes is
known when the method is defined, and so is the body whose default visibility
a bare `private` in it sets: `ISeqInfo::cref`, a `MethodCref` of the two. One
`def` may run for several classes:

```ruby
a, b = 2.times.map { Class.new { def outer; def inner; end; end } }
a.new.outer   # defines a#inner
```

The iseq is shared, so from the second scope on it keeps one `MethodCref` per
class that owns the method (`ISeqInfo::cref_of`), and `method_cref`
takes the one of the class that the receiver has the method from. The owner of
`def self.foo` and `def obj.foo` is the singleton class. With one scope, the
usual case, there is nothing to choose.

`Module#dup` and the singleton class of a `clone` get the methods with the
definee rewritten to the copy, where it was the original
(`Store::copy_method_crefs`; CRuby's `rewrite_cref`).

The constants and class variables of a method are looked up from
`ISeqInfo::lexical_context`, which belongs to the iseq and not to the method
entry. So a method of a copied class or module whose nesting has the original
gets an iseq of its own, with the copy in its place
(`Store::copy_method_bodies`). It is compiled on its first call, from the
source parsed again (`doc/lazy_compile.md` §8). As in CRuby, `def self.foo`
and the blocks of `define_method` keep the scope of the original. Methods
written in `class << self` stay shared: their innermost scope is told from the
receiver (`Executor::runtime_innermost_cref`), which also covers the singleton
class of a cloned object.

### Toggles

`set_default_visibility` implements a bare `public` / `private` /
`protected` / `module_function`: it sets both the visibility and the
`module_function` flag, as `vm_cref_set_visibility` does, in the frame that
`def_scope` names.

Called in a method, a toggle warns as in CRuby and finds no toggle in the
method's own scope. CRuby's method body shares the cref of the class body it
was written in, so

```ruby
class C
  def self.hide = private
  hide
  def foo; end    # private
end
```

works there. Here, the callers are searched for the frame of the body the
method was defined in (`MethodCref::home`), running for the same class. Another
body that defines into that class is not affected.

After the body is over its Procs and Bindings still see the toggle:

```ruby
class C
  Q = proc { def z; end }
  def self.hide = private
end
C.hide
C::Q.call    # C#z is private
```

There is no frame to write to then, so the toggle is kept on the iseq of the
body, with the class it ran for (`ISeqInfo::late_toggle`), and `def_scope`
reads it before the word of the frame. It is forgotten when the body runs
again, or when a later toggle finds the frame.

Builtins that act on their caller's scope (`private`, `attr_*`,
`define_method`, `autoload`) find the caller with `def_scope_caller`, which
passes over the methods of `builtins/*.rb` as well as the native ones:
`%w[a b].each(&method(:attr_reader))` is called by the class body.

### Constant scopes

`ISeqInfo::lexical_context` is the list of the classes a body is written
in, stamped by `enter_classdef` (`codegen/runtime.rs`) when a `class` /
`module` body is entered. It has no entry for the eval family's blocks, so
CRuby's "`while CREF_PUSHED_BY_EVAL: next`" has no counterpart:

```ruby
class A; end
A.class_exec do
  def foo; end       # → A (definee = receiver)
  module Inner; end  # → toplevel (lexical scope unchanged)
  C = 100            # → toplevel
end
```

`Executor::definition_func_id` chooses between the `lexical_context` of the
current frame's iseq and the enclosing method's (a string eval body has its
own). `lexical_context_class_id`, the parent for `module Foo; end`, takes it
from there, except directly in a class body, where it is the frame's
`self`: the iseq has the class of the body's last execution.

---

## Side-by-side summary

| Concept | CRuby | monoruby |
|---|---|---|
| Type | `rb_cref_t` heap imemo | `ScopeWord`, a Fixnum, for what the frame does not tell |
| Linkage | linked list via `next` | `Lfp::outer`, the frames themselves |
| Per-frame storage | yes — `ep[CREF_SLOT]` | yes — the `LFP_SVAR` slot |
| `class_eval` vs. a class body | `CREF_FL_PUSHED_BY_EVAL` flag | only the class body is in `lexical_context` |
| Receiver-mode (`instance_eval`) | `CREF_FL_SINGLETON` + `klass_or_self = receiver` | `ScopeKind::SelfSingleton`, the receiver being `self` |
| `def` definee | `CREF_CLASS_FOR_DEFINITION` (auto-promotes to singleton when flag set) | `def_scope(..).context.definee(..)` |
| Constant chain | walks `cref.next`, skipping `PUSHED_BY_EVAL` | the iseq's static `lexical_context` |
| Method body | the method entry's cref | `ISeqInfo::cref_of(owner)` |
| Eval cref dup | `vm_cref_dup` | a word of kind `Inherit` with the caller's toggles |
| Refinements | first-class field on `rb_cref_t` | interned set id on the iseq (`ISeqInfo::refinements`) |
| `Kernel#load(path, true)` wrap | extra cref above toplevel | the toplevel iseq's `lexical_context` is `[wrap]` |

---

## Known gaps

- A source that is not UTF-8 is not kept byte for byte
  (`SourceInfo::is_verbatim`), so its `def`s cannot be found again. A copied
  class shares those bodies, and they keep the scope of the original.
- A body has one `ISeqInfo::late_toggle`, the last. When one block ran for
  several classes (`Class.new` in a loop) and a method of each called
  `private` after its body was over, only the Procs of the last class see it.
