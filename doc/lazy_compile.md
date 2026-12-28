# Lazy compile of method bodies

A method of monoruby's Ruby-written core (`builtins/*.rb`) is *defined*
when its `def` is compiled and *compiled* when it is first called. This
document says what such a method is between the two, what makes the body
compile, and what must not look at a method before it has.

Why: a start reads ~930 `def`s of the core and enters ~60 of them
(#2620). Lowering, compiling and giving a wrapper to the rest was half of
`monoruby -e ''`:

| `monoruby -e ''` | instructions | time | peak RSS |
|---|---|---|---|
| every body compiled at its `def` (`MONORUBY_LAZY_COMPILE=off`) | 156.8 M | 29.3 ms | 47.2 MB |
| bodies compiled on first call | 78.8 M | 16.1 ms | 36.8 MB |

(CRuby 4.0.9 on the same machine: 36.3 ms, 6.9 ms with `--disable-gems`.)
The saving is the same ~78 M instructions for any program, since it is
what the start no longer does.

## 1. A method before its first call

`BytecodeGen::def_method` (`bytecodegen.rs`) handles a `def`. When
`BytecodeGen::lazy_def` says so, it

1. lowers the **parameters only** (`parser::lower_deferred_def_params`:
   `Lowerer::lower_def_params`, the parameters over an empty body);
2. registers the method from them: `Store::new_lazy_method` makes the
   `FuncInfo` and the `ISeqInfo` exactly as for any method, then stores
   the `def`'s prism node in `ISeqInfo::lazy` (`LazyBody`: the
   `DeferredDef` the parse left, and the source encoding);
3. emits the `MethodDef` / `SingletonMethodDef` instruction as usual.

So the method exists, is in its method table, and answers everything that
is a fact of the *header*: name, owner, visibility, arity, `parameters`,
`source_location`, the lexical flags. What it does not have:

| | header | after the compile |
|---|---|---|
| `ISeqInfo::bytecode` | `None` | the body |
| locals, temporaries | the parameters | all |
| `FuncData::pc` | `None` | the body's first instruction |
| `FuncData::codeptr` | the shared stub (§2.2) | the method's own wrapper |
| `Meta::reg_num` / `FuncData::ofs` | `self` + parameters | the body's |
| `ISeqInfo::hint` | `Normal` | `Normal` (§4) |
| `uses_block`, `lazy_forwarding_rest`, … | unset | set |

`Store::is_lazy(func_id)` is the question "is this still a header".

The header's register count covers `self` and the parameter slots because
callers reserve that much of the callee frame around the argument binder
(`FuncData::ofs`); nothing else of a frame depends on it before the method
is entered.

## 2. What compiles the body

`bytecodegen::compile_lazy(globals, func_id)` lowers the kept node in
full, compiles it into the function the header named
(`compile_iseq`, the same call an eager `def` makes), and gives the method
— and every block and method the body defines — its wrapper. It is a
no-op for a method that is compiled. Three things call it.

### 2.1 A call site's cache miss

`runtime::find_method`, which every VM and JIT call site goes through
when its inline cache misses, compiles the target before it answers.
Hence the invariant: **a call site's cache never names a header.** What
reads a cached target — the JIT's front end and its analyses, the
unused-block warning — reads a compiled method.

### 2.2 The entry stub

Everything else that calls a method — the invokers behind
`Executor::invoke_method`, `send`, `Method#call`, `super` resolved in
Rust, `define_method` with an `UnboundMethod`, a generic send of compiled
code — reads the callee's `FuncData` and jumps to `codeptr`. For a header
that is `Codegen::lazy_entry`, one stub shared by all of them
(`gen_lazy_entry` in each backend's `wrapper.rs`):

```
lazy_entry:                         ; r14: the frame the caller laid out
    call runtime::lazy_compile_entry(vm, globals, lfp)
    ; rax: &FuncData of the method, now compiled (null: error set)
    r13 <- [rax + FUNCDATA_PC]
    jmp   [rax + FUNCDATA_CODEPTR]
```

The caller has bound the arguments from the header (the parameters are
final), written the header's `Meta` into the frame and left the pc
register empty. `lazy_compile_entry` finds the method from the frame
(`lfp.func_id()`), compiles it, and gives the frame the body's register
count; the stub loads what the caller would have loaded from a compiled
method and enters it. No frame is pushed, no register of the caller's is
lost, and the method cannot tell.

After the compile the `FuncData` names the method's own wrapper, so the
stub is run once per method (or not at all, when §2.1 got there first).

### 2.3 The JIT

The front end resolves callees itself — a receiver class it has proven,
a `super`, `initialize` behind `new`, an operator's method — and looks
into what it finds: bytecode to inline, hints to fold, the entry to call.
It holds the store by shared reference, so it cannot compile a body.

Every such resolution goes through `JitContext::ready(func_id)`
(`jit_check_method`, `jit_check_super`, `resolve_basic_op`, `funcall_eq`,
the `initialize` lookup of `inline_class_new`, the `respond_to?` fold).
For a header it answers "unresolved" and notes the method. The front end
then finishes whatever it makes of an unresolved call; `jit_compile`
throws that away (`Err`, before anything is emitted or recorded), and
`Codegen::compile` — which has the `Globals` — compiles the noted bodies
(`compile_lazy_with`, since the code generator is already borrowed) and
runs the front end again. Each round compiles at least one body.
`Codegen::lazy_restarts` counts the rounds.

## 3. Which `def`s

`BytecodeGen::lazy_def`:

- the unit is one of `builtins/*.rb` (`Meta::is_internal_builtin` of the
  enclosing function) — the files loaded at start and the ones loaded on
  first reference (`lazy.rb`, `pathname_builtins.rb`, …) alike;
- `Coverage` is not counting the unit (its counters are laid out as the
  unit is compiled);
- the body is not trivial (§4).

The first condition is `Store::lazy_scope` (`LazyScope`), read from
`MONORUBY_LAZY_COMPILE` when the interpreter is made:

| value | scope |
|---|---|
| unset | `Builtins`: the above |
| `0`, `off` | `Off`: every body is compiled at its `def` |
| `all` | `All`: the methods of every file |

`Off` is also what the `perf` feature builds with (its symbol map is
written from each method's own wrapper when the method is defined).
`All` is not a mode to run programs in (next paragraph); it is there to
run the machinery under all the code there is: `MONORUBY_LAZY_COMPILE=all
cargo test` after changing any of §2. As of this writing everything
passes under it but the two tests of *when* a syntax error is reported
(`syntax_report_did_you_mean_source_names`: an invalid regexp literal in
a method body is bytecodegen's error, so it moves to the call).

Why only the core, so far. A body's compile can fail (a `break` outside a
loop, an invalid `yield`, …) or warn, and an eager `def` reports that
when the file is loaded. The core is a fixed set that compiles clean —
the crate's test `every_lazy_builtin_compiles` compiles every header,
including those of the files loaded on first reference — so for it
"when" is not observable. Extending this to the vendored standard
library or to user code needs those reports moved to the parse (or
proven absent) first.

If a body does fail to compile, the call that asked for it raises the
error and the method stays a header: `compile_lazy` puts the `ISeqInfo`
back from a copy taken before the compile, and the next call compiles —
and raises — again. From a call site, `find_method` leaves the error to
the method's entry (it can only answer "no such method") and caches
nothing.

## 4. Trivial bodies

A body that is empty or one literal / `self` / parameter gets an
`ISeqHint`, and callers use it *instead of calling*: the frameless
wrapper, `Executor::invoke_func_inner`, `respond_to?` reading
`respond_to_missing?` (which is what keeps a `respond_to?("string")` from
interning the name), the JIT's folds. A header has no hint, so such a
body is compiled at its `def`: `DeferredDef::has_trivial_body` reads the
shape off prism's node without lowering it. It may say yes to more than
the hint takes; a body it says no to is not given a hint that anything
depends on before the first call.

## 5. What looks at a body

Besides the JIT (§2.3), code that reads a method's *body* without
calling it compiles it first:

- `TracePoint#enable(target:)` (`tracepoint::target_of`): the lines and
  events of the target and of everything written inside it;
- the instruction sequence object (`builtins/iseq.rs`, `checked`): its
  locals, its events, its children.

Nothing else outside the JIT reads a callee's bytecode. New code that
does — or that reads `ISeqInfo::hint`, `uses_block`, `bb_info`, the
locals — of a method it has not entered must call `compile_lazy` first
(or go through `JitContext::ready` in the front end).
`ISeqInfo::bytecode()` of a header panics, which is how a miss shows.

## 6. Costs

- The first call of a method pays its compile (what the start used to
  pay for it), plus the stub: one call into Rust.
- A `LazyBody` keeps its file's prism tree alive (`DeferCtx`) until the
  last header of the file is compiled — in practice for the life of the
  process. The start's peak RSS still drops (table above): the bytecode
  and wrappers not made outweigh the trees kept.
- A JIT compilation that meets a header is done twice. It is rare: a
  call site is compiled after it has run, and a site that has not run is
  left to the interpreter before it is resolved.

## 7. Tests

- `bytecodegen::tests` (lib): `every_lazy_builtin_compiles`,
  `jit_starts_again_for_a_lazy_callee` (§2.3, by `lazy_restarts`),
  `a_body_that_does_not_compile_raises_at_its_call` (under
  `LazyScope::All`, through a call site, `send`, `Method#call` and a
  block), `eager_compile_switch`.
- `tests/lazy_compile.rs`: the first call through each kind of caller
  (call site, `send`, `Method` / `UnboundMethod`, `&:sym`, `super`,
  aliases, `define_method`, a fiber, a thread, a hot caller), a call that
  raises before the method is entered, reflection before and after, the
  unused-block warning, a first call in trace mode, §5, and lazy against
  `MONORUBY_LAZY_COMPILE=off`.

## 8. The methods of a copied class

`Class#dup` and `#clone` give the copy bodies of its own for the methods
that see the original in their nesting (`doc/cref.md`, "Methods"). They are
headers too, whatever file the class is from: `Store::copy_method_body` makes
one from the original's parameters, place and lexical flags, and copying a
class compiles nothing.

No parse tree is kept for them. `LazyBody::Copy` says to parse the source
again and find the `def` by its place (`CopySources`, which
`Refinement#import_methods` uses as well). `Store::copy_source` keeps the
last source parsed for this, since the first calls of the other methods of
the class are likely to follow. While `Coverage` counts the original, the
bodies are compiled at once, so that methods never called are listed.
