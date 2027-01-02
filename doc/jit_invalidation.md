# Invalidating compiled code — and repairing it instead

Compiled code bakes in answers that Ruby is allowed to change later: which
`FuncId` a call site dispatches to, what value a folded constant has, which
operator is still the builtin. monoruby guards the first two with version
words, compared against a snapshot each compilation unit carries.

A guard failure once meant one thing — throw the body away and compile it
again — and the words were *global*: any `def` anywhere failed every
class-version guard, any `X = 1` every constant one. A program that keeps
defining things (a spec suite, a Rails boot) recompiled its hot bodies over
and over even though nothing they had cached had changed. Two mechanisms
replaced that:

- **Invalidation by name** (§1). Defining a method or a constant fails the
  guards of the units that resolved *that name*, and of no others. Only a
  change no name bounds (`include` / `prepend`, `refine` / `using`) still
  moves the word every unit compares against — the class-version word;
  for constants a mix-in is bounded by the names the module holds.
- **Salvage** (§3, §4). On a guard failure, re-validate what the body
  assumed. If every assumption still holds, stamp the current version into
  the body and keep the code. Only a genuine change recompiles. On a
  ruby/spec `core` run this turned ~107,000 recompiles into ~320.

This document covers what moves the version words, how a unit records what
it assumed, and how each guard failure is repaired. For the stub and
class-guard-chain shapes the guards live in, see [`jit.md`](jit.md); for
basic-operator redefinition — the one invalidation that is *not* repaired
this way — see [`bop_redefinition.md`](bop_redefinition.md).

---

## 1. The version words, and what moves them

There are two pairs, one for methods and one for constants. In each, one
word is the VM's (its inline caches record and compare it) and the other is
the JIT's (compiled units' guards compare it against their snapshot). All
four live in `Codegen` / `JitModule` (`codegen.rs`) as plain memory words.

**Class version** — `class_version` (VM) and `jit_class_version` (JIT):

| Site | Trigger | What it invalidates in compiled code |
|---|---|---|
| `Store::insert_method` (`globals/store/class.rs`) | `def`, `define_method`, `attr_*`, `alias_method` | units that resolved that name |
| `Store::remove_method` | `remove_method`, `undef_method` | units that resolved that name |
| visibility update (same file) | `public` / `private` / `protected` on an existing entry | units that resolved that name |
| `include_or_prepend_module` (`value/rvalue/module.rs`), `Store::include_module` / `Store::prepend_module` (`globals/store/class.rs`) | `include`, `prepend` | everything |
| `import_methods` (`builtins/module.rs`), `Executor::activate_refinements` (`executor/definition.rs`) | refinement import, `using` — see [`refinements.md`](refinements.md) §6.1 | everything |

The first three go through `Store::method_table_changed(name)`
(`globals/store/jit_deps.rs`). It moves the VM's word, so every VM inline
cache is re-resolved on its next use, and leaves the JIT's word alone.
Instead it looks *name* up in the **method-name index**, `JitDeps`: each
unit's salvage record (§3) already lists the names the unit resolved, and
the index is that list turned around, from a name to the units. Those units
are **poisoned**: their snapshot word and guard immediates (§2) are set to
`VERSION_IMM_SENTINEL`, a value `jit_class_version` never holds, so their
next guard fails and goes through salvage. No other unit notices. A unit
containing a `super` site with no fixed method name is filed under every
name (`jit_wildcard_units`).

The last two rows call `Globals::class_version_inc()`, which moves both
words, because no method name bounds what they can change. (So do the
native halves of `json` and `coverage`, once, when they are loaded.)

The same index files units by class for the singleton-class assumption
(`jit_singleton_deps`): the first singleton class given to an instance
poisons just the units that relied on there being none
([`singleton_class_facts.md`](singleton_class_facts.md)).

**Constant version** — two words, both moved only by
`Globals::const_version_inc()`, plus per-name invalidation:

- `const_version` is what the VM's inline const caches
  (`ConstSiteInfo::cache`) record and compare;
- `jit_const_version` is what compiled units' const guards compare
  against their snapshot word.

| Site | Trigger | What it invalidates |
|---|---|---|
| `ClassInfoTable::set_constant` (`globals/store/class/constants.rs`) | any constant assignment, *including the first*, and the constant a `class` / `module` body creates | that name |
| `Globals::remove_constant` | `remove_const` | that name |
| `private_constant` / `public_constant` / `deprecate_constant` / `autoload` (`builtins/module.rs`) | a cached read must now raise, warn or load | that name |
| `ClassInfoTable::constants_mixed_in` (`globals/store/class.rs`), from `include_module` / `prepend_module` | `include`, `prepend`, `extend` on an object that had a singleton class — resolution may change without any assignment | each name the inserted modules hold; everything (wildcard, a bare `const_version_inc()`) when they hold more than 1,024 |

A name change goes through `ClassInfoTable::const_name_changed`, which
touches only what involves that name:

- the VM caches of the const sites whose name or prefix segment it is
  (`const_name_sites`, filled the first time a site gets a cache) are
  marked stale. Every reader of a cache goes through `Store::const_cache`,
  which answers `None` for a stale one;
- the snapshot words of the compiled units that folded a constant
  involving the name (`Codegen::register_const_names`, filed by
  `jit_compile`) are zeroed by `Codegen::invalidate_const_name`. Zero
  never equals `jit_const_version`, which starts at 1, so exactly those
  units' guards fail;
- the name's epoch (§4) moves.

Neither global word moves, so defining an unrelated constant costs no
cache or unit anything. The JIT could not do this alone: `load_constant`
folds only a VM cache that is current, so as long as every definition
moved the VM's version, a site that the VM had not re-run since was
compiled to a recompile-and-deopt.

A mix-in changes what a lookup through an ancestor chain finds only when
one of the inserted modules holds the name: the lexical part of a lookup
reads the scopes' own tables, and the ancestor part takes the first table
on the chain that has the name. What is inserted is the module and the
modules mixed into it, so their constants (autoloads included, which are
entries of the table) go through `const_name_changed` one by one, and a
mix-in that brings none — 403 of the 553 of a ruby-lsp run, 899 of
rubocop's 1,445 — invalidates nothing. Until #3375 every mix-in was a
wildcard event. That made every unit's guard fail and every VM cache
stale, and a unit with a fold on a side that seldom runs was compiled
twice for it: the salvage's deferrals (§4) did not get that site's cache
filled again, and the recompiled code met the same stale cache and left
the site as a recompile exit (`NotCached`).

The wildcard itself is left for a mix-in with more names than are worth
walking: it moves both words and the *wildcard* epoch, which makes every
unit's fast path (§4) conservative until it re-validates.

**`extend` on an object that had no singleton class moves neither.**
`Module#extend_object` (`builtins/module.rs`) makes the singleton class
and includes the module into it in one call, and nothing can have resolved
a method or a constant through a class that did not exist when the call
began (`ClassId`s are never reused, so "its id is at or above the table
length read before `get_singleton`" is exact). That include goes through
`Module::include_module_into_new_singleton`, which skips both increments.
The object leaving its old class is the business of the latch in
[`singleton_class_facts.md`](singleton_class_facts.md), exactly as for
`obj.singleton_class`, which never moved a version. An object that
already has a singleton class, and any class or module, take the ordinary
`include` path. This is what a program that decorates every object it
builds needs: Loofah `extend`s each node of the documents it scrubs, about
300 a request in shipit, and each one used to fail every unit's class
guard and const guard (87,500 class-guard salvages and 41,600 const-guard
recoveries per request).

## 2. One patchable snapshot word per compilation unit

A compilation unit is a root body plus every specialized callee inlined
into it. `jit_compile` (`codegen/jitgen.rs`) creates **one** class-version
word and — when the body folded at least one constant — **one**
const-version word for the whole unit:

```rust
let class_version_label = self.jit.const_i32(jit_class_version as _);
let const_version_label = (!const_folds.is_empty())
    .then(|| self.jit.const_i64(jit_const_version as _));
```

Every guard in the unit, children included, compares the JIT's version word
against that one snapshot. The class snapshot comes from
`jit_class_version`, not from the VM's word. Compilation is atomic at one version, so one word
is enough — and one store re-validates the entire unit. `set_class_version`
/ `set_const_version` (`codegen.rs`) are that store.

> **The snapshot's representation differs per arch.** aarch64 reads the
> word (`a64_guard_class_version` takes the unit's label). x86-64 bakes
> the snapshot into each guard as a **patchable imm32** —
> `cmpl [rip + jit_class_version], imm32`, whose last 4 bytes salvage
> re-stamps — removing the
> per-unit data load (one scattered cache line per compilation unit,
> ~1 D1 miss per call in call-dense code) from the hot path. This is
> safe *only* because every imm site is registered: `check_version`
> (`arch/x86_64/guard.rs`) is the single emitter of the compare and
> pushes its patch label into `unit_version_patch_sites`; `jit_compile`
> files the unit's list under its snapshot-word address
> (`version_imm_sites`), and `set_class_version` patches the word *and*
> every registered site. The word itself is retained as the salvage
> records' key (and as what aarch64 reads), so the record plumbing is
> unchanged.
>
> The history that makes the registration invariant load-bearing:
> aarch64 once baked the snapshot as an *unpatched* immediate, which
> silently made salvage a no-op there — the word was patched and the
> guard kept comparing against the old immediate (fixed in #1157). An
> immediate is acceptable exactly when its patch site cannot be
> forgotten; a guard shape that emits its own compare instead of going
> through `check_version` would reintroduce the bug.

The word is reachable afterwards through the unit's salvage record:

| Unit kind | Record | Keyed by |
|---|---|---|
| whole method | `ISeqJitState::entry` → `JitInfo` | `self_class` |
| loop (OSR) | `ISeqJitState::loop_info` → `LoopJitInfo` | `(self_class, LoopStart index)` |
| specialized child | its owner's record, via `SpecializedPatchEntry::owner` | — |

## 3. Class-version salvage

`JitInfo` / `LoopJitInfo` carry an `inline_cache_map: Vec<InlineCacheEntry>`
— every method call the compiler resolved at compile time, as
`(recv_class, name, refinements, func_id)`, plus the visibility the call
depended on and the class of `self` of the frame the site is in (`caller`):
a protected method is that frame's to call or not, by the class its entry
belongs to (`Store::visibility_from`; `protected :name` in a subclass moves
it without moving `func_id` or the visibility). `Store::salvage_method_unit` /
`salvage_loop_unit` (`globals/store/class.rs`) re-ask each question with
`check_method_for_name` and compare the answer:

- **all unchanged** → return the unit's version label; the caller patches
  it and the code stands.
- **any changed** → `None`; recompile.

A unit that carried a class proof across a call also records the classes
it assumed have no instance with a singleton class (`singleton_deps`);
salvage refuses once one has — see
[`singleton_class_facts.md`](singleton_class_facts.md). The unit's
assumptions about ivar types and about ancestry are checked at the same
point (`ivar_tys_hold`, `ancestry_holds`).

Two details that are easy to get wrong:

- **The refinement set is part of the question.** Re-asking the *unrefined*
  question after a `using` moved the version would confirm an answer the
  code is no longer allowed to give (`refinements.md` §3.4).
- **`super` sites are re-asked about the body they were compiled for.**
  A `super` entry (`name: None`) carries `super_of`, the method body the
  compiler resolved the `super` against (`jit_check_super`'s `mother` —
  the site's own iseq's, which for a specialized callee is not the unit's
  root), and the salvage asks `check_super(class, super_of, name)` again.
  That needs no frame because the JIT compiles only frame-independent
  `super` sites: not a `define_method` body (its `super` follows the
  called name, and the Proc may still be called as a block; code compiled
  before the block became one is thrown away by
  `Store::set_proc_method_body`) and not a body that occupies several positions in the
  ancestry (`compile/method_call.rs` deopts both). The method-name index
  files the entry under that body's name; a body that `define_method` puts
  under another name takes one more position in the ancestry, so
  `Store::insert_method` invalidates by the body's own name as well (#3229).
  `defined?(super)` is folded with the same record, whose `func_id` is `None`
  where there is no `super`. `check_super` also answers `None` for a body in
  several positions, so `Store::resolution_holds` counts them then. Before
  `super_of` the salvage needed the executing frame and failed without it,
  so every unit with a specialized `initialize` that calls `super`
  (`Class#new` inlining one) recompiled on *every* class-version move:
  shipit, whose Loofah `extend`s each node it scrubs, filled the 1 GiB code
  page that way.
  A `super` entry records no visibility (`JitContext::site_visibility`):
  a `super` reaches its method whatever the visibility, and `check_super`
  has none to answer with. A compiled `super` call used to record
  `Public`, which no re-asked answer equals, so its unit still failed
  every salvage it reached and was compiled again by each `def` of the
  method's own name anywhere, `initialize` above all (#3374).

**Specialized children salvage their owner.** A child's guard reads the
owner's word, and the owner's cache map covers the child's call sites, so
`salvage_specialized` (`codegen/compiler.rs`) validates the *owner* unit.
`SpecializedPatchEntry::owner` is cleared to `None` when a child is
recompiled individually: the fresh body reads its own fresh words, which
the owner's record no longer names, and patching the owner's word would
"heal" words that body never reads — deopting it on every call, forever.

**A superseded unit is never re-stamped.** Once a method or loop is
recompiled, its old code keeps running in every frame that was already
inside it: other threads parked under the GVL (a `ConditionVariable#wait`
in a thread pool) and suspended fibers. The old unit's assumptions are not
in any salvage record any more — the record describes the *new* unit — so
a salvage that passes says nothing about the old code. Re-stamping the old
word anyway "heals" it, and every parked frame then runs on in code that
folded, say, an ivar that has since changed (#2520: puma's thread pool
folded `@trim_requested > 0` to false and its workers never exited). So:

- `salvage_specialized` stamps a specialized child's own word only while
  that word is still the owner's current word; a child of a replaced unit
  keeps failing its guard and deopts.
- `jit_recompile_method_with_recovery` gets the address of the failing
  unit's word and resumes in place only when it is the method's current
  unit for the receiver's class; a frame in a superseded unit deopts.

The frames leave through the deopt exit, so they finish in the VM and
re-enter the current code on their next call.

## 4. Const-version salvage — two tiers

A const-version guard fails when a name the unit folded changed (its
word was zeroed, §1) or on a wildcard event. In the first case the
change may still have left the fold exact (the same value assigned
again, a definition in a scope the fold does not look at, a module with
a constant of that name mixed into an unrelated class), and in the
second it usually has. `ConstSalvageMap` (`globals/store/iseq/jit_state.rs`) records what the
unit actually folded — for each site, the `ConstCache` tuple the emitted
code relies on and the names whose redefinition could change its
resolution (the final name plus every path qualifier) — plus a snapshot of
those names' epochs at compile time.

`Store::salvage_const_unit` then escalates:

1. **Per-name epochs.** Every event in §1 bumps the epoch of the name it
   touched. If no folded name's epoch moved (and the wildcard didn't), no
   fold can have changed — patch the word, done, without a single lookup.
   (After a wildcard event every site is suspect.)
2. **Value re-check.** For a site whose name *was* touched, compare the
   fold against that site's VM inline cache. A cache already refreshed at
   the current version whose `(value, base_class, self_class)` equals the
   fold proves the assignment wrote the same value — patch and keep.
   A **differing** value recompiles.
   A **stale** cache (`Store::const_cache` answers `None`: the VM has
   not re-run the site since the name changed)
   returns `ConstSalvage::Defer`: skip the recompile, let this invocation
   deopt so the interpreter refreshes the cache, and retry on the next
   miss. Bounded by `stale_defers` (3) so a fold whose site the deopted
   execution never reaches cannot defer forever.

The recorded fold values are GC roots: `ConstSalvageMap::mark` is reached
from `ISeqInfo::mark`, so a folded `Value` stays alive as long as the code
that baked it in.

## 5. Where a guard miss goes

All misses call into Rust *before* deciding. The entry points live in
`codegen/compiler.rs`.

| Unit | x86-64 | aarch64 |
|---|---|---|
| whole method, class ver | `jit_recompile_method_with_recovery` — on a successful salvage the stub **resumes in place**, no deopt | same |
| whole method, const ver | `jit_recompile_method` → `salvage_method_const` | same |
| loop (OSR) | `jit_recompile_loop` → `salvage_loop` (class or const) | same |
| specialized | `jit_recompile_specialized` → `salvage_specialized` | same |

Except on that resume-in-place path, a successful salvage still lets the
current invocation deopt to the VM once; the healed code passes its guards
from the next call or iteration.

**Salvage must run outside the `CODEGEN` borrow.** Validation reads
`Globals::class_version()` / `const_version()`, which borrow the same
`RefCell` — so the salvage attempt sits in the `extern "C"`
entry point, before `CODEGEN.with(...)`, and the helpers in `Store` return
the `DestLabel` for the caller to patch in its own borrow context rather
than patching it themselves.

**Const guards are not counter-gated.** The generic recompile side exit
(`SideExit::RecompileDeoptimize` → `AsmInst::RecompileDeopt`, gated by
`COUNT_DEOPT_RECOMPILE`) is one-shot: once drained
it never re-arms. That is right for an expensive recompile but wrong for a
cheap salvage — the *second* version move after a successful salvage would
strand the body in the interpreter for the rest of the run. So a
const-version miss calls the salvaging entry on every failure, the same
shape the class-version guard uses. A *block*-style root is the exception
and keeps a plain deopt: the whole-method recompile entry rebuilds
whatever `lfp.func_id()` names as a method, which is the wrong frame shape
for a block body.

## 6. What is not salvaged

| Reason | Behaviour |
|---|---|
| `NotCached`, `MethodNotFound`, `IvarIdNotFound` | the compiler lacked information; recompiling with a warmed VM cache is the point |
| `BecamePolymorphic` | a monomorphic-compiled send saw a second class. Ratcheted: recompile while the PMC holds fewer than two classes, plain deopt afterwards (`RecvMissMode::Learn`) |
| basic-operator redefinition | not a version guard. Bodies that inlined the operator are *evicted* (`ISeqInfo::evict_jit_code`, `bop_deps`) — see [`bop_redefinition.md`](bop_redefinition.md) |
| front-end bail | a *whole-method* bail marks the iseq `jit_invalidated`, and it is never compiled again; a loop bail just leaves the site interpreted |

## 7. The megamorphic gate

Salvage repairs code that is still correct. The complementary question —
*should this receiver class be compiled at all?* — is answered by the
class-guard chain's **miss exit**, and it is worth stating because getting
it wrong is invisible.

A chain miss must leave the chain and run the call in the interpreter
(`jit_class_guard_fail: jmp vm_entry`). The stub samples the receiver
class only when its warm-up counter expires, so a class used for a single
call is sampled at most once, evicted from the small profile
(`profile_self_class`: cap 8, threshold 2), and never compiled for.

When that exit label was left unbound (bound only under
`#[cfg(feature = "profile")]`, so ordinary builds emitted a branch with a
zeroed rel32 — a no-op), every miss fell through into the profiler
instead, sampled the class twice back-to-back, crossed the threshold and
compiled a specialization for **every** class that ever missed. ruby/spec's
concurrent-subclasses example compiled ~15,000 `Object#should` bodies
(~300 MB) and timed the suite out. Fixed in #1158.

## 8. Measuring

Build with `--features jit-log`; `jit_stats::dump()` prints at exit:

```
version / salvage stats:
  class_version incs:                25022
  jit_class_version incs:            ...
  jit units poisoned by name:        ...
  recovery attempts (class guard):   ...
    salvaged (re-resolution ok):     ...
  recovery attempts (loop guard):    ...
  recovery attempts (spec guard):    ...
  recovery attempts (const guard):   15740
    salvaged:                        10485
    value-compared sites:            13309
    fail: cache stale:               ...
    fail: value changed:             0
  whole recompiles  class-ver:       ...
  ...
```

Read it as: *attempts* are guard failures that reached a salvage entry,
*salvaged* are the ones that kept their code, and the `recompiles` block
is what was left over. `fail: value changed` staying at 0 over a whole
spec run is the empirical case for the whole mechanism — the constant
events were real, but never changed a folded value.

ruby/spec `core` (2,144 files / 23,034 examples), x86-64. Measured in two
series, because the base moved in between — do not read across them:

**Salvage, measured against the pre-#1156 base:**

| | before salvage | class-version salvage (#1151, #1155) | + const-version salvage (#1157) |
|---|---|---|---|
| specialized recompiles (class ver) | 90,593 | 68 | 149 |
| loop recompiles (class ver) | 12,395 | 0 | 0 |
| whole recompiles (const ver) | 4,174 | 4,148 | 155 |
| JIT compile time | 22.4 s | 15.6 s | 12.8 s |
| peak code emission | 350.7 MB | 327.7 MB | 297.9 MB |

Version-guard-driven recompiles across the whole run: **107,220 → 323**.

**The megamorphic gate (§7), measured against current master:**

| | before #1158 | after #1158 |
|---|---|---|
| `Object#should` whole compiles | 14,945 | 30 |
| JIT compile time | 23.1 s | **0.44 s** |
| peak code emission | 318.4 MB | **10.6 MB** |

The gate dominates everything else: it was compiling one body per receiver
class, which is why its emission dwarfs the recompile traffic salvage
removes.

## 9. If you change this code

- A new event that can change method resolution must go through
  `Store::method_table_changed(name)` when a method name bounds it, and
  `Globals::class_version_inc()` when none does; moving only the VM's word
  leaves compiled code stale. One that can change constant resolution must bump the constant
  version **and** the right epoch (a name, or the wildcard when there is
  no single name). Prefer the names: a wildcard costs every unit a
  salvage and every VM const site a lookup, and a unit with a fold on a
  rarely-run side two compilations (#3375).
- A new compile path must register a salvage record, or its guard
  failures will recompile forever. The whole-method and loop paths do this
  in `compile_patch` / `compile_partial_by_id`.
- A new question the compiler bakes in needs a new record and a new tier —
  do not extend an existing map with a differently-shaped invariant.
- Never bind a guard's miss-exit label inside a `cfg` block (§7). The
  snapshot side of a version compare is either the unit's *word* or a
  *registered patchable immediate* (§2) — never an unregistered
  immediate, and never a compare emitted outside `check_version` on
  x86-64.
