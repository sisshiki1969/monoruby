# Instance variable type tracking

`src/ivar_ty.rs`. The JIT types an ivar load by what has ever been stored
into that ivar slot of that class, and guards nothing at the load when
that is a single class. This page says what is recorded, where, and what
keeps a compiled load right when the record changes.

## Why

An ivar load is the one place where the JIT knew nothing about a value it
had not computed itself: every use of the value carried a class guard.
On optcarrot about 90% of the type checks executed by compiled code
guarded an ivar-loaded value, and 98% of those values were of a single
class for the whole run.

## The state

One word per (class, `IvarId`) — `IvarTy`:

| tag | meaning |
|---|---|
| `EMPTY` | nothing but (maybe) `nil` stored yet |
| `FIXNUM` | Fixnum (a Bignum goes straight to Top, so `Integer` keeps meaning "Fixnum") |
| `FLOAT` | Float (flonum or heap) |
| `BOOL` | `true` / `false` |
| `CLASS` | an object of exactly one class, its id in bits 32..63 |
| `CONST` | one value: a Fixnum, `true` or `false` whose `Value` bits fit an `i32`, kept sign-extended in bits 32..63 |
| `TOP` | anything |

plus a nil bit. A state only widens: joining a second kind gives Top.
The first non-nil write of a value that fits gives `CONST` rather than
`FIXNUM` / `BOOL`; a second, different value of the same kind widens it
to that kind (`CONST(1)` + `2` = `FIXNUM`, `CONST(true)` + `false` =
`BOOL`), and of another kind to Top. To everything that only asks for a
class (typed loads, `mono_class`), `CONST` is `Integer` or `true|false`.

The class is the object's class at the time of the store (`Value::class`),
so the instances of a singleton class have their own states.

## Where stores are observed

Every way a value gets into an ivar slot goes through one of:

- `RValue::set_ivar_by_ivarid` — the interpreter, `instance_variable_set`,
  the generic JIT store, attr writers called out of line, extensions.
  `ivar_ty::observe` decides under a shared borrow that the state does not
  change, which is what nearly every store finds.
- the JIT's inline stores (`store_ivar`, the inlined `attr_writer`):
  `AsmInst::IvarTyCheck` tests the value against the state at compile
  time and calls `jit_ivar_ty_observe` through a stub only on a mismatch.
  A store whose value the abstract state already proves conforming emits
  nothing.
- `RValue::change_class`: an object that changes class re-observes all
  its ivars under the new class.

An unset slot reads as nil but is never stored: a load that finds the
slot empty (`AsmInst::IvarUnset`) records the nil itself before it
deoptimizes, and `remove_instance_variable` (`Store::remove_ivar`), which
turns a set slot back into an unset one, records it too (see "Slots
proven set").

## Typed loads

`JitContext::ivar_ty_for_load` types a load when the state is one class
(Float excepted: unboxing tests flonum / heap either way, so the type buys
nothing). With the nil bit the load is `NilOr(class)`; without it the
load is the class itself, and an unset slot deoptimizes.

The unit records each state it relied on (`IvarTyDep`). When a store
widens a recorded state, `observe` poisons the class-version word of
every unit that recorded it, so:

- the next class-version guard in a running frame of that unit misses and
  deoptimizes, and
- salvage (`unit_holds`) refuses to restamp the word, so the unit is
  recompiled.

A poisoned unit is dead for good: states only widen, and a class that has
escaped stays escaped, so the assumption that broke never holds again.
The poison therefore takes the unit off the list of every other slot (and
class) it recorded, and salvage refuses it by address from then on
(`IvarTyTable::dead`). Each unit is poisoned at most once. Before this, a
unit stayed on its other slots' lists after a recompile had replaced it,
so every later change of one of those slots poisoned it again: 200 rounds
of "widen one of a method's 200 folded ivars, recompile" poisoned 20,100
words instead of 200 (#2536). A unit a recompile replaced for another
reason (an unprofiled site, a cold branch) stays listed until its first
poison: a frame can still be running it (#2520), and the poison is what
makes that frame leave.

That makes a typed load correct only if a class-version guard has run
since the last point a state could have changed. `Invariants::ivar_ty_guard`
tracks that: it is set by every class-version guard and cleared by a call,
a store check (whose slow path may widen), and a generic ivar store; a
typed load emits a guard when it is clear.

Two places would otherwise re-guard on every loop iteration:

- **The safepoint poll.** It is the one point in a call-free loop body
  where other Ruby code (another thread, a trap handler, a finalizer) can
  run. Instead of clearing the flag there, `execute_gc` compares
  `ivar_ty::poison_epoch` across the poll and returns
  `executor::POLL_DEOPT` when a state some unit relied on changed, so the
  polling frame leaves for the interpreter.
- **The loop head.** A loop unit starts without the guard. When the back
  edge (from the fixpoint) still has it, the guard is checked once on each
  forward entry instead (`JitContext::incoming_context`), and the loop
  head keeps it.

### Classes that escape

A typed load's class is also a proof for dispatch on the value, which an
object changing class (getting a singleton class, `IO#reopen`, Marshal's
`extend`) would break while it sits in an ivar. `note_class_escape`
marks the old class unreliable for typed loads and poisons the units that
relied on it. Only classes some state has recorded count: an object of a
class no state has ever named cannot be in an ivar whose loads are typed
by it, which keeps the startup singletons (`ENV`, `ARGV`, `main`) and
metaclass creation from disabling `Hash`, `Array` and `Object`.

## Slots that only ever held nil

A state with the nil bit and no kind (`IvarTy::is_nil_only`: `nil` was
written, nothing else ever was) says more than a type: every instance of
the class holds `nil` there, or has the slot unset, which reads as `nil`
too. A load from such a slot (`JitContext::ivar_const`, for `LoadIvar`
on self and for an inlined `attr_reader`) is the constant `nil`: no memory
access, and a branch on it (`if @monitor`) is folded away. It records the
state and re-checks the class version under the same rule as a typed
load, so the first non-nil write recompiles the unit.

A state that has seen nothing at all (`Empty` without the nil bit) is not
folded: the `nil` that `initialize` writes first would only throw the unit
away.

## Slots that only ever held one value

A `CONST` state without the nil bit (`Lee::Matrix`'s `@width = 75`,
rubykon's `@size = 19`, a flag that is always `false`) folds a load the
same way (`JitContext::ivar_const`): the destination is the constant, so
`y * @width + x` multiplies by an immediate and `if @flag` disappears.
Unlike `nil`, the constant is not what an *unset* slot reads, and an
instance can be seen before `initialize` wrote the slot (or after
`remove_instance_variable`). So the load still reads the slot and checks
it is set (`IvarUnset`: record `nil`, deoptimize) — only the value is not
kept. The fold therefore pays where the constant feeds an operation or a
branch, and is about even with a typed load where it is only passed on.
An inlined `attr_reader` on `self` uses the direct ivar load for a heap
slot: the frame's entry sizes the table, so the load can check the raw
slot for zero. On other receivers the non-nil fold is limited to inline
slots, since a heap table may be absent or too short.

A store check against a `CONST` state compares for equality. It does not
register a dependency: once the state has a second value it is a Fixnum
(or Bool) state, which the check's out-of-line half accepts without a call
(see "Stale store checks").

A `CONST` state is a bet that stays true for the run. A slot that holds
one value for a while and then another (a parser flag that is set late)
costs one recompile of each unit that folded it.

## Slots proven set

A typed load without the nil bit and a `CONST` fold both still check that
the slot is set (`IvarUnset`). Once a frame has checked a slot of `self`,
or stored to it, the slot stays set for the rest of the frame: an ivar
cannot be unset by a store, only by `remove_instance_variable`.
`Invariants::self_ivars_set` (a bit per `IvarId` below 64) keeps those
slots, and a later load of one of them (`LoadIvar` on `self`, an inlined
`attr_reader` on `self`) emits no check. The set is joined by
intersection at merges, so a check on one side of a branch proves nothing
after it.

It is kept across calls. A callee that removes the slot records `nil`
into its state, and a load that skipped the check was typed or folded on
a state without nil, so it registered a dependency on it: the removal
poisons the unit, and the class-version guard that the next typed load
re-emits after the call (`ivar_ty_guard`) deoptimizes. A removal by
another thread or a trap handler shows at the safepoint poll the same
way (`POLL_DEOPT`). A slot whose state has the nil bit needs no check in
the first place: its load reads an unset slot as `nil`.

A specialized method called on `self` from a frame of the same class
(`JitStackFrame::same_self`) has the caller's `self`, so its entry state
starts from the caller's set and its return hands back its own
(`ReturnState::same_self`, `def_rax2acc_return`): `@a` read in a method
and again in the small accessor it calls is checked once. An inlined
block (`JitStackFrame::block_self`; not a `define_method` body) starts
from its lexical parent's set, whose `self` it shares, whichever method
yields to it. Any other callee's set is about another object and is
dropped at the return; so is the set of a spliced exit, whose delivering
frame may be another one (`as_return_like`).

Instructions (cachegrind, the same binary with the proof on and off):
`getivar` −24%, optcarrot −5.3%, lee −0.8%, rubykon −0.5%, tinygql −0.3%;
the method-call hand-over is most of optcarrot's share (−1.6% without
it).

## Stale store checks

A store check compiled against a monomorphic state is still correct after
the state widens; it only takes the slow path more often. So a widening
does not recompile the units whose *stores* checked it (a recompile at a
later point can meet colder, more polymorphic call sites than the code it
replaces). Instead the slow path first reads the live state word
(`ivar_ty::state_word`, a copy of the state at a fixed address) and accepts
the value without the call if the live state already covers it:

- the state is Top;
- the value is nil and the state has the nil bit;
- the state is `FIXNUM` and the value a Fixnum, `BOOL` and the value
  `true` / `false`, `CLASS` and the value a heap object of that class, or
  `CONST` and the value that constant.

Otherwise it calls `ivar_ty::observe`, which widens the state (or finds,
under a shared borrow, that it need not). The rest — a heap Float against
a `FLOAT` state, a Symbol against a Symbol `CLASS` state — calls out every
time; none of these is the case the check is compiled for.

So no store check registers a dependency, whatever state it was compiled
against: an empty or nil-only state, or a `CONST` one, widens at the first
instance that differs and is covered from then on. Registering one used to
recompile the unit at that point, and a loop creating objects of many
classes paid for that once per class: prism's `Loader#load_nodes` inlines
the `initialize` of 150 node classes, each of whose `@node_id` is a
`CONST` after its first node, and was recompiled about 150 times while
parsing varied Ruby (#2536). Only typed and folded *loads* register
dependencies.

## Seeing the states

A build with `--features emit-asm` prints, next to each ivar load and
store in the listing, the slot's state as the compile saw it
(`ivar_ty::describe`):

```
    :00007 %3 = @x: P[IvarId(0)]  [ivar ty: Integer]
    :00008 %4 = @n: P[IvarId(1)]  [ivar ty: Array|nil]
```

A load is typed when the state names one class other than `Float`, and
the class is not marked `(escaped)`.
