# CLAUDE.md — monoruby

A comprehensive guide for AI assistants working on this repository.

## Project Overview

**monoruby** is a Ruby implementation written from scratch in Rust, featuring a register-based bytecode VM and a just-in-time (JIT) compiler. It is performance-focused and is comparable to ruby 3.4+YJIT on the optcarrot benchmark.

- **Parser**: Ruby source is parsed by **prism** (the official Ruby parser, consumed as the `ruby-prism` crate); monoruby converts prism's tree into its own AST (`monoruby/src/ast/`, `monoruby/src/parser/`). The old hand-written `ruruby-parse` crate has been removed.
- **Platform**: x86-64 (with AVX: the x86-64 backend emits its floating-point and xmm moves VEX-encoded, three-operand `vaddsd dst, lhs, rhs`, and `Codegen::new` exits on a CPU without AVX) **and** aarch64. The VM-tier backend (bytecode VM, invokers, native-function wrappers) and the JIT emit machine code directly via `monoasm`, with a per-`target_arch` backend under `codegen/arch/`. Both backends lower the **full** AsmInst set to machine code; aarch64 materializes large frame/field/sp offsets through scratch registers rather than bailing, so it never declines a compile (`compile_asmir` returns `()` — see `doc/arch_difference.md`). Tested on Linux/x86-64 and macOS Apple Silicon (arm64-apple-darwin).
- **Rust channel**: Nightly (`nightly-2026-09-27`, pinned in `rust-toolchain.toml`)
- **No dependency on CRuby** or any other Ruby runtime

---

## Repository Layout

```
monoruby/                   # Workspace root
├── monoruby/               # Main crate — the Ruby interpreter & JIT
│   ├── src/
│   │   ├── main.rs         # CLI entry point (monoruby binary)
│   │   ├── lib.rs          # Library root; re-exports public API
│   │   ├── parser/         # prism → monoruby-AST bridge
│   │   │   ├── mod.rs
│   │   │   ├── prism_backend.rs # Drives the `ruby-prism` crate
│   │   │   ├── prism_backend/   # pragmas (magic comments), diagnostics (parse-time
│   │   │   │                    #   warnings), lower (`Lowerer`) + lower/{node,literal,
│   │   │   │                    #   control,variable,call,pattern,def}; node_arms = the
│   │   │   │                    #   arms of `lower_node` kept out of line (its frame is
│   │   │   │                    #   on the stack once per nesting level of the source);
│   │   │   │                    #   delegator = which `def f(*a, **k, &b) = g(*a, **k, &b)`
│   │   │   │                    #   are compiled as `(...)` (doc/arg_forwarding_jit.md §3.8)
│   │   │   ├── outer_variables.rs # Which outer locals a block reads or writes, for
│   │   │   │                    #   `Ractor.new` / `Ractor.shareable_proc`, parsed again only then
│   │   │   ├── trace_lines.rs   # Where TracePoint's `:line` and `Coverage`'s lines go
│   │   │   │                    #   (prism's newline flag), parsed again only then
│   │   │   └── branch_sites.rs  # `Coverage`'s branches: the conditionals in the order
│   │   │                        #   and at the positions CRuby's compiler declares them
│   │   ├── ast/            # monoruby AST (node, lvar_collector, source_info, error,
│   │   │                   #   deferred: the prism tree kept alive + unlowered def bodies)
│   │   ├── alloc.rs        # Custom GC allocator (mark-and-sweep)
│   │   ├── alloc_trace.rs  # Where objects were allocated (`trace_object_allocations`,
│   │   │                   #   doc/gc.md §6.12)
│   │   ├── poll_flag.rs    # Safepoint poll word (GC/preempt/signal byte lanes)
│   │   ├── machine_stack.rs # How much of the machine stack is left: `check()` turns a
│   │   │                   #   native recursion (nested data, nested source) into
│   │   │                   #   SystemStackError; `with_room` runs C that cannot check
│   │   │                   #   (prism, naraku) on a mapped stack
│   │   ├── coverage.rs     # `Coverage`'s counters: bodies compiled while it is set up
│   │   │                   #   carry `Cover` instructions (doc/coverage.md)
│   │   ├── environ.rs      # Process environment: `environ` / getenv(3) read as bytes
│   │   │                   #   under one lock (ENV, spawn); ENV keeps no copy
│   │   ├── id_table.rs     # Interned identifier table (IdentId)
│   │   ├── value.rs        # Value type (tagged-union, 64-bit, NonZeroU64)
│   │   ├── value/
│   │   │   ├── numeric.rs  # Numeric helpers (Fixnum/Float/BigInt)
│   │   │   └── rvalue/     # Heap-allocated Ruby values (RValue)
│   │   ├── bytecode.rs     # Bytecode instruction index types (BcIndex)
│   │   ├── bytecodegen/    # AST → register-based bytecode compiler
│   │   │   ├── bytecodegen.rs
│   │   │   ├── inst.rs     # Bytecode instruction definitions
│   │   │   ├── expression.rs
│   │   │   ├── statement.rs
│   │   │   └── method_call/
│   │   ├── executor.rs     # Executor struct, init, GC roots, BlockHandler
│   │   ├── executor/       # Bytecode interpreter (VM): `impl Executor` by subject
│   │   │   ├── frame.rs    # Stack/control frame layout
│   │   │   ├── op/         # Operator dispatch
│   │   │   ├── inline.rs   # Inline method dispatch table
│   │   │   ├── constants.rs # Constant and class-variable lookup
│   │   │   ├── script.rs, require.rs, warning.rs, class_context.rs (def scope),
│   │   │   │   error.rs, fiber.rs, definition.rs (def / alias / class /
│   │   │   │   refinements), invoke.rs (method and block calls), block.rs
│   │   │   │   (procs, bindings, enumerators), svar.rs ($~ / $_)
│   │   │   └── format.rs
│   │   ├── codegen/        # JIT compiler + arch-neutral codegen glue
│   │   │   ├── codegen.rs  # CODEGEN singleton (per Vm); arch-neutral types
│   │   │   ├── compiler.rs # JIT compilation entry point
│   │   │   ├── jit_module.rs # Arch-neutral: handle_error, ErrorReturn, …
│   │   │   ├── arch.rs     # target_arch switch (x86_64 / aarch64)
│   │   │   ├── arch/       # Per-arch backends (VM-tier + JIT emission), mirrored
│   │   │   │   ├── x86_64/ # {codegen,jit_module,invoker,wrapper,vmgen(+vmgen/),
│   │   │   │   │           #  compile(+compile/),guard,jitgen,deoptimize}
│   │   │   │   │           #  ← JIT lowering: compile,guard; jitgen = the x86
│   │   │   │   │           #  half of codegen/jitgen.rs (write-back, side exits,
│   │   │   │   │           #  handle_error, chain-replay stub), deoptimize
│   │   │   │   └── aarch64/# {codegen,jit_module,invoker,wrapper,vmgen,compile,guard}
│   │   │   ├── runtime/    # JIT runtime helpers
│   │   │   └── jitgen/     # Bytecode → TraceIR → AsmIR (arch-neutral front-end)
│   │   │       ├── trace_ir.rs
│   │   │       ├── state/  # Abstract interpreter state
│   │   │       ├── asmir/  # AsmIR defs + arch-neutral lowering dispatch (compile_shared)
│   │   │       └── compile.rs # TraceIR → AsmIR (the per-arch AsmIR→machine-code
│   │   │                      # backend lives in arch/<arch>/compile, guard)
│   │   ├── globals/        # Global interpreter state
│   │   │   ├── globals.rs  # Globals struct (main_object, Store, …)
│   │   │   ├── store/      # Function, class, and call-site tables
│   │   │   ├── error.rs    # MonorubyErr type
│   │   │   ├── method.rs   # Method lookup helpers
│   │   │   └── require.rs  # File loading (`require`/`load`)
│   │   ├── builtins/       # Built-in Ruby class implementations
│   │   │   ├── builtins.rs # init_builtins() — registers all classes
│   │   │   ├── array.rs, string.rs, hash.rs, numeric/, …
│   │   │   └── …
│   │   └── tests.rs        # Test harness helpers
│   └── build.rs            # Build script (sets up library path file)
│
├── monoruby_attr/          # Proc-macro crate (#[monoruby_builtin], etc.)
├── host_ruby/              # Which host CRuby to pair with (one answer for the runtime
│                           #   probe, the test harness, build.rs and bin/test)
├── rubymap/                # Order-preserving hash map for Ruby Hash
├── hashbrown/              # Vendored hashbrown (local fork)
├── ruby_traits/            # Shared trait definitions
│
├── benchmark/              # Ruby benchmark scripts + YAML configs
├── bin/                    # Shell helper scripts
│   ├── test                # Full test + coverage run (used in CI)
│   ├── test-aarch64        # aarch64 test run (qemu / cross)
│   ├── setup-aarch64-cross # Set up the aarch64 cross-build toolchain
│   ├── bench               # Benchmark runner
│   ├── third-party-notices # Writes THIRD_PARTY_NOTICES.md (the distributions' notices)
│   └── irm                 # Launch REPL (cargo run --bin irm)
├── doc/                    # Architecture documentation
│   ├── README.md           # Index of every document, with kind + language
│   ├── jit.md              # JIT stub code details
│   ├── method_args.md      # Method argument handling
│   └── runtime_optimization/ # Array / Hash / String / Regexp: representation,
│                           #   VM+JIT fast paths, CRuby differences (JA)
├── Cargo.toml              # Workspace manifest
└── rust-toolchain.toml     # Pins nightly-2026-09-27
```

---

## Development Environment Setup

### 1. Installing CRuby (rbenv)

The monoruby test harness compares output against CRuby, and several of
its answers are version-specific, so the reference Ruby must **match the
vendored pin** in `monoruby/vendor/ruby-stdlib/.ruby-version` — `4.0.9`
today. (`Float#floor` / `#ceil` with a large `ndigits` are the sharp
edge: 4.0.2 and 4.0.6 genuinely disagree there.) Install it with rbenv,
or build it from the [ruby/ruby](https://github.com/ruby/ruby)
repository on GitHub.

> **Important:** Starting with Ruby 3.4, `bigdecimal` is no longer a default
> gem. The monoruby `bigdecimal_*` integration tests `require "bigdecimal"`
> against the system Ruby, so install it explicitly after installing Ruby 4:
>
> ```sh
> gem install bigdecimal
> ```
>
> Without this, every `tests/bigdecimal.rs` test will fail because the
> reference Ruby process exits with `LoadError: cannot load such file --
bigdecimal`.

> **The same applies to the gems with a C extension that `bin/test-gems`
> installs for monoruby.** That script (run by `bin/test`, not by `cargo
> test`) takes the `.gem` files of bcrypt, msgpack, strscan, strptime,
> yajl-ruby and json 2.18.0 + 3.1.0 from the host's gem cache, installs
> each through monoruby's `gem` and compares a script's output with the
> host CRuby's, so the gems must be installed *for the Ruby the runtime
> probe picks* — which, since the probe prefers the version monoruby
> conforms to, is the pinned one and not whichever other rbenv version
> happens to have them:
>
> ```sh
> gem install bcrypt msgpack strscan yajl-ruby strptime cool.io zstd-ruby markly json:2.18.0 json:3.1.0
> ```
>
> A gem whose `.gem` is not in the cache is reported as skipped by the
> script. `MONORUBY_REPROBE=1 monoruby -e ''` refreshes the cached gem
> paths after an install.

### 2. Bootstrapping a fresh sandbox container

Claude Code on the web (and comparable prebuilt sandbox images) already
carries several CRubies — `/opt/ruby-3.1.6`, `/opt/ruby-3.2.6`,
`/opt/ruby-3.3.6`, all registered with an rbenv at
`RBENV_ROOT=/opt/rbenv` — but **not** the pinned `4.0.9`, and `ruby` on
`PATH` resolves to 3.3.6. Going from that state to a verified 4.0.9 is
the procedure below; it is idempotent, so re-running it in a container
that is already set up is a no-op.

```sh
# 1. The image's ruby-build plugin is usually too old to know 4.0.9
#    (`rbenv install --list | grep '^4\.'` tells you). Update it:
#    (by URL: not every image's copy of the plugin has an `origin` remote)
rb="$(rbenv root)/plugins/ruby-build"
git -C "$rb" fetch --depth 50 --tags https://github.com/rbenv/ruby-build.git
git -C "$rb" checkout "$(git -C "$rb" tag --sort=-v:refname | head -1)"
ls "$rb/share/ruby-build/" | grep '^4\.0'              # 4.0.9 must appear

# 2. Build it. The image already carries the build deps (libssl-dev,
#    libyaml-dev, zlib1g-dev, libreadline-dev, libffi-dev, libgdbm-dev),
#    so no apt step is needed; ~6 minutes on 4 cores.
MAKE_OPTS=-j"$(nproc)" RUBY_CONFIGURE_OPTS=--disable-install-doc \
    rbenv install -s 4.0.9
rbenv global 4.0.9
rbenv rehash
```

`rbenv global` alone does **not** put 4.0.9 on `PATH`: the image wires the
baked-in 3.3.6 ahead of rbenv in two independent places, and both have to
be undone.

```sh
# 3a. Login shells: /etc/profile.d/ruby.sh prepends /opt/ruby-3.3.6/bin and
#     sorts *after* rbenv.sh, so it wins. Add a later-sorting file that
#     drops the /opt/ruby-*/bin entries and puts the shims first.
cat > /etc/profile.d/zz-rbenv-shims.sh <<'EOF'
# Put rbenv shims ahead of the baked-in /opt/ruby-*/bin entries so that
# `rbenv global` decides which ruby is on PATH.
if [ -d "${RBENV_ROOT:-/opt/rbenv}/shims" ]; then
    PATH="$(echo "$PATH" | sed -E 's#(^|:)/opt/ruby-[^:]*/bin(:|$)#\2#g; s#^:##; s#:$##')"
    export PATH="${RBENV_ROOT:-/opt/rbenv}/shims:$PATH"
fi
EOF

# 3b. Non-login, non-interactive shells — which is what an agent's or CI
#     job's individual tool calls get — never read profile.d at all. They
#     find /usr/local/bin/ruby, a symlink into /opt/ruby-3.3.6. Repoint
#     those four symlinks at the shims so `rbenv global` is the one switch.
for c in ruby gem irb bundle; do
    ln -sfn "${RBENV_ROOT:-/opt/rbenv}/shims/$c" "/usr/local/bin/$c"
done
```

Then the gems §1 asks for (`bigdecimal` is already present in a 4.0.9
built this way, but naming it is harmless and keeps the line copy-pastable):

```sh
gem install --no-document bigdecimal bcrypt msgpack strscan yajl-ruby strptime \
    cool.io zstd-ruby markly
```

Finally, verify — all three shell flavours must agree, since different
tools reach Ruby through different ones:

```sh
ruby -v                                  # ruby 4.0.9 ... +PRISM  (non-login)
bash -lc 'ruby -v; rbenv version'        # same, via the shims    (login)
bash -ic 'ruby -v'                       # same                   (interactive)
test "$(ruby -e 'print RUBY_VERSION')" = \
     "$(cat monoruby/vendor/ruby-stdlib/.ruby-version)" && echo "pin OK"
gem -v
ruby -e 'require "openssl"; require "psych"; require "zlib"; require "fiddle"'
```

A fresh container has no `~/.monoruby/` yet, so there is no stale probe
cache to invalidate — the first monoruby build/run probes and picks 4.0.9
(an exact match for `ruby_probe::COMPAT_RUBY_VERSION`). After any *later*
`gem install`, refresh it with `MONORUBY_REPROBE=1 monoruby -e ''`.

`.claude/hooks/session-start.sh` is this whole procedure as a SessionStart
hook, so a web session arrives with it already done; it adds the pinned
nightly toolchain and CI's gem list (`.github/workflows/rust.yml`) on top,
and no-ops outside a remote container (`CLAUDE_CODE_REMOTE`). Registered in
`.claude/settings.json`. Change the pin, the gem list or the image's Ruby
layout and the script has to move with them.

### 3. Verifying Ruby Version

Confirm that the `ruby` command launches the pinned CRuby:

```sh
ruby --version
# => ruby 4.0.9 (2026-10-23 ...) — must match .ruby-version
```

`build.rs` uses this `ruby` binary at build time to capture `$LOAD_PATH` and `RUBY_VERSION`. Tests will fail if `ruby` is not in `PATH`.

### 4. Setting Up and Running ruby/spec

ruby/spec (mspec) is cloned outside the monoruby repository:

```sh
# Clone into the parent directory of monoruby
cd /path/to/parent-of-monoruby
git clone --depth 1 https://github.com/ruby/spec.git spec
git clone --depth 1 https://github.com/ruby/mspec.git mspec
```

Expected directory layout:

```
parent/
├── monoruby/    # this repository
├── spec/        # ruby/spec
└── mspec/       # mspec test runner
```

#### Running core category specs

```sh
# Build and install monoruby in release mode, with the native extensions
# (psych, zlib, sqlite3, …). `cargo install --path monoruby` does this too —
# the extensions are artifact dependencies, so Cargo builds them and build.rs
# installs them; `bin/install` wraps it and translates MONORUBY_SYSTEM_LIBS.
bin/install

# Run a specific category (e.g., core/array)
cd ../spec
../mspec/bin/mspec run core/array -t monoruby

# Run a single spec file
../mspec/bin/mspec run core/array/flatten_spec.rb -t monoruby

# Show results in dotted format
../mspec/bin/mspec run core/array -t monoruby --format dotted

# Run all core categories at once (bin/spec script)
cd ../monoruby
bin/spec
```

> **Note**: Under monoruby's 1:1 thread model (kernel threads under a
> GVL), the formerly
> hang-prone specs (`core/io/copy_stream_spec.rb`, `core/io/select_spec.rb`)
> run to completion — blocking IO parks the calling thread (releasing the
> GVL) on an fd poll instead of blocking the process.

---

## Architecture Deep Dive

### Compilation Pipeline

```
Ruby source
    │
    ▼
prism (ruby-prism)    (prism syntax tree)
    │
    ▼
parser/ + ast/        (monoruby AST; a `def` body is *not* lowered here —
    │                   it is handed on as an `ast::DeferredDef`, a handle on
    │                   prism's own node, so the file's method bodies never
    ▼                   exist as monoruby AST all at once)
bytecodegen           (register-based bytecode; lowers each deferred body at
    │                   its definition, compiles it, and drops it — except a
    │                   method of `builtins/*.rb`, which is defined from its
    │                   parameters and compiled by its first call:
    │                   `doc/lazy_compile.md`)
    │
    ▼
Executor (VM)         (interpreted execution)
    │  when hot (≥60 calls / ≥300 loop iters)
    ▼
JIT: TraceIR          (type-annotated IR from inline caches)
    │
    ▼
JIT: AsmIR            (register-allocated, arch-neutral assembly IR)
    │
    ▼
codegen/arch/<arch>   (AsmIR → machine code; both arches lower the full AsmInst set)
    │
    ▼
monoasm               (dynamic assembler, external crate)
    │
    ▼
Native machine code   (x86-64 / aarch64)
```

### Value Representation (`value.rs`)

`Value` is a 64-bit non-zero integer using a **tagged-union** scheme: the lower 3 bits encode the kind of value. It is **not** NaN-boxing.

#### Dispatch on lower 3 bits

| Lower bits (`& 0b111`)             | Kind                                                             |
| ---------------------------------- | ---------------------------------------------------------------- |
| `???????1` (bit 0 = 1)             | **Fixnum** — integer stored in bits 63:1 as i63 (`value >> 1`)   |
| `??????10` (bits 1:0 = `10`)       | **Flonum** — double-precision float encoded inline (bit-rotated) |
| `??????00` (bits 2:0 = `000`)      | **Heap pointer** — raw pointer to a GC-managed `RValue`          |
| Other (bit 2 = 1, bits 1:0 ≠ `10`) | **Other immediate** — nil / true / false / Symbol                |

The method `is_packed_value()` tests `bits & 0b0111 != 0`; if true, the value is an immediate and `try_rvalue()` returns `None`. If false, the bits are a valid `*const RValue` pointer.

#### Immediate tag constants

| Constant      | Hex    | Binary      | Meaning                                  |
| ------------- | ------ | ----------- | ---------------------------------------- |
| `NIL_VALUE`   | `0x04` | `0000_0100` | `nil`                                    |
| `FALSE_VALUE` | `0x14` | `0001_0100` | `false`                                  |
| `TRUE_VALUE`  | `0x1c` | `0001_1100` | `true`                                   |
| `TAG_SYMBOL`  | `0x0c` | `0000_1100` | Symbol (IdentId packed in upper 32 bits) |

`FLOAT_ZERO` (`(0b1000 << 60) | 0b10`) is the flonum encoding of `0.0`.

Floats that cannot be represented as a flonum (exponent out of range) are heap-allocated as `RValue` objects of class `Float`.

### Global State (`globals.rs`)

`Globals` is the top-level interpreter state, holding:

- `store: Store` — function/class/call-site tables
- `global_vars` — Ruby global variables
- `invokers` — pre-generated code for method/block/fiber entry
- `load_path`, `loaded_canonicalized_files` — `require` bookkeeping
- `random: Prng` — Mersenne Twister PRNG

`Globals` derefs to `Store`, so `Store` methods are callable directly on `Globals`.

### Executor (`executor.rs`)

The `Executor` struct is the bytecode interpreter. Key fields:

- `cfp: Option<Cfp>` — current control frame pointer
- `rsp_save` — native stack save for fiber switching

Stack frame offsets (from `executor.rs`). Local-frame slots are addressed at
**negative** offsets from `lfp`, control-frame slots at positive offsets from
`cfp`:

- `LFP_OUTER` (`0`), `LFP_META` (`8`), `LFP_SVAR` (`16`), `LFP_BLOCK` (`24`),
  `LFP_SELF` (`32`), `LFP_ARG0` (`40`) — so `lfp - LFP_SELF` is `self`, which
  is also register slot `%0`, and a method's first parameter is `%1`
- `CFP_LFP` (`8`), `BP_CFP` (`8`), `RSP_CFP` (`24`), `RSP_LOCAL_FRAME` (`40`)

`LFP_SVAR` holds the frame-local `$~` / `$_` container (`0` = not yet
allocated); only a method-introducing frame owns one, blocks walk the outer
chain to the LEP. The slot also has the frame's `ScopeWord` (a Fixnum), what
is needed to tell where a `def` in it goes (`doc/cref.md`). See `doc/stack_frame.md` for the full picture.

Global registers (x86-64; the aarch64 backend uses an equivalent fixed
register assignment in `codegen/arch/aarch64/`):
| Register | aarch64 | Holds |
|----------|---------|-------|
| `rbx` | `x19` | `&mut Executor` |
| `r12` | `x20` | `&mut Globals` |
| `r13` | `x21` | Program counter |
| `r14` | `x22` | Local frame pointer (LFP) |
| `r15` | `x23` | Accumulator — **VM tier only** |

JIT-compiled code keeps no fixed accumulator: `GP_ALLOC_POOL` is empty and
`jitgen/gp_alloc.rs` allocates GP registers per basic block.
Inside JIT code `r13` (aarch64: `x24`) doubles as `SELF_IVAR_BASE`: the
buffer of `self`'s heap ivar table, cached across a straight-line run of
instructions that cannot grow it (`AsmIr::self_ivar_base`,
`keeps_self_ivar_base` in `jitgen/asmir.rs`). On x86-64 `call_funcdata`
reads `r13 - 16` as the call site's pc, so every JIT call sequence that
reaches it sets `r13` first (`yield` and class bodies get an
`AsmInst::ReleaseSelfIVarBase`).

### JIT Compiler (`codegen/`)

**Threshold values**:

- Method JIT: ≥ 60 calls (`count_start_compile()`; the integration-test harness
  sets 20 in `Globals::new_test`, the crate's unit tests use 5)
- Loop JIT: ≥ 300 iterations (`count_loop_start_compile()`; 100 under the
  harness, 15 in unit tests)

**`CODEGEN`** is a `RefCell<Codegen>` singleton held by the interpreter
instance (`vm::Vm`, see "Interpreter instance" below).

**Deoptimization** falls back to the interpreter when:

1. A type guard fails (type changed at runtime)
2. Class version mismatch (a method was defined/removed/re-scoped anywhere)
3. Const version mismatch (a constant whose name the code folded was assigned/removed/re-scoped, or a module holding a constant of that name was mixed in somewhere)
4. BOP (basic-op) redefinition

**Recompilation** reasons (`RecompileReason`, `executor.rs`): `NotCached`,
`MethodNotFound`, `IvarIdNotFound`, `ClassVersionGuardFailed`,
`BecamePolymorphic`, `ConstVersionGuardFailed`, `ColdBranch` (a branch
side the JIT left to the interpreter as cold has started to run, or a
watched rare side has turned cold; `doc/cold_branches.md`).

**Salvage** — a version-guard failure usually does *not* recompile. The
class version is global, so any `def` anywhere moves it. Constants are
invalidated by name (`ClassInfoTable::const_name_changed`: an `X = 1`
fails only the VM caches and compiled units that involve `X`; an
`include` / `prepend` does the same for each constant the module holds,
`ClassInfoTable::constants_mixed_in`). Each compilation unit records what it actually assumed (its
resolved call sites, its folded constants) and re-validates on a miss. If
every assumption still holds, the unit's patchable version word is stamped
with the current version and the code stands. Only a genuine change
recompiles — on a ruby/spec `core` run this is ~320 recompiles instead of
~107,000. See `doc/jit_invalidation.md`; BOP redefinition is *not* repaired
this way (it evicts, see `doc/bop_redefinition.md`).

### Built-in Methods (`builtins/`)

Built-in methods are Rust functions with the signature:

```rust
fn foo(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value>
```

The `#[monoruby_builtin]` proc-macro (from `monoruby_attr`) wraps them in an `extern "C"` trampoline that converts `Result<Value>` to `Option<Value>` and installs error handling.

Registration happens in `builtins/builtins.rs` → `init_builtins()`.

### Custom GC (`alloc.rs`)

- Mark-and-sweep garbage collector
- Page-based arena allocator for `RValue` objects (256 KB pages)
- `GC_THRESHOLD`, `MALLOC_THRESHOLD` control collection frequency
- `ALLOC` (a field of the interpreter instance `vm::Vm`) holds the allocator instance
- Controlled via `--no-gc` flag or `Globals::gc_enable()`

---

## Workspace Crates

Workspace members (`Cargo.toml`): `monoruby`, `monoruby_attr`, `host_ruby`, `monoruby_test_support`, `gem_tests`, `monoruby_ext_sys`, `monoruby_ext`, `ext/sqlite3`, `ext/zstd`, `ext/nokogiri`, `ext/markly`, `ext/bcrypt`, `rubymap`, `hashbrown`, `ruby_traits`, `libxml2-src`, `libsqlite3-src`.

| Crate           | Purpose                                                  |
| --------------- | -------------------------------------------------------- |
| `monoruby`      | Main interpreter + JIT (includes the prism→AST bridge)   |
| `monoruby_attr` | Proc macros: `#[monoruby_builtin]`, `#[monoruby_object]` |
| `host_ruby` | Dependency-free. `host_ruby::find(target, cwd)` ranks `ruby` on `PATH` and every versioned rbenv / rvm / asdf / mise install by distance from the vendored pin (`PINNED_RUBY_VERSION`, `include_str!` of `vendor/ruby-stdlib/.ruby-version`) and answers the **absolute executable** (`RbConfig.ruby`, never a shim); `MONORUBY_RUBY` overrides. The runtime probe (`ruby_probe`), the test harness (`monoruby_test_support::ruby_path`), `build.rs` and the shell scripts (`cargo run -q -p host_ruby`, the `host-ruby` binary) all take their Ruby from it, so they cannot disagree |
| `monoruby_ext_sys` | The C ABI handed to dynamically loaded extensions (`MrValue`, `MrContext`, the `MrApi` table; `include/monoruby_ext.h` for C). The interpreter side is `monoruby/src/ext.rs`; see `doc/native_extension_loading.md` |
| `monoruby_ext` | Safe Rust over `monoruby_ext_sys` for writing an extension in Rust (`Ctx`, `Value`, the `method!` / `native!` macros) |
| `monoruby_capi/` (C, not a crate) | The CRuby-compatible C API on top of `monoruby_ext_sys`: `include/ruby.h` and friends, and `src/capi.c` (the `rb_*` functions) plus `src/st.c` (CRuby's own public-domain st.c behind a CRuby-identical `ruby/st.h`), which every such extension links statically. A C extension written for CRuby is rebuilt against these headers (API- not ABI-compatible) and loaded by a plain `require` from `$LOAD_PATH`; inside the extension a `VALUE` has CRuby's bit layout (`Qfalse == 0`, `Qnil == 4`, `Qtrue == 0x14`, Symbols `id << 8 | 0x0c`), and capi.c converts to and from monoruby's `Value` at every ABI crossing (`M()` / `R()`; `RARRAY_CONST_PTR` hands out a converted per-call copy, registered C globals are marked by the layer); `build.rs` installs both into `<install root>/{include,capi}`, plus `capi/libmonoruby_capi.a` (capi.c compiled with the `cc` crate) and `bin/gem`. `RbConfig` points `rubyhdrdir` at `<root>/include` and `LIBRUBYARG` at that archive (`builtins/capi_config.rb`), so `extconf.rb` + `make` and `gem install` (`monoruby <root>/bin/gem install foo`) build an extension for monoruby; gems go to monoruby's own home `~/.monoruby/gems/<api>` (`stdlib/rubygems/defaults/operating_system.rb`), and a `require` that misses everywhere else asks `Gem.try_activate` (`Executor::activate_gem_for`). TypedData / Data objects use the core's native payloads, with the C alloc function run lazily the first time a payload is read or a C method runs on the instance (the core's allocator has no `Executor`), the instance variables it set carried over; C functions become blocks through a hidden class's `Method#to_proc`; C-backed globals (`rb_define_variable` and its relatives) are `GvarEntry::Native` entries of the core's gvar table through the ABI's `gvar_hook`; `ruby/backward/cxxanyargs.hpp` gives C++ extensions (SWIG's wrappers, gosu) the ANYARGS overloads CRuby's header of that name gives them. `ruby/re.h` is there too: the `onig_*` functions reach naraku's Onigmo-compatible layer through a sub-table of the ABI (`MrOnigApi`), `rb_reg_prepare_re` hands out a `regex_t` monoruby compiled and caches for the string's codec, and `ruby/onigmo.h` is naraku's `include/naraku_onigmo.h` (naraku's `OnigEncodingType` / `OnigRegion` layouts: the layer copies encoding records, so the size must be the library's; no capture history). The Time API (`rb_time_*`, `rb_timespec_now`) is `Time`'s own methods under the hood, `rb_keyword_given_p` reads the call site that entered the method (`runtime::entered_by`, through `send` / `Method#call`), and `rb_enc_codepoint_len` decodes every encoding monoruby walks. `tests/capi.rs` runs its C sources (`FIXTURES`: `ruby/config.h` against CRuby's, API basics, TypedData, st_table, re.h, Time / keywords / codepoints, the VALUE layout, gaps real gems hit, operator IDs / enumerators / aliases / `$~`, `rb_thread_call_without_gvl`, C-backed globals / `instance_eval` from C / an alloc function's ivars, values rooted only through other objects, reflection / recursion guards / warning categories, the String / Array / Hash / Set / Struct / numeric / ID data functions, the proc / fiber / thread / exception / IO / GC / process functions, `ruby/debug.h`: a TracePoint with a C hook and the debug inspector, `doc/tracepoint.md`, `ruby/ractor.h`: Ractor-local storage, and method identity, `rb_errinfo`, string buffers and `rb_iter_break`, `doc/c_api.md` §3.37) and one C++ source in SWIG's shape on CRuby and monoruby and compares; `tests/mkmf.rs` builds a fixture extension with `extconf.rb` + `make`, and `bin/test-gems` (a script run by `bin/test`, not a cargo test) `gem build`s and `gem install`s the fixture gem on both and installs real gems (bcrypt, msgpack, strscan, strptime, yajl-ruby, json 2.18.0 and 3.1.0) from the host's gem cache through monoruby's `gem` and compares a script on both; a monoruby-built `.so` on `$LOAD_PATH` wins over the stand-in in `gem/` / `stdlib/` for the same feature (the gem's own `.rb` next to it first, when there is one), the Ruby files of an activated gem whose extensions monoruby built win over the stand-in tree too (json 3.x's `json.rb` over the vendored 2.18.0 one), and a host CRuby's `.so` on `$LOAD_PATH` is skipped, told apart by its symbol table (`ext/dynsym.rs`) rather than by a `dlopen`, which would keep a `libruby`-linked one and its dependencies in the process; when such a `.so` belongs to an installed gem whose extensions are all `extconf.rb` ones (a host `bundle install`, as ruby-bench's harness runs), `require` rebuilds the gem's sources against the layer once, into `~/.monoruby/gems/<api>/host_extensions/<platform>/<gem>-<version>/`, and loads that (`stdlib/monoruby_hooks/host_extension.rb`, doc/c_api.md §3.24). See `doc/c_api.md` |
| `ext/sqlite3` | The sqlite3 gem's native half as a dynamically loaded extension (`libsqlite3_native.so`, crate `sqlite3_native`) over `libsqlite3-src` — the first stand-in moved out of the core |
| | Each of `ext/sqlite3` and `ext/zstd`, and `zlib.so` (CRuby's `ext/zlib`, below), builds its C library from the vendored source by default (`bundled`) and links the platform's shared one with `system`. Because the two crates are artifact dependencies of `monoruby`, that choice is made through `monoruby`'s own `bundled-<ext>` / `system-<ext>` features, which forward to them (for zlib, to `monoruby`'s own `libz-sys` dependency, whose `DEP_Z_ROOT` `build.rs` links `zlib.so` against); `bin/install` takes `MONORUBY_SYSTEM_LIBS="zlib zstd"` (or `all`) and spells out the whole set against `--no-default-features`. `bundled-zlib` also picks the zlib that nokogiri's libxml2 reads gzip files with (`ext/nokogiri`'s own `bundled-zlib`). `ext/psych` has no C library to replace and `ext/nokogiri` needs its patched libxml2, so neither offers it — see `doc/native_extension_loading.md` §6.3 |
| `ext/zstd` | The zstd-ruby gem's native half (`libzstd_native.so`, crate `zstd_native`) over the bundled libzstd (`zstd-sys`) |
| `ext/nokogiri` | Nokogiri's native half (`libnokogiri_native.so`, crate `nokogiri_native`): what the gem's nokogiri.so provides, over `libxml2-src` — the last stand-in moved out of the core, and the one with the most involved object lifetimes (see `doc/nokogiri.md`) |
| `ext/markly` | The markly gem's native half (`libmarkly_native.so`, crate `markly_native`) over `comrak`, required by `gem/markly/markly.rb` |
| `ext/bcrypt` | The bcrypt gem's native half (`libbcrypt_native.so`, crate `bcrypt_native`) over the `bcrypt` crate, required by `gem/bcrypt_ext.rb` |
| `monoruby_capi/ext/` | Standard-library C extensions taken from CRuby unmodified and built against the layer by `build.rs` (`build_capi_extensions`, objects via the `cc` crate, then linked `-shared` with the layer's archives) into `<install root>/ext/<name>.so` (`.bundle` on macOS: CRuby's `DLEXT`, so `$LOADED_FEATURES` reads as there; the Rust extensions stay `lib<name>.dylib`), where `require` finds them like the Rust extensions. Today `date/` (CRuby 4.0.9's `ext/date`, the date gem 3.5.1): `require "date"` (`stdlib/date.rb` is CRuby's `ext/date/lib/date.rb`, which requires `date_core`), and with it `time`, `psych`/YAML and rubygems' `gem build`; and `stringio/`, `zlib/` (CRuby 4.0.9's, unmodified), loaded by the stub-tree `stdlib/{stringio,zlib}.rb` (`require "stringio.so"` etc., so they win over a host gem without booting rubygems). `strscan` was built the same way for a while and went back to the Ruby implementation (`stdlib/strscan.rb` over the `String#__strscan_match` primitive): tokenizers call it millions of times, and the per-call C-API crossing (~470 Ir) made ruby-json / tinygql / graphql 2× slower than JIT-inlined Ruby. `bigdecimal/` is the bigdecimal gem 4.0.1's `ext/bigdecimal` (the version CRuby 4.0.9 bundles), loaded by the gem's own `lib/` vendored as `gem/bigdecimal.rb` + `gem/bigdecimal/`. `socket/` is CRuby 4.0.9's `ext/socket` (with stand-ins for the internal headers it includes and an `extconf.h` per OS), loaded by `stdlib/socket.rb`, CRuby's own `ext/socket/lib/socket.rb`; the layer hands it a `struct rb_io` per Ruby call, synced with the IO object through the ABI's `io_state` / `io_update` (`GetOpenFile`, `MakeOpenFile` then `fptr->fd = fd`, `fptr->mode` bits), and `IO.new` on a subclass with its own `initialize` runs allocate + initialize (`builtins/io.rb`). `openssl/` is CRuby 4.0.9's `ext/openssl`, linked against the system OpenSSL (`openssl_link`; skipped with a warning when none is found), loaded by `stdlib/openssl.rb`, CRuby's `ext/openssl/lib/openssl.rb`. `psych/` is the psych gem 5.3.1's `ext/psych` (the version CRuby 4.0.9 bundles) with libyaml 0.2.5's C sources compiled in (`psych/yaml/`), loaded by the gem's own `lib/psych.rb` vendored as `gem/psych.rb` + `gem/psych/`; it replaced `ext/psych`, a Rust extension over libyaml-safer (a Rust port of libyaml), in 2026-12. `etc/` is CRuby 4.0.9's `ext/etc` (`etc.c` unmodified, the `constdefs.h` its `mkconstants.rb` generates, an `extconf.h` for Linux / macOS); it has no stub-tree loader, so `require "etc"` resolves straight to `ext/etc.so` and `$LOAD_PATH.resolve_feature_path("etc")` is `:so` as on CRuby. `cgi/escape/` is CRuby 4.0.9's `ext/cgi/escape` (`escape.c` unmodified), installed as `ext/cgi/escape.so`, which the vendored `cgi/escape.rb` requires. `digest/` is CRuby 4.0.9's `ext/digest` (the digest gem 3.2.1; the bundled C MD5 / SHA1 / RMD160 on every target, SHA-2 over libcrypto's `SHA256_*` / `SHA512_*` when `build.rs` finds an OpenSSL, through the digest gem's pre-3.1 `sha2ossl.h`, else the bundled C) installed as CRuby lays it out, `ext/digest.so` plus `ext/digest/{md5,sha1,sha2,rmd160,bubblebabble}.so` (`require` answers a one-directory `.so` candidate from the extension dirs too, before the `$LOAD_PATH` walk), under CRuby's `lib/` Ruby half (`stdlib/digest.rb`, `digest/{version,loader,sha2}.rb`, `digest/sha2/loader.rb`); `digest/md5.so` wraps the class metadata `digest.so` reads, so a Data object of one C-API extension must read in another: the layer's `MrNativeOps` is a different pointer per extension and matches by its name (`ext::same_payload_kind`). `zlib.so` links the bundled libz statically (`libz-sys`'s archive; `-lz` under `system-zlib`). A process running several interpreters (the test harness) gives each its own mapping of a C-API extension — the first the file, later ones a private copy — since an extension's C statics belong to one interpreter (`ext::CAPI_INSTANCES`). See `doc/c_api.md` §3.17, §3.19, §3.21, §3.22, §3.23, §3.25, §3.29 and §3.32 |
| `rubymap`       | Order-preserving Ruby-compatible HashMap/Set             |
| `hashbrown`     | Vendored hash table (local fork)                         |
| `ruby_traits`   | Shared trait definitions                                 |
| `libxml2-src`   | Vendored libxml2 (+ nokogiri's patches) built with `cc`, and its FFI |
| `libsqlite3-src` | Vendored SQLite amalgamation built with `cc`, and its FFI (used by `ext/sqlite3`) |

External crates (fetched from git):

- `monoasm` / `monoasm_macro` — dynamic assembler (`aarch` branch; x86-64 + aarch64)
- The regexp engine is **naraku** (makenowjust/naraku, BSD-2-Clause), wrapped
  by the workspace crate `naraku_regex` over naraku's native API
  (`nk_pattern_new` / `nk_match` / `nk_match_backward`; naraku manages the
  per-call match state). naraku's C sources are the git submodule `naraku_regex/naraku`,
  **pinned to one commit** against API changes upstream (`build.rs` runs
  `git submodule update --init` when it is missing and compiles it with the
  `cc` crate; bindgen makes the bindings). The submodule is **monoruby's
  fork**, sisshiki1969/naraku: its branch `monoruby` is upstream's `main`
  plus monoruby's performance patches
  (`doc/runtime_optimization/regexp.md` §1.1 lists them), and its `main`
  follows upstream. A performance problem of the engine is fixed there, as a
  commit with its own test in naraku's suite. It is built with
  `NARAKU_XALLOCATOR` (`naraku_regex/csrc/naraku_xallocator.h`): its
  allocations stay libc's, but their bytes are counted and reported to
  `alloc::count_regexp_heap`, so compiled patterns weigh on the GC's malloc
  trigger; the compile caches hold them weakly (`CompileCache`,
  `value/rvalue/regexp.rs`), so a pattern is freed with its last Regexp.
  naraku's fixes of Onigmo bugs
  (`docs/en/spec/onigmo_bugs/`) are followed rather than CRuby's behaviour;
  error and warning texts are mapped back to CRuby's wording in
  `naraku_regex/src/messages.rs`. Its Unicode tables are 18.0 (CRuby 4.0.9:
  17.0), so `Encoding::UNICODE_VERSION` and RbConfig's `UNICODE_VERSION`
  say 18.0.0. To take in upstream's changes, merge upstream's `main` into the
  fork's branch `monoruby` (no rebase: the commits that older versions of
  monoruby pin must stay reachable) and run naraku's own tests. To move the
  pin: `git -C naraku_regex/naraku checkout <sha>`,
  commit the submodule, regenerate `monoruby_capi/include/ruby/onigmo.h` from
  `include/naraku_onigmo.h` (see its header comment), run
  `bin/third-party-notices` (it names the commit), and re-run the regexp
  tests. A clone made before the fork keeps upstream's URL for the submodule,
  where GitHub does not serve the fork's commits right after a push:
  `git submodule sync naraku_regex/naraku` once.
  On x86-64 a hot program (1,000 calls that could use it) is compiled to
  machine code with monoasm (`naraku_regex/src/jit.rs`, the instructions
  flattened by `csrc/jit_view.c`): anchored matches and forward searches
  (a long one takes its candidates from naraku's prefilter and a
  first-byte table in turns), most instructions (not subexpression calls, `\K`, `\X`,
  case-insensitive back references), single-byte and UTF-8-like
  encodings only; the code bails to naraku on bytes that are not
  well-formed UTF-8 where it reads a character, on its step budget, or on
  a full backtrack stack, and is
  turned off when more than one call in eight bails.
  `MONORUBY_REGEXP_JIT=<calls>` sets the threshold (0: off) and
  `MONORUBY_REGEXP_JIT_VERIFY` checks every result against naraku. See
  `doc/runtime_optimization/regexp.md` §1.1.
- `ruby-prism` — prism parser bindings (crates.io release; see below)
- `smallvec` — local fork with `const_generics` (pinned via git, not vendored in-tree)
- The **system OpenSSL** (libssl-dev on Linux, Homebrew's `openssl@3` on
  macOS; `OPENSSL_DIR` overrides, see `build.rs` `openssl_link`) — linked
  dynamically into `openssl.so`, CRuby 4.0.9's `ext/openssl` built on the
  C API layer (`monoruby_capi/ext/openssl/`); `stdlib/openssl.rb` +
  `stdlib/openssl/` are CRuby's `ext/openssl/lib/`. Without one the
  extension is not built and `require "openssl"` raises LoadError.
  `OpenSSL::Digest` subclasses `Digest::Class` of CRuby's own
  `ext/digest` (`monoruby_capi/ext/digest/`, below).
- libyaml 0.2.5 — the C library psych is written against, vendored
  unmodified under `monoruby_capi/ext/psych/yaml/` (MIT) and compiled
  **into `psych.so`**, the psych gem 5.3.1's own C extension built against
  the C API layer (`monoruby_capi/ext/psych/`, `doc/c_api.md` §3.32).
- `libxml2-src` (workspace crate) — libxml2 2.13.9 with nokogiri's patches,
  vendored under `libxml2-src/vendor/` and built with `cc` (hand-written
  `config.h`, generated `xmlversion.h`; no autotools / cmake), with a
  hand-written FFI plus small C glue files (`libxml2-src/glue/`) for the
  `xmlParserCtxt` field accessors, the variadic SAX message callbacks and
  the gumbo tree walk. The same crate builds nokogiri's gumbo-parser
  (`libxml2-src/vendor/gumbo-parser/`, Apache-2.0, `-std=c99`) for HTML5,
  and libxslt 1.1.43 + libexslt (`libxml2-src/vendor/libxslt/`, unmodified;
  generated `xsltconfig.h` / `exsltconfig.h`, hand-written
  `config/xslt-config.h` in a separate include root) for
  `Nokogiri::XSLT`. It is linked **into the `ext/nokogiri` extension**
  (`libnokogiri_native.so`, crate `nokogiri_native`), not the core: the
  gem's Ruby half is vendored under `gem/nokogiri/` and
  `gem/nokogiri/nokogiri.rb` stands in for nokogiri.so by requiring the
  extension. Objects wrapping libxml2 pointers are native objects
  (`MR_CLASS_NATIVE` classes, payloads declared with `native!` and their
  own `mark` / `Drop`); each `xmlNode` maps to at most one Ruby object,
  remembered in the node's `_private` and kept alive by its document's
  node cache. libxml2's callbacks (SAX, XPath handlers, XSLT extension
  functions, IO) reach Ruby through the `Ctx` of the native method that
  is running; an exception they raise is stashed (`error_take`) and
  re-raised once the library call returns. See `doc/nokogiri.md`.
- `libz-sys` — zlib built from its bundled C source (`bundled-zlib`, the
  default). `monoruby` depends on it only so that `build.rs` sees its
  `DEP_Z_ROOT` and links `libz.a` statically **into `zlib.so`**, CRuby
  4.0.9's own `ext/zlib/zlib.c` built against the C API layer
  (`monoruby_capi/ext/zlib/`); `stdlib/zlib.rb` just requires it, so the
  whole of `Zlib` — streams, gzip framing, `GzipReader` / `GzipWriter` —
  is CRuby's C. rubygems needs `zlib` for `.gem` files, so an installed
  monoruby needs this extension: `build.rs` puts it (with the others) in
  the install root's `ext/`.
- `zstd-safe` / `zstd-sys` — libzstd 1.5.7 built from source and linked
  statically **into the `ext/zstd` extension** (`libzstd_native.so`, required
  by `gem/zstd-ruby/zstdruby.rb`), behind the zstd-ruby gem: `String.__zstd_*`
  (raw `zstd_sys` calls in the gem extension's own order) hold the contexts
  and dictionaries in handle tables, and `zstdruby.rb` is the gem's C
  extension in Ruby on top (`Zstd.compress` / `decompress`, `CDict` / `DDict`,
  `StreamingCompress` / `StreamingDecompress`, skippable frames). Output is
  byte-identical to the gem's zstdruby.so.
- `libsqlite3-src` (workspace crate) — the SQLite amalgamation (3.48.0,
  public domain) under `libsqlite3-src/vendor/`, built with `cc` and linked
  statically, with a hand-written FFI. Behind the sqlite3 gem: the gem's
  Ruby half (2.7.3) is vendored under `gem/sqlite3/` (+ `gem/sqlite3.rb`)
  as nokogiri's and psych's are, so no host sqlite3 gem is needed, and
  `gem/sqlite3/sqlite3_native.rb` stands in for sqlite3_native.so by
  requiring `sqlite3_native.so` — **a dynamically loaded extension**, the
  workspace crate `ext/sqlite3` (a `cdylib` over `monoruby_ext` and
  `libsqlite3-src`, never linking `monoruby`), whose `Init_sqlite3_native`
  builds `SQLite3::Database` / `SQLite3::Statement` as native-payload
  classes owning the `sqlite3*` / `sqlite3_stmt*`. `cargo build` at the
  workspace root builds it next to the binary; `tests/sqlite3.rs` builds
  it through `tests::ensure_extension` (into `target/ext/`, since the
  outer cargo holds the main target dir's lock). `Statement#step` steps
  and reads the whole row in one call. Opening and closing a connection
  run with the GVL released (`call_blocking`); everything
  else runs inline.
  `create_function` is a real user-defined function: SQLite calls back
  into Ruby from inside `sqlite3_step`, as nokogiri's XPath handlers do.
  A raised exception is stashed rather than unwound through the C frames
  and re-raised once the step returns. The callback finds the running
  `Executor` through a thread-local map keyed by **connection**, saved
  and restored rather than pushed and popped, so nested steps on one
  connection restore the outer context on the way out. `create_aggregate` rides the same machinery with
  `xStep` / `xFinal`: each aggregation group gets one instance of the
  gem's proxy class, held in `DbHandle::aggregates` (where `mark` finds
  it) and addressed by a slot number kept in SQLite's per-group
  `sqlite3_aggregate_context`, which is C memory the collector cannot
  see. `SQLite3::Backup` (the online-backup API; Lobsters loads its file
  database into `:memory:` with it) wraps `sqlite3_backup_*` the same
  way. `busy_handler` (what `busy_handler_timeout=`, and so Rails'
  adapter, waits on a locked database with) is a real SQLite busy
  callback on the same guard, installed around `sqlite3_prepare_v2`
  too, since reading the schema can find the database locked.
  A `collation` with a real comparator is still unsupported.
- `bcrypt` (crypt_blowfish-compatible) — the native half of the bcrypt
  gem: `String.__bcrypt_salt` / `__bcrypt_crypt` (**the `ext/bcrypt`
  extension**, `libbcrypt_native.so`) behind `gem/bcrypt_ext.rb`, which stands in for `bcrypt_ext.so` and
  forwards `BCrypt::Engine.__bc_salt` / `__bc_crypt`. Same salt in, same
  60-byte hash out as the C extension, as BINARY strings.
- `comrak` (`default-features = false`) — cmark-gfm's parser and renderers
  behind the markly gem: `gem/markly/markly.rb` stands in for `markly.so`
  with `Markly::Parser`, `Markly::Node` (a Ruby-side doubly linked tree
  the gem edits in place, with cmark's `can_contain` rules) and
  `Markly::Error`; **the `ext/markly` extension** (`libmarkly_native.so`,
  required by `markly.rb`) parses to and renders from a
  nested-Array snapshot of that tree (`String.__markly_parse` /
  `__markly_render_{html,commonmark,plaintext}`). HTML output matches
  cmark-gfm's; `to_commonmark` is comrak's own serialization style (list
  indent, fence spacing, hard-break escape), and list end source
  positions are comrak's. The plain-text renderer is a port of
  cmark-gfm's `plaintext.c`. Both gem lines load: 0.15 (Lobsters'
  Gemfile.lock) and 0.19 (`_dup`, `code_info`, `fence`, `:front_matter`
  / `FRONT_MATTER`; `INLINE_CODE_INFO` and `HTML_BLOCK_BLANK_LINES` are
  ignored).

---

## Development Workflows

### Build Script (`build.rs`)

`monoruby/build.rs` runs at **every `cargo build`** and is **host-Ruby
independent**: it does not need a `ruby` on `PATH` to produce a correct,
reproducible build. It performs two jobs:

1. **Bake the reported Ruby version** — Reads `monoruby/vendor/ruby-stdlib/.ruby-version`
   (the pin marker written by `bin/vendor-ruby-stdlib`, currently `4.0.9`)
   and exposes it as the compile-time env var `MONORUBY_RUBY_VERSION`, which
   the runtime reports as `RUBY_VERSION`. This is read from the vendored
   snapshot — **not** from a host `ruby` — so the version monoruby reports
   always matches the stdlib it actually ships, regardless of build host.
   - The host `$LOAD_PATH` and `Gem.paths.path` are **no longer** captured at
     build time. Host-installed (non-default) gem discovery is handled at run
     time by `src/ruby_probe.rs`, which invokes a host `ruby` once (if a
     suitable one is present) and caches `~/.monoruby/{library_path,gem_path}`.
   - The **only** remaining build-time host-`ruby` use is a *best-effort*
     `RUBY_PLATFORM` probe, kept solely to recover the macOS Darwin major
     version (e.g. `arm64-darwin23`) that rubygems keys built-extension dirs
     on. Absent a host ruby, the runtime falls back to a `cfg!`-derived
     platform (`globals::ruby_platform`), so the build never requires `ruby`.

2. **Install the vendored stdlib + Ruby stubs** — Recursively copies into a
   *per-version* install root `~/.monoruby/v<CARGO_PKG_VERSION>/` (e.g.
   `~/.monoruby/v0.3.0/`), whose absolute path is baked into the binary as
   `MONORUBY_INSTALL_ROOT` and read back at run time via
   `globals::install_root()`:
   - `monoruby/vendor/ruby-stdlib/` → `<root>/lib/` — the checked-in
     CRuby stdlib + default-gem snapshot (no host CRuby needed).
   - `monoruby/vendor/ruby-default-gems/` → `<root>/default_gems/` — the
     pinned CRuby's default-gem specifications (`specifications/default/`)
     and the few executables they carry (bundler's `bundle`, …), also
     written by `bin/vendor-ruby-stdlib`. `Gem.default_specifications_dir`
     (`stdlib/rubygems/defaults/operating_system.rb`) falls back to them
     when `GEM_PATH` names no host CRuby's gem directory, so the 46 default
     gems are known whatever `GEM_PATH` says, as on CRuby.
   - `monoruby/builtins/` → `<root>/builtins/` — Ruby files loaded at
     interpreter start (e.g. `startup.rb`, `enumerable.rb`, `array.rb`).
     Not all of them at start: reading these files is most of a start
     (#2620), so the classes few programs name are autoloads that
     `startup.rb` registers — `Enumerator::Lazy` (`lazy.rb`), `Ractor`,
     `Monitor` / `MonitorMixin` (`monitor.rb`), `Pathname`
     (`pathname_builtins.rb`), next to `TracePoint`. They are registered
     with `Module#__core_autoload`, not `autoload`: a program takes them
     for defined, so its own `autoload` of the name does nothing and
     `autoload?` is nil (#3257); the core asks `__core_autoload?`. A
     method that must exist before the class is named goes elsewhere
     (`Kernel#Pathname` is in `kernel.rb`), and native code that
     resolves a class by name must go through the autoload-aware
     `Executor::get_constant` (`Marshal.load` does). **`RbConfig` is an
     autoload too** (#2637): the first reference, or `require
     "rbconfig"`, loads the vendored `rbconfig.rb`, then — as a load
     hook (`Executor::run_load_hooks`), before the constant is published
     to other threads — `stdlib/monoruby_hooks/rbconfig_rebase.rb`, which
     rebases the snapshot's values onto this installation and the
     running platform and ends by loading `builtins/capi_config.rb` (the
     C API layer's keys, applied in one batch). `startup.rb` itself must
     not name `RbConfig`: the gem-prelude tail of `$LOAD_PATH` is derived
     there from the same inputs without it.
     **The methods of these files are compiled by their first call**
     (`doc/lazy_compile.md`): a `def` there registers the method from its
     parameters (`Store::new_lazy_method`, the body kept as prism's node
     in `ISeqInfo::lazy`), and the body is compiled when a call site's
     cache first resolves to it (`runtime::find_method`), when anything
     else enters it (the stub `Codegen::lazy_entry`, which is such a
     method's entry), or when the JIT resolves a call to it
     (`JitContext::ready`: the compilation is thrown away, the body
     compiled, and the JIT runs again). A start enters ~60 of ~930, which
     halves `monoruby -e ''` (157 M → 79 M instructions). Code that looks
     at a *callee* it has not called — its bytecode, `ISeqInfo::hint`,
     `uses_block` — must ask `Store::is_lazy` or come through one of
     those three; a trivial body (the ones with a hint) is compiled at
     its `def` for that reason. `MONORUBY_LAZY_COMPILE=off` compiles
     everything at the `def` and `=all` makes every file's methods lazy
     (a test mode for the machinery: `MONORUBY_LAZY_COMPILE=all cargo
     test`); the lib test `every_lazy_builtin_compiles` is what notices
     a body of the core that does not compile.
   - `monoruby/stdlib/` and `monoruby/gem/` → `<root>/lib/` **and**
     `<root>/stub/` — monoruby's own host-independent replacements for
     C-extension-backed libraries, laid down last so they win name clashes;
     the `stub/` copy is pinned ahead of `$LOAD_PATH` by the require resolver.
     `gem/prism/` ships the Ruby half of prism 2.3.0 to match the
     `ruby-prism` crate. The vendored Ruby 4.0.9 snapshot carries prism
     1.8.2. `gem/prism/prism.rb` stands in for the gem's C extension.
     `src/builtins/prism.rs` runs libprism's serializers and the
     gem's `Prism::Serialize` builds the node tree. The serialization format
     is per prism version, so bumping the crate means re-vendoring these
     files from the matching gem — all but `prism.rb` and
     `serialize_reader.rb`, which are monoruby's own: the latter is what
     `Prism::Serialize`'s autoload points at here, loading the gem's
     `prism/serialize` and then giving its loader a pure-Ruby byte reader
     in place of `::StringIO` (a C extension on monoruby, so ~680
     instructions per `getbyte` against a few JIT-compiled ones; ruby-lsp's
     indexing went from 163 ms to 117 ms). `stdlib/ripper.rb` is
     `Prism::Translation::Ripper` on top of it, and
     `stdlib/ripper/lexer_errors.rb` the syntax errors of `Ripper::Lexer`
     (`#scan` / `#errors`, in parse.y's words), which the gem omits and irb
     colours its input by. `gem/psych.rb` +
     `gem/psych/` are the psych 5.3.1 gem's `lib/` (Ruby 4.0.9's),
     unmodified: its `require 'psych.so'` loads the gem's own C extension
     built against the C API layer with libyaml 0.2.5 compiled in
     (`monoruby_capi/ext/psych/`), so `Psych.load` / `dump` and the event
     API are CRuby's byte for byte.
     `gem/json.rb` + `gem/json/` are the json 2.18.0 gem's Ruby half
     (Ruby 4.0.9's default gem, vendored as it is) plus
     `gem/json/ext/{parser,generator}.rb`, the stand-ins for its two C
     extensions: they create the classes `parser.so` / `generator.so`
     define and hand them to `String.__json_setup_parser` /
     `__json_setup_generator`, which put native methods on them —
     `src/builtins/json.rs` is a port of the gem's parser.c and
     generator.c (same grammar, options, messages and positions), and
     `src/builtins/json/fpconv.rs` its float formatter. A `State` keeps
     its fields in hidden (`/`-prefixed) instance variables, as the C
     extension keeps them in its TypedData. `gem/stackprof/stackprof.rb`
     stands in for `stackprof.so` as an inert profiler (its API loads, no
     sampling), since `gem "stackprof", platforms: :mri` is required at boot
     by Bundler on monoruby too.
     `stdlib/racc/cparse.rb` is a stand-in of another kind: it raises
     the LoadError on which the racc gem's `racc/parser.rb` falls back to
     its Ruby parser runtime, because the C one (a callback into Ruby per
     token and per reduction) is 2.3× slower here (parser gem on a
     2,463-line file: 90 ms against 38 ms). It wins even over a
     `cparse.so` monoruby built itself; `Racc_No_Extensions = false`
     before racc is required selects the extension.
     `stdlib/power_assert.rb` raises a LoadError as well, for another
     reason: the gem needs `RubyVM::InstructionSequence` and a
     `:c_return` event for every operator, and its own answer on a Ruby
     without them is that LoadError, which test-unit rescues (`assert { }`
     then fails without the diagram).

     Two of the `.so` stand-ins fluentd boots on take the same shape (the
     gem's own Ruby half comes from the installed gem, only the extension
     is replaced; the `stub/` copy wins over the gem's `.so` because a `.rb`
     candidate is searched first): `gem/cool.io_ext.rb` (an `IO.select`
     loop with libev's watcher bookkeeping) and `gem/zstd-ruby/zstdruby.rb`
     over the `ext/zstd` extension. The other three — msgpack, yajl-ruby
     and strptime — have no stand-in any more: their real C extensions are
     rebuilt from the host gem's sources against the C API layer on first
     `require` (`stdlib/monoruby_hooks/host_extension.rb`) and were faster
     than the Ruby stand-ins that used to replace them. cool.io and
     zstd-ruby are pinned to the host CRuby by
     `gem_tests/tests/gems/{coolio,zstd}.rs`; for the rebuilt three, which
     run CRuby's own C code, `bin/test-gems` compares each gem on both and
     `gem_tests/tests/gems/{msgpack,yajl}.rs` keep the few cases that
     reach interpreter code nothing else does (CI installs the five gems).
     Those tests let the real binary do the build first
     (`prebuild_host_extension`), since the in-process harness's
     `Gem.ruby` is the test executable.

   These files implement parts of the Ruby standard library in Ruby rather
   than Rust. Per-version namespacing keeps concurrent builds and multiple
   checkouts from clobbering one shared tree; the install is staged in a
   private directory and swapped into place with an atomic rename so a
   running monoruby never sees a half-populated tree. The host-derived,
   version-independent runtime caches (`~/.monoruby/{library_path,gem_path}`,
   written at run time by `ruby_probe.rs`) and the human-facing breadcrumbs
   stay at the top level of `~/.monoruby/`.

   `error_highlight` is in the vendored snapshot unmodified, but is not
   required at boot as in CRuby: `builtins/gem_prelude.rb` registers
   `ErrorHighlight` as an autoload and `Exception#detailed_message` loads
   it for the first NameError / TypeError / ArgumentError it is asked
   about. The `RubyVM::AbstractSyntaxTree` the gem calls is a private
   constant of `ErrorHighlight` (`stdlib/monoruby_hooks/error_highlight.rb`),
   answered from the node extent a `Thread::Backtrace::Location` carries.
   See `doc/error_highlight.md`.

   `did_you_mean` is vendored unmodified and loaded lazily in the same
   way (`builtins/did_you_mean_prelude.rb`): `DidYouMean` is an autoload,
   run for the first NameError / KeyError / LoadError /
   NoMatchingPatternKeyError that is asked for its detailed message or
   its `corrections`. `--disable-did_you_mean` leaves it out.

   irb runs unmodified too. Up to 1.17 it asks
   `RubyVM::InstructionSequence.compile` whether what was typed is
   complete, and every version asks `.of(method).script_lines` for
   `show_source`; `stdlib/monoruby_hooks/irb.rb` answers both with a
   private constant of `IRB`, as error_highlight's is
   (`Kernel.__check_syntax`, `Kernel.__iseq_script_lines`).

   `syntax_suggest` (the "Unmatched keyword, missing `end' ?" block in
   front of the report of a file that does not parse) is vendored
   unmodified too. CRuby requires `syntax_suggest/core_ext` at boot;
   here `SyntaxSuggest` is an autoload of that file
   (`builtins/gem_prelude.rb`), run for the first SyntaxError that is
   asked for its detailed message and by the first `prepend` to
   SyntaxError. `--disable-syntax_suggest` leaves it out. See
   `doc/error_highlight.md`.

> **Note**: `build.rs` declares `cargo:rerun-if-changed` for each source tree
> (and the `.ruby-version` pin and the install root's `.build-stamp` self-heal
> file), so edits to `builtins/`, `stdlib/`, `gem/`, or the vendored snapshot
> reinstall on the next build, and deleting the install root (or all of
> `~/.monoruby`) re-triggers the install.

### Building

```sh
# Debug build (opt-level = 1 per workspace Cargo.toml)
cargo build

# Release build (for benchmarking)
cargo build --release

# Run a Ruby file
cargo run --release -- path/to/script.rb

# Launch REPL
cargo run --bin irm
# or
bin/irm
```

### Installing and distributing

An installed monoruby is two things: the binary, and the tree it loads
(vendored stdlib, `builtins/`, stubs, and the dynamically loaded
extensions). Both are produced by one build:

```sh
cargo install --path monoruby   # binary + extensions, into ~/.monoruby/v<ver>
bin/install                     # the same, plus MONORUBY_SYSTEM_LIBS handling
bin/dist --tar                  # a relocatable tree + tar.gz in target/dist/
```

- The extensions are **artifact dependencies** of `monoruby`
  (`artifact = "cdylib"`, `-Z bindeps`, enabled in `.cargo/config.toml`).
  Cargo builds each one for the *target*, hands `build.rs` its path in
  `CARGO_CDYLIB_FILE_<NAME>`, and `build.rs` installs it into the same root
  as the vendored stdlib. Deleting `<root>/ext` self-heals on the next
  build, via the `ext/.build-stamp` file `build.rs` tracks with
  `cargo:rerun-if-changed`. There is one install root per *version*, and
  unlike the Ruby trees these artifacts are per-profile, so the last build
  wins: a debug `cargo test` leaves debug extensions where a release
  `bin/install` had put release ones (correct, just slower — the stamp's
  first line says which). A cross build installs none of them (it tells
  the tests so through `MONORUBY_EXT_INSTALLED`) and puts them next to
  the cross binary instead, `target/<triple>/<profile>/`, where the
  binary looks first.
- The install root also carries `include/` and `capi/` (the C API layer's
  headers, `capi.c`, and `libmonoruby_capi.a` compiled by `build.rs` with
  the `cc` crate) and `bin/gem`, so `extconf.rb` builds and
  `monoruby <root>/bin/gem install` work against it (`doc/c_api.md` §3.10).
- `cargo install` bakes the install root's **absolute path** into the
  binary, so that install only works for the user who built it.
  `bin/dist` lays the same pieces out *around* the binary instead
  (`<out>/{bin,builtins,lib,stub,ext}`); `globals::install_root` finds that
  layout from the executable's own path — the `builtins/` directory is the
  marker — so the tree runs from anywhere under any user with nothing set.
  Resolution order: `MONORUBY_INSTALL_ROOT` → exe-relative → baked; the
  answer is canonicalized once per process, as are `builtins/`, `lib/`
  and `stub/` under it (`globals::{builtins_dir,lib_dir,stub_dir}`),
  because a loaded file's path is canonical and "is this monoruby's own
  file" is a prefix comparison — compare against those, never against a
  path spelled by hand.
- Both distributions (`bin/dist` and the release-binaries tarball) carry
  `LICENSE-MIT`, `LICENSE-APACHE` and `THIRD_PARTY_NOTICES.md`, the licenses
  of every third-party piece the tree contains. `bin/third-party-notices`
  writes that file: the Rust crates from `cargo metadata` (normal
  dependencies of `monoruby` and the extension crates, on the release
  platforms; each crate's own LICENSE / COPYING / NOTICE files), plus a
  hand-kept `COMPONENTS` list of what is vendored outside Cargo (naraku,
  CRuby's stdlib and C extensions, libyaml, libxml2, the gems' Ruby
  halves, …), whose texts the repository did not already carry live under
  `licenses/`. CI's amd64 job runs it with `--check`: after changing
  `Cargo.lock` or vendoring something, add it to `COMPONENTS` if needed,
  re-run the script and commit the file.
- Running `cargo install --path <repo>/monoruby` from **outside** the repo
  picks up the default toolchain (stable) rather than
  `rust-toolchain.toml`'s nightly, and fails on `-Z bindeps`.
  `bin/install` `cd`s to the repo root for this reason.

See `doc/native_extension_loading.md` §7 and
`monoruby/tests/relocatable_install.rs`.

### Testing

```sh
# Run unit/integration tests (cargo-nextest required in CI)
cargo test

# Run the full CI test suite (also runs benchmarks + coverage)
bin/test

# Run one integration-test file (they are all one binary, see below)
cargo test --test integration array_initialize::
```

**Integration tests are one binary.** `monoruby/Cargo.toml` sets
`autotests = false`, and `tests/integration.rs` declares every other
`tests/*.rs` file as a module, so the interpreter is linked into one test
executable rather than one per file (~190 files at ~125 MB each under the
coverage instrumentation used to cost the CI runner ~24 GB of disk and a
link step apiece). A new test file must get a `mod <name>;` line there;
the `every_test_file_is_a_module` test fails otherwise.

**Gem-install checks are a script, not cargo tests.** `bin/test-gems`
(called by `bin/test` once the binary is built; runnable on its own with
`MONORUBY=target/debug/monoruby bin/test-gems`) builds and installs the
fixture gem `tests/capi/capi_gem/` on monoruby and the host CRuby, checks
that a host-installed gem's extension is rebuilt for monoruby, and
installs the real C-extension gems (bcrypt, msgpack, strscan, strptime,
yajl-ruby, json) from the host's gem cache, comparing a script's output
on both. They were `tests/capi_gems.rs` and two tests of `tests/mkmf.rs`;
their prerequisites (the host's `gem`, its gem cache, cc, make) are
outside the interpreter and failed often on developer machines, so a
missing one is now a visible skip in the script's summary rather than a
`cargo test` failure.

`bin/test` does:

0. Builds the dynamically loaded extensions once, into `target/ext/`, and
   exports `MONORUBY_TEST_EXT_PREBUILT=1`: with it
   `monoruby_test_support::build_extension` takes the library that is there
   instead of running a nested `cargo build` in every test process
1. `cargo llvm-cov nextest` with the stress features (`stress-spill-pool`, plus
   `gc-stress` only when `GC_STRESS=1` is exported — it is opt-in, so pushes
   and PRs never pay the per-safepoint stress; see the manual `gc-stress`
   workflow below)
2. Runs the remaining phases on the `monoruby` binary those tests were built
   with (it is not built a second time: `cargo build --bin` resolves the
   dependencies' features differently and recompiled the interpreter), so
   under `GC_STRESS=1` the benchmark/optcarrot/spec phases are stressed too
   (that run takes hours — it is a manual, deliberate exercise)
3. Runs benchmark scripts and `diff`s output against CRuby
4. Runs optcarrot and compares output
5. Generates `lcov.info` coverage report

**Test harness** (`tests.rs`):

```rust
run_test(code)       // runs code 25× (JIT warms up), compares result with the CRuby oracle
run_test_once(code)  // runs code once, compares result with the CRuby oracle
run_tests(codes)     // runs multiple expressions, compares each with a live CRuby
```

**A panic inside the JIT compiler fails the test.** Every compile entry
contains such a panic (`codegen/compiler.rs` `contain_compile_panic`): the
compile is abandoned, the method or loop stays interpreted and the answer
is still right, so the comparison with CRuby would not show it. The
harness therefore reads `Codegen::contained_panics` around each run and
fails when it rose (x86-64 only — the aarch64 emitter can still panic on a
branch out of range in a large body, which is what the containment was
first for). The panic message is in the test's output.

**Snapshot oracle** — the single-code helpers (`run_test`, `run_test_once`,
`run_test2`, `run_test_with_prelude`) do **not** spawn CRuby per call.
Expected outputs are memoized in the checked-in file
`monoruby/tests/ruby_oracle.tsv` (`code-hash → p-output line`, key-sorted,
flock-serialized for concurrent nextest processes); a live `ruby` in `PATH`
is only invoked on a cache miss (the fresh entry is recorded back into the
file — commit it). The batched helpers (`run_tests`, `run_tests2`, and the
binop/unop generators on top of them) always spawn a live CRuby, since their
auto-generated code strings churn too much to snapshot.

**Environment-dependent tests** must use `run_test_live` /
`run_test_once_live`: same warmup/comparison, but always against a live
CRuby, never the oracle. Use these whenever the expected value varies per
host or OS — `Dir.home`/`Dir.pwd` (HOME/cwd), absolute checkout paths
(`require`/`load` fixtures returning `__FILE__`), `~user` expansion
(`/root` vs macOS `/var/root`), and anything comparing `Dir.pwd`/`realpath`
results under `/tmp` (a symlink to `/private/tmp` on macOS). As a safety
net for not-yet-identified cases, a cached entry that disagrees with
monoruby's result is re-verified against a live CRuby before failing
("heal": one spawn, never re-recorded) — grep test output for
`re-verifying against a live ruby` to find tests that should be moved to
the `_live` helpers.

**Encoding matrix** — `bin/encoding-matrix` runs the String / Encoding probe
scripts under `monoruby/tests/encoding_matrix/` (~17,500 rows across ~150
String methods × ~40 inputs, `IO` encodings per locale, every converter
pair, source-file encodings) on a monoruby binary and diffs each row against
the output recorded from the pinned CRuby in `expected/`. It is not part of
`cargo test`; an encoding change runs it on the base commit (`--out DIR`)
and on the branch (`--base DIR`) to show "N fixed, 0 regressed". `--record`
refreshes the expectations (the `ruby` on PATH must be the pin). See
`monoruby/tests/encoding_matrix/README.md`.

Modes via `MONORUBY_TEST_ORACLE`:

- unset / `snapshot` (default): replay stored entries; spawn + record on miss.
  `rm monoruby/tests/ruby_oracle.tsv && cargo test` regenerates the file from
  scratch (dropping orphaned entries).
- `ruby`: always spawn CRuby and refresh stale entries in place — use this
  after bumping the reference CRuby version to re-verify the whole suite
  against the new Ruby.

> **Refresh from the same environment the oracle was recorded in.** The
> file holds entries that are environment- rather than version-dependent
> and were never moved to the `_live` helpers: a `Time#iso8601` carrying
> the recording machine's UTC offset, `Process.euid`, and two tests that
> read the repository's own `Cargo.toml`. A `MONORUBY_TEST_ORACLE=ruby`
> run elsewhere rewrites those with the *new* machine's answers and
> commits its timezone, its uid and the working tree's current
> `Cargo.toml` into the snapshot. Moving the pin from 4.0.2 to 4.0.6
> needed **no** oracle change at all — the suite was already green
> replaying the stored entries — and 4.0.6 to 4.0.9 changed only `Set`
> (every derived set now inherits `compare_by_identity`, see
> `builtins/set.rs`), so check `git diff` on the file before
> committing a refresh, and treat a changed entry that has nothing to do
> with the version bump as a test that wants `run_test_live`.

### Cargo Features

| Feature             | Effect                                                                 |
| ------------------- | ---------------------------------------------------------------------- |
| `dump-traceir`      | Dump TraceIR to stderr                                                 |
| `emit-asm`          | Dump generated assembly (implies `dump-traceir`, `jit-log`)            |
| `emit-bc`           | Dump bytecode to stderr (implies `dump-traceir`)                       |
| `emit-cfg`          | Emit CFG in DOT format (implies `dump-traceir`)                        |
| `jit-log`           | Log JIT compilation events                                             |
| `jit-debug`         | Detailed JIT debug output (implies `dump-traceir`)                     |
| `deopt`             | Log deoptimizations (implies `jit-log`, `dump-traceir`)                |
| `gc-log`            | Log GC statistics at exit                                              |
| `gc-debug`          | GC debug assertions                                                    |
| `gc-stress`         | Force a GC at every safepoint, unconditionally (stress test)           |
| `stress-spill-pool` | Shrink `PHYS_FPR_POOL` to 2 to stress the FP-register spill paths      |
| `profile`           | Collect deopt/recompile statistics (implies `dump-traceir`)            |
| `perf`              | Emit perf-compatible symbol maps                                       |
| `prof`              | Built-in profiler, selected by `MONORUBY_PROF=cpu,alloc,malloc`; `MONORUBY_PROF_OUT=PREFIX` also writes `PREFIX.html`, a self-contained viewer (`doc/profiler.md`) |
| `dump-require`      | Log `require`/`load` file resolution                                   |

Chain deopt (`doc/chain_deopt.md`) is always on: every deopt / error side
exit escalates through the chain-deopt walk, and BOP eviction converts
suspended frames by chain. The former `chain-deopt` validation feature is
gone — escalation is unconditional in every build.

The JIT is always compiled in regardless of features; it is disabled at runtime
with the `--no-jit` flag. The old `jit`/`jit_x86` build cfgs and the `no-jit`
feature have been removed — backend selection is purely by `target_arch`.

### Cargo Config

The workspace `Cargo.toml` sets `-Cforce-frame-pointers=yes` in `[profile.dev]` / `[profile.release]` (`profile.rustflags`, the unstable `profile-rustflags` cargo feature), for every crate (required for `perf` and for `prof`'s native call chains). It used to be `build.rustflags` in `.cargo/config.toml`, which any `RUSTFLAGS` or `target.<triple>.rustflags` silently replaces; profile flags are added to whichever source wins.

---

## Key Conventions

### Identifier Naming

- `IdentId` — interned string ID used for variable/method/constant names; use `IdentId::get_id("name")` to intern
- `FuncId` — unique ID for a function/method body
- `ClassId` — unique ID for a class
- `IvarId` — unique ID for an instance variable slot within a class
- `SlotId` — bytecode register index
- `BcIndex` — bytecode instruction index
- `CallSiteId` — call site identifier (used for inline caches)

### Error Handling

- `Result<T>` in monoruby is `std::result::Result<T, MonorubyErr>`
- `MonorubyErr` is defined in `globals/error.rs`
- Built-in functions return `Result<Value>` and are wrapped by the `#[monoruby_builtin]` macro
- JIT/VM native functions return `Option<Value>` where `None` means an error was set via `vm.set_error()`

### Adding a Built-in Method

1. Implement the function in the appropriate `builtins/*.rs` file:
   ```rust
   #[monoruby_builtin]
   fn method_name(vm: &mut Executor, globals: &mut Globals, lfp: Lfp) -> Result<Value> {
       // ...
   }
   ```
2. Register it in `init_builtins()` (or the class initializer) with
   `globals.define_builtin(class_id, builtin("method_name", method_name, arity))`,
   where `builtin(..)` returns a `BuiltinDef` (`globals/method.rs`) whose
   methods say the rest: `.max(n)` (optional positionals), `.rest()`,
   `.kw(&[..])`, `.kw_rest()`, `.aliases(&[..])`, `.private()`,
   `.class_method()`, `.module_function()`, `.variadic()`, `.effect(e)`,
   `.basic_op()`, `.inline(gen)`, `.serves(method)` (the native half of a
   method written in `builtins/*.rb`, see `doc/native_func.md`),
   `.not_implemented()` (a function the platform lacks, CRuby's
   `rb_f_notimplement`: the body raises NotImplementedError, and
   `respond_to?` / `method_defined?` answer false for the method). `define_builtin_func` /
   `define_builtin_class_func` / `define_builtin_module_func` are
   shorthands for the plain fixed-arity case.
3. Prefer declaring the arguments in the signature over reading them with
   `lfp.arg(n)`: after the four standard parameters, `x: Value` (required),
   `x: i64` (required, through `num2long`), `x: Option<Value>` /
   `x: Option<i64>` (optional), `#[rest] x: Array`, `#[kw] x: Option<Value>`
   (`#[kw(name)] x` for another keyword name), `#[kw_rest] x: Option<Value>`
   (`**kw`), `#[variadic] x: &[Value]` (a variadic native: the positionals
   past the required ones, no rest Array). The macro then takes them
   out of the frame and generates `<NAME>_SIG`, so register with
   `builtin_sig("method_name", METHOD_NAME_SIG)` instead of spelling the
   arity again:
   ```rust
   #[monoruby_builtin]
   fn ljust(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr,
            width: i64, pad: Option<Value>) -> Result<Value> { .. }

   globals.define_builtin(STRING_CLASS, builtin_sig("ljust", LJUST_SIG));
   ```
   A conversion whose order matters against other side effects (a
   `to_str` that must run after something else) stays in the body: declare
   the argument as `Value` and convert it there. See `doc/native_func.md`.

### Calling the receiver from a method written in Ruby

A method of `builtins/*.rb` that is C in CRuby must not dispatch to what a
subclass or a program defines as `size`, `frozen?`, `block_given?`,
`Rational()`, …: it goes by the private names `__size`, `__frozen?`,
`__block_given?`, `__Rational` (the same `FuncId` under a second name,
`Globals::add_internal_names`). Code that tells one builtin from another
(JIT inlining, frame inspection) compares the `FuncId` a call resolves to,
never the method's name. See `doc/native_func.md` and
`tests/receiver_overrides.rs`.

### State of a built-in class written in Ruby

A class that is C in CRuby and Ruby here (`Thread::Mutex`, `Thread::Queue`,
`Monitor`, …) keeps its state in **hidden instance variables**, not
ordinary ones: put `# monoruby-hidden-ivars: true` in the file's leading
comment block and spell the variable `@__name` (and its accessor
`attr_accessor :__name`). Such a slot is invisible to `inspect`,
`instance_variables`, `Marshal` and `instance_variable_get`, cannot
collide with a subclass's `@name`, and is writable on a frozen object —
what a field of the C struct is in CRuby. The Rust side reads it as
`IdentId::get_id("/__name")`. See `doc/hidden_ivars.md`.

A file whose methods are C functions in CRuby and must not show up in a
tracer (`builtins/tracepoint.rb`: `enable` / `disable`) carries
`# monoruby-untraced: true` in the same comment block: its frames raise no
TracePoint event of the execution path (`:call`, `:return`, `:line`, …).
See `doc/tracepoint.md` §2.3.

A file whose methods make a Proc of the block they are given in CRuby too
(`builtins/lazy.rb`: `rb_block_proc` in `Enumerator::Lazy`) carries
`# monoruby-block-procs: true` there. A Proc that any other file of the
core makes of a block written in the program is monoruby's own doing, and
`Hash#each` and its relatives still ask it as the block it was
(`ProcInner::held_as_block`, `doc/runtime_optimization/hash.md` §1.6).

### Safety Conventions

- `unsafe` blocks for raw pointer operations are expected in the VM, JIT, and frame code
- Always include a `// SAFETY:` comment explaining why the usage is sound
- Avoid introducing `unsafe` outside of these subsystems

### Nightly Features in Use

The following nightly features are enabled in `monoruby/src/lib.rs`:

- `deref_patterns` (replaced `box_patterns`, which nightly removed in 2026-09; `box pat` is now `deref!(pat)`, or an implicit deref through `Box` on constructor patterns)
- `iter_next_chunk`
- `step_trait`
- `coverage_attribute`

Do not add new nightly features without necessity; prefer stable alternatives when available.

---

## CI / GitHub Actions

File: `.github/workflows/rust.yml`

Triggered on push/PR to `master`. Neither job sets `GC_STRESS`, so neither
pays the per-safepoint stress:

- **Linux/x86-64** (`ubuntu-latest`): install Ruby 4.0+, Rust nightly,
  `cargo-llvm-cov` + `cargo-nextest`, clone optcarrot / ruby-bench / ruby-spec,
  run `bin/test` (full test + coverage), upload `lcov.info` to Codecov.
- **macOS Apple Silicon** (`darwin`, `macos-latest`): native arm64-apple-darwin
  runner exercising the VM + AArch64 JIT. Installs `bigdecimal`, `libffi` +
  `pkg-config` (Homebrew libffi is required on aarch64 macOS — see the
  target-specific dep block in `monoruby/Cargo.toml`), then runs the test scope.

### The README's badge

File: `.github/workflows/master-status.yml` (`Rust on master`).

`rust.yml`'s concurrency group lets a run on master finish but replaces
the run *waiting* behind it when the next push arrives, and GitHub records
the replaced run as `cancelled`. A workflow's own badge shows the newest
completed run and paints a cancelled one as "failing", so the badge of
`rust.yml` is red most of the time while nothing fails. `master-status.yml`
runs after every `Rust` run and succeeds or fails as the newest push run on
master that was neither cancelled nor skipped did; the README's badge is
that workflow's. It must not get a `concurrency` group of its own (the
cancelled runs would be back under the badge).

### Manual gc-stress workflow

File: `.github/workflows/gc-stress.yml` — **`workflow_dispatch` only.**

Per-safepoint collection is what finds unrooted-Value bugs, but it is far too
slow for every push (stacked on llvm-cov it took the `amd64` nextest phase from
~10 min to ~100 min), so it was moved out of the automatic runs. Dispatch this
from the Actions tab — or `gh workflow run gc-stress.yml -f arch=both` — when
touching the GC, frame layout, argument binding, or any builtin that creates a
Value and then re-enters Ruby.

Inputs: `arch` (`both` / `x86_64` / `aarch64`), `scope` (`nextest` = the unit +
integration suite under stress, minutes; `full` = the whole `bin/test` scope
with `GC_STRESS=1`, so benchmarks / optcarrot / ruby-spec are stressed too —
**hours**), `test_filter` (a nextest `-E` expression), `no_fail_fast`.

It runs on `ubuntu-latest` (x86-64) and `ubuntu-24.04-arm` (**native** arm64
Linux — not qemu), and collects no coverage. On the arm64 runner the job
overrides `CARGO_TARGET_AARCH64_UNKNOWN_LINUX_GNU_{LINKER,RUNNER}` because
`.cargo/config.toml` points that triple at the x86-64-host cross toolchain
(`aarch64-linux-gnu-gcc` + `qemu-aarch64`), which would otherwise run every
test under emulation.

---

## Issue and Pull Request Labels

Every issue, **and every pull request that deals with one**, carries the
label for what it is about. This is mandatory, for every session and every
thread, and it is done when the issue or the pull request is created — not
left for a later pass.

There are three such labels, and as a rule an issue or a pull request
carries **exactly one** of them. Where more than one would fit, the first
that fits in this order wins:

| Priority | Label           | Put it on an issue / pull request about                                                                   |
| -------- | --------------- | --------------------------------------------------------------------------------------------------------- |
| 1        | `bug`           | Something that does not work: an abort, a panic, a hang, a wrong dispatch or an internal mix-up            |
| 2        | `compatibility` | Behaviour or an API that differs from CRuby: a missing method, another result, message or exception class |
| 3        | `performance`   | Something slower than it should be (JIT, VM, builtins, start-up)                                          |

- A crash that CRuby does not have is `bug`, not `bug` and `compatibility`;
  a method that is both missing behaviour and slow is `compatibility`.
- A pull request takes the label of the issues it fixes (its `Fixes #N`
  lines); when those differ, the first in the order above. One that fixes a
  bug, an incompatibility or a slow path for which no issue was filed is
  labelled by its own content just the same.
- The other labels (`documentation`, `enhancement`, `ruby-bench`,
  `rubyspec-stats`, …) serve other purposes and are not part of this
  choice: they stay next to the one label above where they apply. A pull
  request that is none of the three — a refactoring, a document, a new
  feature — needs none of the three.
- An issue or pull request met along the way that lacks its label, or
  carries more than one of the three, is put right then.

With the `gh` CLI (a pull request is an issue as far as labels go, so the
same endpoints serve both):

```sh
# when filing an issue
gh api repos/sisshiki1969/monoruby/issues -f title='…' -f body='…' \
    -f 'labels[]=compatibility'

# on an issue or a pull request that exists (adds; keeps the labels it has)
gh api -X POST repos/sisshiki1969/monoruby/issues/<number>/labels \
    -f 'labels[]=performance'

# take one off
gh api -X DELETE repos/sisshiki1969/monoruby/issues/<number>/labels/performance
```

---

## Benchmarking

```sh
# Release benchmark against a specific script
cargo run --release -- benchmark/app_fib.rb

# Use bin/bench for structured benchmarks
bin/bench

# Performance profiling with Linux perf (requires `perf` feature)
cargo build --release --features perf
perf record target/release/monoruby benchmark/app_fib.rb
perf report
```

Benchmark scripts live in `benchmark/`. YAML files (`*.yaml`, `*.yml`) contain benchmark configuration for the benchmark runner.

### Comparing instruction counts: the `measure` profile

A before / after in instructions (callgrind, cachegrind) is taken on
builds of the `measure` profile, both sides alike:

```sh
cargo build --profile measure --bin monoruby     # target/measure/monoruby
valgrind --tool=callgrind target/measure/monoruby -e ''
```

`measure` is `release` compiled as one codegen unit (`Cargo.toml`). In a
`release` build the crate is 16 units, and what is inlined across two of
them depends on what ThinLTO imports, which a change anywhere in the
crate can move: two `release` builds differ by 0.1–0.2% of a start in
functions the change did not touch (#3312). Four builds that differed in a few lines of `vm.rs` were within
0.19% of each other as `release` and within 0.011% as `measure`. The
profile costs build time (the `monoruby` crate 1m45s → 2m50s on four
cores), so `release` itself stays at 16 units; `measure` is also ~0.7%
fewer instructions at start, so never compare one profile with the other.

---

## Vendored Dependencies

The repository vendors `hashbrown/` as a local-path fork (a workspace member).
`smallvec` is a local fork too, but is now consumed as a **git** dependency
(`sisshiki1969/rust-smallvec`, `const_generics` feature) rather than an in-tree
path. The old in-tree `rust-smallvec/` and `ruruby-parse/` directories have been
removed.

monoruby uses `ruby-prism` 2.3.0 from crates.io
(upstream [`ruby/prism`](https://github.com/ruby/prism)).
`ruby-prism-sys` ships prism's C source and pre-generated bindings, so the
build needs neither bindgen/libclang nor a fork carrying vendored sources
(the old `sisshiki1969/prism` `monoruby-vendored` branch is no longer used).
The eval / `binding` support (`Options::line`, `Options::scopes` with
`Scope::locals` / `Scope::forwarding`, `parse_with_options`) is upstream's
own API.

- Use released Prism versions without patches or forks. Fix integration
  bugs in monoruby. Issues requiring a change to Prism belong upstream.
  Accept minor differences caused by CRuby using another Prism version.
  Test those cases against the linked release and keep the CRuby oracle
  for shared behavior (see `docs/src/development.md`).
- A `ParseResult` borrows the `ParseOptions` it was parsed with, so
  `ast::deferred::PrismTree` owns both, boxed, next to the source.
- prism's default syntax version is its *latest* (Ruby 4.1 in 2.x), so
  `PrismTree::parse` always sets `Version::CRuby4_0`, the Ruby monoruby
  conforms to; move it with the pin.
- `parser::with_prism_stack` sizes its stack for prism's nesting limit.
  Since 2.2.0, prism counts nested destructuring parameters toward that
  limit too (#2867).

To bump prism: change the version in `monoruby/Cargo.toml`, re-vendor the
gem's Ruby half into `gem/prism/` from the matching `prism-<ver>.gem`
(everything under its `lib/` except monoruby's own `prism/prism.rb` and
`prism/serialize_reader.rb`; `gem/prism.rb` is the gem's `lib/prism.rb`),
and port any change to the gem's `lib/prism/ffi.rb` options packing
(`dump_options`) into `gem/prism/prism.rb`, since the serialization format
and the options blob are per prism version. Check the C declarations in
`monoruby/src/builtins/prism.rs` against the new libprism headers. Update
the prism version in `bin/third-party-notices` and run the script.

---

## Common Gotchas

1. **Nightly only**: Attempting to build with stable Rust will fail. The toolchain is pinned in `rust-toolchain.toml`.
2. **Architecture-specific backends**: The VM and JIT emit machine code directly per `target_arch` (`codegen/arch/{x86_64,aarch64}/`). Both backends lower the full AsmInst set; aarch64 never bails (large immediates go through scratch registers, so there is no "decline" return — see `doc/arch_difference.md`). Adding/altering low-level codegen usually means touching both backends. Use `bin/test-aarch64` / `bin/setup-aarch64-cross` for the aarch64 path.
3. **Which host Ruby**: Tests compare output against a CRuby matching the vendored pin (`4.0.9`, see `vendor/ruby-stdlib/.ruby-version`). The harness (`monoruby_test_support::ruby_path`), `bin/test` / `bin/test-gems` / `bin/ruby-bench-diff` (`cargo run -q -p host_ruby`), `build.rs` and the interpreter's runtime probe (`ruby_probe`) all pick it through **one function, `host_ruby::find`**: the installed Ruby closest to the pin among `ruby` on `PATH` and the versioned installs of rbenv / rvm / asdf / mise, resolved **to the absolute path of the executable** (`RbConfig.ruby`, never a shim — a shim picks its version from the `.ruby-version` nearest the *current directory*). `MONORUBY_RUBY=<path>` overrides for all of them alike. Before this, each had its own rule: `bin/test` and the harness took `ruby` on `PATH` (whatever `~/.rbenv/version` named — 4.0.9, say) and installed the suite's gems there, while the probe took the pinned 4.0.9, so the gem tests failed with `LoadError` (`cannot load such file -- hexapdf`) although the gem check saw nothing missing. A test that spawns CRuby must use `ruby_path()`, never `Command::new("ruby")`; its `gem` is the script next to the executable (`RbConfig::CONFIG["bindir"]`), not `ruby -S gem`, which would find the shim. The single-code helpers replay the checked-in snapshot oracle (`monoruby/tests/ruby_oracle.tsv`) and only spawn `ruby` on a cache miss, but the batched helpers (`run_tests` etc.) and several integration tests still invoke it directly — keep a matching Ruby installed for full-suite runs, and use `MONORUBY_TEST_ORACLE=ruby` after a version bump to refresh the oracle.
4. **optcarrot**: The full CI test requires optcarrot cloned at `../optcarrot` relative to the repo root.
5. **Weak references**: `ObjectSpace::WeakMap` is real — its storage is
   `ObjTy::WEAKMAP` (`src/value/rvalue/weakmap.rs`), whose `mark` traces
   neither half of a pair, and the collector breaks the pairs whose key or
   value did not survive. That happens in `GCRoot::clear_weak_refs`, called
   from `Allocator::gc` after the mark has drained and before anything is
   reclaimed — the only window where a mark bit means "live this cycle" and
   still describes a cell that exists. Live maps are found through a
   thread-local registry of raw cells, pruned in the same pass. Keys are
   compared by identity, never `hash` / `eql?`, which would have to re-enter
   the interpreter from inside a collection. `stdlib/weakref.rb` is CRuby's
   own, unmodified, on top of it. `ObjectSpace::WeakKeyMap` is still absent.

   `ObjectSpace.define_finalizer` uses the same window: the table
   (`globals::FinalizerTable`) holds its objects weakly, an entry whose
   object was not marked is noted there, and the object is then marked
   again and kept through that one collection, since its finalizer is
   handed its `object_id`, which is looked up then. An `object_id` is a
   number issued by the first call, not the address
   (`globals::ObjectIdTable`, `doc/gc.md` §6.7). The finalizers run at
   the safepoint that ran the collection (`execute_gc` →
   `Executor::run_pending_finalizers`), never inside it, and the next
   collection frees the object. A test's finalizer must not be a Proc
   literal written where its object is a local or an argument of the same
   call: the Proc's frame would hold the object (`doc/gc.md` §6.6).

6. **Library path**: `build.rs` does **not** invoke a host `ruby` for `$LOAD_PATH` / `RUBY_VERSION` (those come from the vendored snapshot). Host-installed *non-default* gems are discovered at run time by `src/ruby_probe.rs`, which invokes a host `ruby` once if present and caches `~/.monoruby/{library_path,gem_path}`. That cache is the **only** place a non-default gem's `lib/` is listed — rubygems boots lazily (`builtins/gem_prelude.rb` autoloads `Gem`), so CRuby's spec-index `require` fallback is not installed at startup. `ruby_probe::cache_is_stale` therefore re-probes whenever `library_path` is older than any `<gem root>/specifications` directory — so a `gem install` becomes visible on the next start — and whenever **every** cached gem root has vanished (the probed Ruby was removed wholesale, e.g. an rbenv version upgrade deleted the old tree); `MONORUBY_REPROBE=1` forces a probe regardless.

   *Which* Ruby gets probed is not simply `ruby` on `PATH`. The CRuby release monoruby conforms to lives in the source as `ruby_probe::COMPAT_RUBY_VERSION` (baked by `build.rs` from `vendor/ruby-stdlib/.ruby-version`, with `FALLBACK_RUBY_VERSION` as the compiled-in stand-in) and is also what `RUBY_VERSION` reports. `host_ruby::find` (the `host_ruby` crate, shared with the test harness and `bin/test` — gotcha 3) ranks `ruby` on `PATH` together with every versioned install of rbenv / rvm / asdf / mise by distance from it — same `major.minor` first, then nearest teeny, newer winning an exact tie, `PATH` winning ties overall — and takes the closest, as the absolute path of its executable. The versioned installs are read off directory names, so that costs `read_dir` and no spawn. The winner is recorded in `~/.monoruby/probed_ruby` (executable + version), and `ruby_probe::preferred_ruby_changed` re-probes once a closer Ruby appears — an `rbenv install` of the pinned version, or a `.ruby-version` switch that moved `ruby` off it — which is what keeps the cache from describing a Ruby whose default gems disagree with the vendored stdlib. `MONORUBY_RUBY=<path>` pins one explicitly and suppresses both the ranking and that re-probe. If no host Ruby is found, those caches stay empty and a warning is printed at startup, but the vendored stdlib still loads from the per-version install root (`~/.monoruby/v<version>/lib`).

   On monoruby a gem's **source variant wins over a variant precompiled for CRuby** (#2584; `doc/c_api.md` §3.10). `Gem.platforms` stays CRuby's (`ruby` + the local platform, so the host's platform-specific gems are readable), which makes rubygems and Bundler rank `google-protobuf-4.37.1-x86_64-linux-gnu` above `google-protobuf-4.37.1` — a `.so` for CRuby's ABI with no sources to rebuild. A platform-specific variant gives way to the source variant of the same version when its `required_ruby_version` has an upper bound (`< 4.1.dev`: what rake-compiler / rb-sys put on a gem carrying extensions compiled per CRuby ABI; a gem that only wraps a binary — thruster, tailwindcss-ruby, sass-embedded — has none and keeps its platform variant) and the gem is not one monoruby has a stand-in for (`Gem::Platform::REUSE_AS_BINARY_ON_MONORUBY`: ffi, nokogiri, prism, sqlite3, plus the names in `MONORUBY_BINARY_GEMS`). `stdlib/rubygems/defaults/operating_system.rb` has the rule and the order of installed gems (`Gem::Specification._resort!`); `stdlib/monoruby_hooks/rubygems_resolver.rb` applies it to `gem install`, `bundler_match_platform.rb` to Bundler's choice among the variants a lockfile holds (the resolver is untouched, so the lockfile is the one CRuby writes), and `bundler_definition.rb` makes monoruby's `bundle install` install the source variant where the host's `bundle install` left the precompiled one (`Bundler.setup` alone keeps using what is installed). `tests/gem_source_variant.rs`.

   Gems monoruby installs itself (`gem install` through `<root>/bin/gem`) go to **monoruby's own gem home**, `~/.monoruby/gems/<api version>` (`Gem.default_dir`, set in `stdlib/rubygems/defaults/operating_system.rb`; `GEM_HOME` overrides it), never the host CRuby's: a C extension built there is linked against monoruby's C API layer and rubygems keys built extensions on `extensions/<platform>/<api>/<gem>` alone. Those gems are not in the probe cache, so a `require` that finds nothing on `$LOAD_PATH` or in the cached host gem `lib/`s calls `Gem.try_activate(feature)` and looks again (`Executor::activate_gem_for`; what rubygems' own `Kernel#require` does on a `LoadError`). The host's gem directories stay on `Gem.path` for reading: through `GEM_PATH`, and — because a program may clear `GEM_PATH` itself, as ruby-bench's harness does before running the host's `bundle install` — through `Gem.default_path`, which `operating_system.rb` extends with the `GEM_PATH` monoruby started with (`MONORUBY_HOST_GEM_PATH`, set by `Globals::new`). A gem bundled from a **git** source is checked out by Bundler under `Gem.dir/bundler/gems` — monoruby's own home when Bundler runs on monoruby, the host's after the host's `bundle install` — so `stdlib/monoruby_hooks/bundler_source_git.rb` prepends a fallback to `Bundler::Source::Git#install_path`: a checkout missing from monoruby's home is taken from the same place under a host gem directory. It is loaded right after `bundler/source/git.rb` by `Executor::run_load_hooks` (a table of path suffix, the class or module the library defines there, and stub feature; applied after any `require` / autoload of a matching file that did define it — the constant was first assigned in that file, or one of the class's methods was written there — so a program's own `myapp/irb/ruby-lex.rb` gets no hook, #3190), since Bundler autoloads that file by absolute path and a same-named stub could not intercept it. The same table loads `stdlib/monoruby_hooks/bundler_runtime.rb` after `bundler/runtime.rb`: once `Bundler.setup` has run, the cached host gem `lib/`s stop being a `require` fallback (`Globals::disable_host_gem_fallback`), so only the bundle is visible, as on CRuby (ruby-lsp probes `require "rubocop"` and must not find a host rubocop outside its bundle). `stdlib/<arch>/rbconfig/sizeof.rb` asks the host `ruby` with the Bundler variables (`RUBYOPT`, `BUNDLER_SETUP`, `GEM_HOME`, …) removed, so the child does not set up the bundle against monoruby's gem home.
7. **gc-stress in tests**: `gc-stress` is **opt-in** — `export GC_STRESS=1` before `bin/test` and it applies to **every** phase (nextest *and* the benchmark binary, so optcarrot / ruby-spec are stressed too). Since the true-stress restoration this means a collection at **every safepoint**, so a `GC_STRESS=1` run of the full scope is an hours-scale job. Nothing enables it implicitly, so the automatic CI never pays it; run the manual `gc-stress` workflow instead. Tests whose loop counts exist only to reach the JIT thresholds should shrink them under `cfg!(feature = "gc-stress")` (see `tests/method_call.rs`) — otherwise they blow past nextest's per-test cap.
8. **Interpreter instance (`src/vm.rs`)**: the allocator (`ALLOC`), the JIT
   (`CODEGEN`), the thread registry (`SCHEDULER`), the
   preempt timer state and a few caches (weak maps,
   const epochs, `Regexp.timeout`, JSON's class ids) are fields of one
   `vm::Vm`, reached through `vm::vm()`. Each OS thread carries only a
   pointer to the `Vm` it serves (`vm::CURRENT`); a `Vm` is created lazily
   by the first OS thread that touches it and owned by that thread (the
   test harness runs one per test thread). The `vm::VmField` statics keep
   the `KEY.with(|c| ..)` shape of the `thread_local!`s they replaced. What
   stays a genuine `thread_local!` is per *OS thread* state: the poll-word
   address (`poll_flag`, reachable from inside the global allocator), the
   GVL bookkeeping, the `hash`/`inspect` recursion guards.
   Each Ruby `Thread` is a kernel thread (`scheduler/native.rs`; the M:1
   green scheduler was removed in 2026-11) that *adopts* the
   spawner's `Vm` (`vm::adopt`) and touches it only while holding the GVL
   (`src/gvl.rs`), so `CODEGEN` / `ALLOC` / `SCHEDULER` are still never
   used concurrently; every GVL release is at a safepoint (`doc/threads.md`
   §12). A syscall that blocks in the kernel with nothing to poll
   (`flock`, a FIFO `open`, `waitpid`, `getaddrinfo`, a blocking FFI or
   extension call) runs on the calling kernel thread with the GVL
   released (`scheduler::without_gvl`, §12.7); an interrupt reaches it through `SIGVTALRM` (`EINTR`, then
   delivery). The closure must touch nothing of the interpreter.
   Signals are converted (trap handlers run) on the main thread only:
   the kernel delivers them to main's kernel thread, whose park or
   GVL-less region returns `EINTR`, and a non-main holder that sees the
   pending signal at its poll point hands the GVL over at once
   (§12.8). `EINTR` does not come for a signal that arrives between a
   wait's look at the pending bitmap and its syscall, so the handler
   also writes a byte to a wake pipe that main's park polls
   (`signal_table::wake_fd`, `doc/signal.md` §7.1); `sleep`,
   `IO.select` and `IO#wait*` wait in that park on a lone thread too.
   A wait added for the main thread goes through the park, not a
   `nanosleep` / `poll` of its own. A wait that is not a poll (a
   blocking `read(2)`, `waitpid`, `flock`, an extension call) has no
   pipe to watch: while a signal stays pending, main's kernel thread is
   sent `SIGVTALRM` again and again until one lands inside the syscall
   (`scheduler/kicker.rs`: a kernel timer on Linux, a thread elsewhere;
   `doc/signal.md` §7.2), so such a wait must return to a poll point on
   `EINTR` rather than retry it blindly (Rust's `read_to_end` does).
   `Thread.ignore_deadlock` switches the deadlock detector off.
   JIT code is written only under the GVL; an acquire by
   another thread than the last holder serializes the instruction stream
   (`Gvl::on_acquired`'s `cpuid`, skipped on a same-thread reacquire,
   which is costly under virtualization and frequent around C-extension
   calls), a new kernel
   thread starts with the `MAP_JIT` pages executable, and a basic-op
   redefinition converts the compiled frames of *every* thread — the
   callers by the chain walk, the frame stopped at a safepoint poll by the
   poll's own deopt exit (`executor::POLL_DEOPT`; `doc/threads.md` §12.9,
   `doc/chain_deopt.md` §10.1). A `fork(2)` holds the GVL's state lock
   across the fork (`fork::prepare`), and the child keeps only the
   forking thread, as main; a `fork { }` child leaves through the same
   exit sequence as the process (`Globals::exit_forked_child`). Process
   exit runs the `at_exit` handlers, then kills the remaining threads,
   then runs the finalizers.
   `Thread#native_thread_id` is the real kernel thread id.
