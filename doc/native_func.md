### native method definition with optional / rest / keyword parameters

```rust
globals.define_builtin(
    klass,
    builtin("xxx", xxx, 1).max(2).rest().kw(&["base", "sort"]).class_method(),
);
```

- `builtin(name, body, 1)`: required arguments
- `.max(2)`: required + optional arguments
- `.rest()`: rest argument
- `.kw(..)`: keyword arguments

in this examples, the method `xxx` has 1 required argument(=`arg0`), 1 optional argument(=`arg1`), rest argument(=`arg2`), and 2 keyword arguments (`base`(=`arg3`) and `sort`(=`arg4`)).

```text
arg0: rewuired ----+
arg1: optional ----+-- positional
arg2: rest --------+
arg3: keyword("base")
arg4: keyword("sort")
```

### declaring the arguments in the signature

A body can name its arguments after the four standard parameters instead of
reading `lfp.arg(n)`; `#[monoruby_builtin]` then reads the slots above in
order, converts what the type asks for, and passes them in:

| declared as | slot kind | read as |
| --- | --- | --- |
| `x: Value` | required | `lfp.arg(n)` |
| `x: i64` | required | `lfp.arg(n).num2long(vm, globals)?` |
| `x: Option<Value>` | optional | `lfp.try_arg(n)` |
| `x: Option<i64>` | optional | `lfp.try_arg(n)`, then `num2long` |
| `#[rest] x: Array` | rest | `lfp.arg(n).as_array()` |
| `#[kw] x: Option<Value>` | keyword `x` | `lfp.try_arg(n)` |
| `#[kw(name)] x: Option<Value>` | keyword `name` | `lfp.try_arg(n)` |
| `#[kw_rest] x: Option<Value>` | keyword rest (`**kw`) | `lfp.try_arg(n)` |
| `#[variadic] x: &[Value]` | the positionals past the required ones, no rest Array | `lfp.variadic_args()` |

Required arguments come first, then optional ones, then at most one rest,
then keywords, then at most one keyword rest, as in the slot layout.
`#[variadic]` stands in place of the optional and rest ones and makes the
body a variadic native (`BuiltinKind::Variadic`): the positionals sit in
`VARIADIC_CAP` fixed slots, and its keywords and keyword rest after them. The macro also generates a constant
`<NAME>_SIG` (a `BuiltinSig`) holding the body and the parameters these make
up, and `builtin_sig` registers with it, so the parameters are written once:

```rust
#[monoruby_builtin]
fn xxx(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    count: i64,
    pad: Option<Value>,
    #[rest] rest: Array,
    #[kw] base: Option<Value>,
    #[kw] sort: Option<Value>,
) -> Result<Value> { .. }

globals.define_builtin(klass, builtin_sig("xxx", XXX_SIG).class_method());
```

The conversions run before the body, in argument order. A conversion that
has to run after something else (CRuby calls `to_str` on one argument only
after checking another) stays in the body: declare that argument as `Value`.

### the native half of a builtin written in Ruby

A method of `builtins/*.rb` is often written in Ruby for the sake of one
shape, the one that yields, and passes the others to a private native:

```ruby
def sum(init = (no_init = true; 0))
  return (no_init ? __sum : __sum(init)) unless __block_given?
  ...
```

Declare that native as the method's native half with `.serves`:

```rust
globals.define_builtin(
    ARRAY_CLASS,
    builtin_sig("__sum", SUM_SIG).private().serves("sum"),
);
```

Two things follow (`Store::native_serves`):

- A backtrace shows the native under the method's name (`Array#sum`) when
  it is called from outside `builtins/`. Called from the Ruby body it has
  no frame of its own, as before, so either way the reader sees one
  `in 'Array#sum'` at the caller's line.
- The JIT compiles a call site whose path through the method only hands the
  call on (`return __sum(init)` with the site's own arguments, in order,
  and no block) as a call of the native itself
  (`JitContext::forward_target`, `codegen/jitgen/compile/forward.rs`).
  The Ruby frame it saves is 40 to 100 instructions per call.

For the second to apply, write the method so that each such arm passes on
exactly what it was given: `__sum(init)` where `init` is a parameter the
site passed, not a default the method filled in (hence the two arms
above). On the way to that call the path may only move values, load
immediates, branch on what the call site fixes (an optional parameter
passed or not, `__block_given?`), and nothing may follow the call but the
return of its value. A native serves one method; an alias of the method
(`index` for `find_index`) is the same method.

### what a builtin written in Ruby may call on its receiver

CRuby's C methods read the object (`RHASH_SIZE`, `RANGE_BEG`,
`OBJ_FROZEN`) and call C functions (`rb_block_given_p`, `rb_Rational`),
so a subclass's `size`, or a program's own `block_given?` or `Rational()`,
is no part of them. A method of `builtins/*.rb` that calls `size` on
`self` does dispatch to it (#3186, #3195). So a body there goes by names
no program defines:

| in builtins/*.rb | the builtin | in CRuby |
| --- | --- | --- |
| `__block_given?`, `__frozen?`, `__instance_of?` | `Kernel`'s | `rb_block_given_p`, `OBJ_FROZEN`, `rb_obj_class(x) ==` |
| `__Rational`, `__Complex`, `__Float` | `Kernel`'s | `rb_Rational`, `rb_Complex`, `rb_Float` |
| `__size` (Array, Hash, Set, Struct, Range) | `size` | `RARRAY_LEN`, `RHASH_SIZE`, .. |
| `__aref` / `__aset`, `__key?`, `__delete`, `__each`, `__to_a` (Hash) | `[]` / `[]=`, .. | `rb_hash_aref`, `rb_hash_foreach`, .. |
| `__begin`, `__end`, `__exclude_end?` (Range) | `begin`, .. | `RANGE_BEG`, .. |
| `__sized_enum(name, nil)` | `to_enum(name)` | `rb_enumeratorize` |
| `__sized_enum_with(name, size, args)` (`args` of a `ruby2_keywords` method) | `to_enum(name, *args)` | `rb_enumeratorize_with_size_kw` |

Each is the public builtin itself under a second, private name:
`Globals::add_internal_names` adds the same `FuncId`, so the inline code
the JIT has for `size` serves `__size` too. What the compiler asks about
such a call it asks of the `FuncId`, never of the name.

Where CRuby *does* call a method of the receiver, the public name is the
right one: `each` under every method of Enumerable, `size` for the
Enumerators that Enumerable's methods make (`enum_size`), `succ`, `<=>`.
A method Hash or Range has here and only Enumerable has in CRuby asks
`__each_basic?` / `__builtin_each_q` first and leaves the rest to `super`;
the JIT folds the answer. `monoruby/tests/receiver_overrides.rs` compares
with CRuby which overridden methods each builtin calls.
