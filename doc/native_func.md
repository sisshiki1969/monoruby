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
