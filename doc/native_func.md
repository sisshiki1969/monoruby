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
