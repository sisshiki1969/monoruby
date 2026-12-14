//! The arguments a `#[monoruby_builtin]` body declares in its signature:
//! what the generated `<NAME>_SIG` registers, and what the body receives.

use super::*;

/// Every declared kind at once, answering what it was given.
#[monoruby_builtin]
fn sig_probe(
    _: &mut Executor,
    _: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    count: i64,
    pad: Option<Value>,
    limit: Option<i64>,
    #[rest] rest: Array,
    #[kw] base: Option<Value>,
    #[kw(r#in)] into: Option<Value>,
) -> Result<Value> {
    let opt = |v: Option<Value>| v.unwrap_or_default();
    Ok(Value::array_from_vec(vec![
        Value::integer(count),
        opt(pad),
        limit.map_or(Value::nil(), Value::integer),
        rest.as_val(),
        opt(base),
        opt(into),
    ]))
}

/// Only required arguments, one through `num2long`.
#[monoruby_builtin]
fn sig_probe_req(
    _: &mut Executor,
    _: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    lhs: Value,
    rhs: i64,
) -> Result<Value> {
    Ok(Value::array_from_vec(vec![lhs, Value::integer(rhs)]))
}

/// A variadic native with one required argument, a keyword and a
/// keyword rest after the fixed slots.
#[monoruby_builtin]
fn sig_probe_var(
    _: &mut Executor,
    _: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    head: Value,
    #[variadic] tail: &[Value],
    #[kw] base: Option<Value>,
    #[kw_rest] opts: Option<Value>,
) -> Result<Value> {
    Ok(Value::array_from_vec(vec![
        head,
        Value::array_from_slice(tail),
        base.unwrap_or_default(),
        opts.unwrap_or_default(),
    ]))
}

/// A rest and a keyword rest.
#[monoruby_builtin]
fn sig_probe_kwrest(
    _: &mut Executor,
    _: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
    #[kw_rest] opts: Option<Value>,
) -> Result<Value> {
    Ok(Value::array_from_vec(vec![
        rest.as_val(),
        opts.unwrap_or_default(),
    ]))
}

fn run(globals: &mut Globals, code: &str) -> String {
    match globals.run(code, std::path::Path::new(".")) {
        Ok(v) => v.inspect(&globals.store),
        Err(err) => err.get_error_message(&globals.store),
    }
}

#[test]
fn declared_args_sig() {
    let sig = SIG_PROBE_SIG;
    assert_eq!((sig.min, sig.max, sig.rest), (1, 3, true));
    assert_eq!(sig.kw, &["base", "in"]);
    let sig = SIG_PROBE_REQ_SIG;
    assert_eq!((sig.min, sig.max, sig.rest), (2, 2, false));
    assert!(sig.kw.is_empty());
    let sig = SIG_PROBE_VAR_SIG;
    assert_eq!(
        (sig.min, sig.max, sig.rest, sig.kw_rest, sig.variadic),
        (1, crate::executor::frame::VARIADIC_CAP, true, true, true)
    );
    assert_eq!(sig.kw, &["base"]);
    let sig = SIG_PROBE_KWREST_SIG;
    assert_eq!(
        (sig.min, sig.max, sig.rest, sig.kw_rest, sig.variadic),
        (0, 0, true, true, false)
    );
}

#[test]
fn declared_args_call() {
    let mut globals = Globals::new_test();
    globals.define_builtin(OBJECT_CLASS, builtin_sig("__sig_probe", SIG_PROBE_SIG));
    globals.define_builtin(
        OBJECT_CLASS,
        builtin_sig("__sig_probe_req", SIG_PROBE_REQ_SIG),
    );
    globals.define_builtin(
        OBJECT_CLASS,
        builtin_sig("__sig_probe_var", SIG_PROBE_VAR_SIG),
    );
    globals.define_builtin(
        OBJECT_CLASS,
        builtin_sig("__sig_probe_kwrest", SIG_PROBE_KWREST_SIG),
    );
    for (code, expected) in [
        ("__sig_probe(1)", "[1, nil, nil, [], nil, nil]"),
        ("__sig_probe(2.9, :p)", "[2, :p, nil, [], nil, nil]"),
        (
            "__sig_probe(3, :p, 4.5, :a, :b, base: 7, in: 8)",
            "[3, :p, 4, [:a, :b], 7, 8]",
        ),
        ("__sig_probe(4, in: :x)", "[4, nil, nil, [], nil, :x]"),
        ("__sig_probe_req(:a, 5)", "[:a, 5]"),
        ("__sig_probe_var(1)", "[1, [], nil, nil]"),
        (
            "__sig_probe_var(1, 2, 3, base: 4, x: 5)",
            "[1, [2, 3], 4, {x: 5}]",
        ),
        // Past the fixed slots: the overflow joins the tail.
        (
            "__sig_probe_var(*(0..11).to_a, y: 1)",
            "[0, [1, 2, 3, 4, 5, 6, 7, 8, 9, 10, 11], nil, {y: 1}]",
        ),
        ("__sig_probe_kwrest", "[[], nil]"),
        ("__sig_probe_kwrest(1, 2, k: 3)", "[[1, 2], {k: 3}]"),
        (
            "30.times.map { |i| __sig_probe_var(i, i, base: i)[1].sum }.sum",
            "435",
        ),
        // 30 calls: the JIT-compiled caller reaches the same shim.
        ("30.times.map { |i| __sig_probe_req(i, i)[1] }.sum", "435"),
    ] {
        assert_eq!(run(&mut globals, code), expected, "{code}");
    }
    for (code, error) in [
        ("__sig_probe", "wrong number of arguments"),
        ("__sig_probe(:x)", "no implicit conversion"),
        ("__sig_probe(1, 2, :y)", "no implicit conversion"),
        ("__sig_probe(1, foo: 1)", "unknown keyword"),
        ("__sig_probe_req(1, 2, 3)", "wrong number of arguments"),
        ("__sig_probe_var", "wrong number of arguments"),
    ] {
        let msg = run(&mut globals, code);
        assert!(msg.contains(error), "{code}: {msg}");
    }
}
