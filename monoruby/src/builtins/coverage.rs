//!
//! The native half of `Coverage` (CRuby's `ext/coverage/coverage.c`).
//!
//! `stdlib/coverage.rb` stands in for `coverage.so`: it makes the module
//! and hands it to `String.__coverage_setup`, which gives it the
//! primitives below. The options, the result's shape and the messages
//! are worked out in Ruby there; what is counted is `crate::coverage`.
//!

use super::*;
use crate::coverage::{CoverState, mode};

pub(super) fn init(globals: &mut Globals) {
    globals.define_builtin(
        STRING_CLASS,
        builtin_sig("__coverage_setup", COVERAGE_SETUP_SIG).class_method(),
    );
}

/// `String.__coverage_setup(Coverage)`
#[monoruby_builtin]
fn coverage_setup(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    module: Value,
) -> Result<Value> {
    let Some(module) = module.is_class_or_module() else {
        return Err(MonorubyErr::wrong_argument_type(
            &globals.store,
            module,
            "Module",
        ));
    };
    let id = module.id();
    for def in [
        builtin_sig("__setup", SETUP_SIG),
        builtin("__resume", resume, 0),
        builtin("__suspend", suspend, 0),
        builtin("__state", state, 0),
        builtin("__mode", mode, 0),
        builtin("__peek", peek, 0),
        builtin("__clear", clear, 0),
        builtin("__stop", stop, 0),
        builtin_sig("__line_stub", LINE_STUB_SIG),
    ] {
        globals.define_builtin(id, def.class_method().private());
    }
    Globals::class_version_inc();
    Ok(Value::nil())
}

/// `Coverage.__setup(mode)`: *mode* is the sum of the `MODE_*` bits
/// (`0` for the legacy form).
#[monoruby_builtin]
fn setup(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    mode: i64,
) -> Result<Value> {
    if mode as u32 & mode::ONESHOT_LINES != 0 {
        return Err(MonorubyErr::not_implemented_err(
            &globals.store,
            "oneshot_lines coverage is not supported",
        ));
    }
    globals.store.coverage.setup(mode as u32)?;
    Ok(Value::nil())
}

#[monoruby_builtin]
fn resume(_: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    globals.store.coverage.resume()?;
    Ok(Value::nil())
}

#[monoruby_builtin]
fn suspend(_: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    globals.store.coverage.suspend()?;
    Ok(Value::nil())
}

/// `Coverage.__state`: `:idle`, `:suspended` or `:running`.
#[monoruby_builtin]
fn state(_: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::symbol_from_str(match globals.store.coverage.state {
        CoverState::Idle => "idle",
        CoverState::Suspended => "suspended",
        CoverState::Running => "running",
    }))
}

/// `Coverage.__mode`: what `__setup` was given.
#[monoruby_builtin]
fn mode(_: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::integer(globals.store.coverage.mode as i64))
}

///
/// `Coverage.__peek`: `[[path, lines, methods, branches], ...]`, *lines*
/// an Array of counts and `nil`s, *methods* an Array of
/// `[owner, name, first_lineno, first_column, last_lineno, last_column,
/// count]`, *branches* an Array of `[label, first_lineno, first_column,
/// last_lineno, last_column, arms]` with *arms* an Array of `[label,
/// first_lineno, first_column, last_lineno, last_column, count]`.
///
#[monoruby_builtin]
fn peek(_: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    let int = |n: u64| Value::integer(n.min(i64::MAX as u64) as i64);
    let files = globals.store.coverage.snapshot();
    let mut res = vec![];
    let pos = |(l1, c1, l2, c2): (i64, usize, i64, usize)| {
        [
            Value::integer(l1),
            Value::integer(c1 as i64),
            Value::integer(l2),
            Value::integer(c2 as i64),
        ]
    };
    for crate::coverage::FileResult {
        path,
        lines,
        methods,
        branches,
    } in files
    {
        let lines: Vec<_> = lines
            .into_iter()
            .map(|c| c.map_or(Value::nil(), int))
            .collect();
        let methods: Vec<_> = methods
            .into_iter()
            .map(|m| {
                let (l1, c1, l2, c2) = m.pos;
                Value::array_from_vec(vec![
                    globals.store[m.owner].get_module().as_val(),
                    Value::symbol(m.name),
                    Value::integer(l1),
                    Value::integer(c1 as i64),
                    Value::integer(l2),
                    Value::integer(c2 as i64),
                    int(m.count),
                ])
            })
            .collect();
        let branches: Vec<_> = branches
            .into_iter()
            .map(|b| {
                let arms = b
                    .arms
                    .into_iter()
                    .map(|(label, p, count)| {
                        let mut v = vec![Value::symbol_from_str(label)];
                        v.extend(pos(p));
                        v.push(int(count));
                        Value::array_from_vec(v)
                    })
                    .collect();
                let mut v = vec![Value::symbol_from_str(b.label)];
                v.extend(pos(b.pos));
                v.push(Value::array_from_vec(arms));
                Value::array_from_vec(v)
            })
            .collect();
        res.push(Value::array_from_vec(vec![
            Value::string_from_str(&path),
            Value::array_from_vec(lines),
            Value::array_from_vec(methods),
            Value::array_from_vec(branches),
        ]));
    }
    Ok(Value::array_from_vec(res))
}

#[monoruby_builtin]
fn clear(_: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    globals.store.coverage.clear();
    Ok(Value::nil())
}

#[monoruby_builtin]
fn stop(_: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    globals.store.coverage.stop();
    Ok(Value::nil())
}

///
/// `Coverage.__line_stub(path, code)`: an Array with `0` for each line
/// of *code* that runs and `nil` for the others, one element per line
/// (as `File.foreach` has them).
///
/// The file is compiled as `require` would, not run, which is what
/// CRuby's `RubyVM::InstructionSequence.compile_file` does for it.
///
#[monoruby_builtin]
fn line_stub(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    path: Value,
    code: Value,
) -> Result<Value> {
    let path = path.expect_str(globals)?.to_string();
    let code = code.expect_bytes(globals)?.to_vec();
    let mut len = code.iter().filter(|b| **b == b'\n').count();
    if code.last().is_some_and(|b| *b != b'\n') {
        len += 1;
    }
    let res = crate::parser::parse_program(code, path);
    let res = vm.flush_compile_warnings_with(globals, res)?;
    globals.store.coverage.request_stub(len);
    let fid = crate::bytecodegen::bytecode_compile_script(globals, res);
    let stub = globals.store.coverage.take_stub();
    vm.flush_compile_warnings_with(globals, fid)?;
    let lines = stub
        .unwrap_or_default()
        .into_iter()
        .map(|c| c.map_or(Value::nil(), |_| Value::integer(0)))
        .collect();
    Ok(Value::array_from_vec(lines))
}
