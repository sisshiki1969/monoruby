//!
//! The primitives behind `TracePoint::InstructionSequence`
//! (`builtins/tracepoint.rb`): a handle on one compiled body, what
//! CRuby's `RubyVM::InstructionSequence` is to a debugger. monoruby has no
//! `RubyVM` (libraries take it to mean CRuby's VM, see
//! `doc/error_highlight.md`), so the class is reached through
//! `TracePoint#instruction_sequence`, the debug inspector
//! (`rb_debug_inspector_frame_iseq_get`), `TracePoint::InstructionSequence.of`
//! and, once the debug gem is loaded, `ObjectSpace.each_iseq`
//! (`stdlib/monoruby_hooks/debug_breakpoint.rb`).
//!
//! A handle carries the body's `ISeqId` as an Integer; every primitive
//! here takes one and checks it. The core methods written in Ruby
//! (`builtins/*.rb`) have one like any Ruby method, as CRuby's own
//! `<internal:*.rb>` methods do (`Kernel#tap`): which core methods are
//! Ruby differs between the two, and that difference is accepted
//! (`doc/tracepoint.md` §3). Only the runtime's own `TracePoint`
//! (`# monoruby-untraced`) has none.
//!

use super::*;
use crate::ast::Loc;
use crate::executor::Cfp;
use std::rc::Rc;

pub(super) fn init(globals: &mut Globals, kernel: ClassId) {
    globals.define_builtin_class_func(kernel, "__iseq_ids", iseq_ids, 0);
    globals.define_builtin(
        kernel,
        builtin_sig("__iseq_info", ISEQ_INFO_SIG).class_method(),
    );
    globals.define_builtin(
        kernel,
        builtin_sig("__iseq_children", ISEQ_CHILDREN_SIG).class_method(),
    );
    globals.define_builtin(
        kernel,
        builtin_sig("__iseq_events", ISEQ_EVENTS_SIG).class_method(),
    );
    globals.define_builtin(
        kernel,
        builtin_sig("__iseq_params", ISEQ_PARAMS_SIG).class_method(),
    );
    globals.define_builtin(kernel, builtin_sig("__iseq_of", ISEQ_OF_SIG).class_method());
    globals.define_builtin(
        kernel,
        builtin_sig("__iseq_script_lines", ISEQ_SCRIPT_LINES_SIG).class_method(),
    );
    globals.define_builtin(
        kernel,
        builtin_sig("__check_syntax", CHECK_SYNTAX_SIG).class_method(),
    );
}

/// Whether the body *iseq* can be handed out: not the runtime's own
/// `TracePoint` (`# monoruby-untraced`), and with a source to point into.
fn is_visible(globals: &Globals, iseq: ISeqId) -> bool {
    let source = &globals.store[iseq].sourceinfo;
    !source.untraced && !source.code.is_empty()
}

/// The body whose id is *id*, when it can be handed out.
pub(crate) fn iseq_of_id(globals: &Globals, id: i64) -> Option<ISeqId> {
    let id = usize::try_from(id).ok()?;
    if id >= globals.store.iseqs.len() {
        return None;
    }
    let iseq = ISeqId::new(id);
    is_visible(globals, iseq).then_some(iseq)
}

/// The id of the body the frame *cfp* runs, for the debug inspector: nil
/// for a native frame, as CRuby has none for a C frame, and for the
/// runtime's own `TracePoint`.
pub(crate) fn frame_iseq_id(globals: &Globals, cfp: Cfp) -> Value {
    match globals.store[cfp.lfp().func_id()].is_iseq() {
        Some(iseq) if is_visible(globals, iseq) => Value::integer(iseq.get() as i64),
        _ => Value::nil(),
    }
}

/// Whether *iseq* is the body of a script: the main program, a
/// `require`d / `load`ed file or an `eval`. The main program runs as a
/// block of `TOPLEVEL_BINDING`'s frame, and an `eval` as one of the frame
/// it is written in.
pub(crate) fn is_script(globals: &Globals, iseq: ISeqId) -> bool {
    let info = &globals.store[iseq];
    let func = &globals.store[info.func_id()];
    func.is_toplevel() || info.is_eval || func.name() == Some(IdentId::_MAIN)
}

/// The body *id* names — compiled, if it was waiting for its method's
/// first call (`LazyBody`): what an instruction sequence is asked for
/// (its locals, its events, the bodies inside it) is the body's.
fn checked(globals: &mut Globals, id: Value) -> Result<ISeqId> {
    let iseq = id
        .try_fixnum()
        .and_then(|id| iseq_of_id(globals, id))
        .ok_or_else(|| MonorubyErr::argumenterr("not an instruction sequence"))?;
    let func_id = globals.store[iseq].func_id();
    crate::bytecodegen::compile_lazy(globals, func_id)?;
    Ok(iseq)
}

/// The column of the byte *pos* of *source*.
fn column(source: &crate::ast::SourceInfoRef, pos: usize) -> i64 {
    let code = source.code.as_bytes();
    let pos = pos.min(code.len());
    let start = code[..pos]
        .iter()
        .rposition(|b| *b == b'\n')
        .map_or(0, |i| i + 1);
    (pos - start) as i64
}

///
/// `Kernel.__iseq_ids`: the ids of every body there is, in the order
/// they were compiled (`ObjectSpace.each_iseq`).
///
#[monoruby_builtin]
fn iseq_ids(_: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    let ids = (0..globals.store.iseqs.len())
        .map(ISeqId::new)
        .filter(|&iseq| is_visible(globals, iseq))
        .map(|iseq| Value::integer(iseq.get() as i64))
        .collect();
    Ok(Value::array_from_vec(ids))
}

///
/// `Kernel.__iseq_info(id)`: `[path, absolute_path, label, base_label,
/// first_line, first_column, last_line, last_column, type, first_lineno]`
/// of the body *id* (the four in the middle are its code location).
///
/// The path is the one backtraces show, the absolute path nil for an
/// `eval`. A script starts on its first line, whatever it starts with;
/// another body where its `def`, `class` or block starts. The type is
/// one of CRuby's: `:main` (the program), `:top` (a required file),
/// `:eval`, `:method`, `:class` or `:block`.
///
#[monoruby_builtin]
fn iseq_info(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let iseq = checked(globals, arg0)?;
    let info = &globals.store[iseq];
    let func_id = info.func_id();
    let func = &globals.store[func_id];
    let source = &info.sourceinfo;
    let path = crate::globals::display_path(source).into_owned();
    let absolute_path = match &source.absolute_path {
        Some(p) if !path.starts_with('<') => Value::string_from_str(&p.to_string_lossy()),
        _ => Value::nil(),
    };
    let script = is_script(globals, iseq);
    let ty = if func.is_toplevel() {
        "top"
    } else if func.name() == Some(IdentId::_MAIN) {
        "main"
    } else if info.is_eval {
        "eval"
    } else if func.is_method() {
        "method"
    } else if func.is_classdef() {
        "class"
    } else {
        "block"
    };
    let label = globals.store.func_base_label(func_id);
    let base_label = label
        .strip_prefix("block in ")
        .map(|rest| {
            // `block (2 levels) in foo`
            rest.to_string()
        })
        .unwrap_or_else(|| match label.split_once(" in ") {
            Some((block, rest)) if block.starts_with("block (") => rest.to_string(),
            _ => label.clone(),
        });
    let (first_line, first_column) = if script {
        (source.get_line(&Loc(0, 0)), 0)
    } else {
        (source.get_line(&info.loc), column(source, info.loc.0))
    };
    // A file's body is all of the file, though its own extent is that of
    // its first statement.
    let end = if script {
        source.code.trim_end_matches('\n').len().saturating_sub(1)
    } else {
        info.loc.1
    };
    let last_line = source.get_line(&Loc(end, end));
    let last_column = column(source, end) + 1;
    // CRuby numbers a file's body from line 0 (its code location still
    // starts at line 1), and labels an `eval`'s body `<compiled>`.
    let first_lineno = if ty == "top" || ty == "main" {
        0
    } else {
        first_line
    };
    let label = if ty == "eval" {
        "<compiled>".to_string()
    } else {
        label
    };
    Ok(Value::array_from_vec(vec![
        Value::string_from_str(&path),
        absolute_path,
        Value::string_from_str(&label),
        Value::string_from_str(&base_label),
        Value::integer(first_line),
        Value::integer(first_column),
        Value::integer(last_line),
        Value::integer(last_column),
        Value::symbol_from_str(ty),
        Value::integer(first_lineno),
    ]))
}

///
/// `Kernel.__iseq_children(id)`: the ids of the bodies written directly
/// inside the body *id* — the methods, classes and blocks of it that no
/// other body of it encloses — in source order.
///
#[monoruby_builtin]
fn iseq_children(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let parent = checked(globals, arg0)?;
    let store = &globals.store;
    let outer = &store[parent];
    let script = is_script(globals, parent);
    // Whether *inner* is written inside *outer* (a body ties with another
    // of the same extent by the order they were compiled in).
    let inside = |inner: ISeqId, outer: ISeqId| {
        let (i, o) = (&store[inner], &store[outer]);
        inner != outer
            && Rc::ptr_eq(&i.sourceinfo, &o.sourceinfo)
            && o.loc.0 <= i.loc.0
            && i.loc.1 <= o.loc.1
            && (o.loc != i.loc || outer.get() < inner.get())
    };
    let mut nested: Vec<ISeqId> = store
        .iseqs_where(|info| {
            Rc::ptr_eq(&info.sourceinfo, &outer.sourceinfo)
                && (script || (outer.loc.0 <= info.loc.0 && info.loc.1 <= outer.loc.1))
        })
        .into_iter()
        .filter(|&iseq| iseq != parent && is_visible(globals, iseq))
        // A script contains everything of its source, its own extent
        // aside (it starts and ends where its statements do).
        .filter(|&iseq| script || inside(iseq, parent))
        // Another script of the same source (none but `eval` shares one).
        .filter(|&iseq| !is_script(globals, iseq))
        .collect();
    nested.sort_by_key(|&iseq| (store[iseq].loc.0, iseq.get()));
    let children = nested
        .iter()
        .filter(|&&child| !nested.iter().any(|&other| inside(child, other)))
        .map(|child| Value::integer(child.get() as i64))
        .collect();
    Ok(Value::array_from_vec(children))
}

///
/// `Kernel.__iseq_events(id)`: the events the body *id* can raise, as a
/// flat `[line, :RUBY_EVENT_LINE, line, :RUBY_EVENT_CALL, ...]` in the
/// order of its instructions ([`super::tracepoint::traceable_events`]).
///
#[monoruby_builtin]
fn iseq_events(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let iseq = checked(globals, arg0)?;
    let mut flat = vec![];
    for (line, event) in super::tracepoint::traceable_events(globals, iseq) {
        let name = super::tracepoint::event_name(event).to_ascii_uppercase();
        flat.push(Value::integer(line as i64));
        flat.push(Value::symbol_from_str(&format!("RUBY_EVENT_{name}")));
    }
    Ok(Value::array_from_vec(flat))
}

///
/// `Kernel.__iseq_params(id)`: the parameters of the body *id*, as
/// `Method#parameters` has them (a block's as a lambda's, as CRuby's
/// `rb_iseq_parameters(iseq, 0)`); `[]` for a script or a class body.
///
#[monoruby_builtin]
fn iseq_params(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let iseq = checked(globals, arg0)?;
    let func_id = globals.store[iseq].func_id();
    let func = &globals.store[func_id];
    if is_script(globals, iseq) || func.is_classdef() {
        return Ok(Value::array_empty());
    }
    Ok(super::proc::build_parameters(globals, func_id, true))
}

///
/// `Kernel.__iseq_of(body)`: the id of the body of the `Method`,
/// `UnboundMethod` or `Proc` *body*, nil for one with no body to hand
/// out (a native one, or one of the runtime's own Ruby).
///
#[monoruby_builtin]
fn iseq_of(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    target: Value,
) -> Result<Value> {
    let func_id = if let Some(method) = target.is_method() {
        method.func_id()
    } else if let Some(method) = target.is_umethod() {
        method.func_id()
    } else if target.is_proc().is_some() {
        target.as_proc_inner().func_id()
    } else {
        return Err(MonorubyErr::typeerr(format!(
            "wrong argument type {} (expected Proc/Method/UnboundMethod)",
            target.get_real_class_name(&globals.store)
        ))
        .quoting(&globals.store, target));
    };
    // A method made of a block (`define_method`) is that block.
    let func_id = globals.store[func_id].proc_method_body().unwrap_or(func_id);
    Ok(match globals.store[func_id].is_iseq() {
        Some(iseq) if is_visible(globals, iseq) => Value::integer(iseq.get() as i64),
        _ => Value::nil(),
    })
}

///
/// `Kernel.__iseq_script_lines(id)`: the lines of the whole source the
/// body *id* was compiled from (CRuby's
/// `RubyVM::InstructionSequence#script_lines`), nil for one of the core's
/// own.
///
#[monoruby_builtin]
fn iseq_script_lines(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let iseq = checked(globals, arg0)?;
    let source = &globals.store[iseq].sourceinfo;
    if crate::globals::is_internal_source(source) {
        return Ok(Value::nil());
    }
    // CRuby splits at the newlines and keeps what follows the last one,
    // so a source that ends in a newline has an empty line at its end.
    let code = source.original_code();
    let mut lines: Vec<_> = code
        .split_inclusive('\n')
        .map(Value::string_from_str)
        .collect();
    if code.is_empty() || code.ends_with('\n') {
        lines.push(Value::string_from_str(""));
    }
    Ok(Value::array_from_vec(lines))
}

///
/// `Kernel.__check_syntax(source, path, line)`: parse *source* as a program
/// of its own, with nothing compiled and nothing run. Raises its
/// SyntaxError, prints its warnings, answers nil.
///
/// What `RubyVM::InstructionSequence.compile` is to a program that only
/// asks whether a source is complete (`monoruby_hooks/irb.rb`). An `eval`
/// would leave a compiled body behind for each question: bodies are never
/// freed.
///
#[monoruby_builtin]
fn check_syntax(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    source: Value,
    path: Value,
    line: i64,
) -> Result<Value> {
    let encoding = super::eval_src_encoding(source);
    let code = super::eval_source_bytes(vm, globals, source)?;
    let path = super::eval_file_name(vm, globals, path)?;
    let parsed =
        crate::parser::parse_program_eval(code, path, None, line.saturating_sub(1), encoding);
    let warnings = match &parsed {
        Ok(parsed) => parsed.warnings.clone(),
        Err(_) => crate::parser::take_error_warnings(),
    };
    globals.store.compile_warnings.extend(warnings);
    vm.flush_compile_warnings_with(globals, parsed.map(|_| Value::nil()))
}
