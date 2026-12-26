use super::*;
use crate::parser::{OuterVariables, outer_variables};
use std::rc::Rc;

//
// The native half of Ractor (`builtins/ractor.rb`): Procs cut off from the
// frames they were written in.
//

pub(super) fn init(globals: &mut Globals) {
    for def in [
        builtin_sig("__outer_variables", PROC_OUTER_VARIABLES_SIG),
        builtin_sig("__for_ractor", PROC_FOR_RACTOR_SIG),
        builtin_sig("__shareable?", PROC_IS_SHAREABLE_SIG),
        builtin_sig("__self", PROC_SELF_SIG),
        builtin_sig("__setup_ractor", SETUP_RACTOR_SIG),
    ] {
        globals.define_builtin(PROC_CLASS, def.class_method());
    }
}

/// `Proc.__setup_ractor(Ractor)`: the singleton methods of Ractor that
/// have to see whether their block is a literal one.
#[monoruby_builtin]
fn setup_ractor(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    ractor: Value,
) -> Result<Value> {
    let Some(ractor) = ractor.is_class_or_module() else {
        return Err(MonorubyErr::wrong_argument_type(
            &globals.store,
            ractor,
            "Class",
        ));
    };
    let class_id = ractor.id();
    for (name, func) in [
        ("shareable_proc", shareable_proc as BuiltinFn),
        ("shareable_lambda", shareable_lambda),
    ] {
        globals.define_builtin(
            class_id,
            builtin(name, func, 0)
                .kw(&["self"])
                .class_method()
                .effect(Effect::CAPTURE),
        );
    }
    Globals::class_version_inc();
    Ok(Value::nil())
}

/// ### Ractor.shareable_proc
///
/// - shareable_proc(self: nil) {|*args| ... } -> Proc
///
/// [https://docs.ruby-lang.org/en/4.0/Ractor.html#method-c-shareable_proc]
#[monoruby_builtin]
fn shareable_proc(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    let Some(bh) = lfp.block() else {
        return Err(MonorubyErr::create_proc_no_block());
    };
    make_shareable_proc(vm, globals, lfp, bh, pc)
}

/// ### Ractor.shareable_lambda
///
/// - shareable_lambda(self: nil) {|*args| ... } -> Proc
///
/// [https://docs.ruby-lang.org/en/4.0/Ractor.html#method-c-shareable_lambda]
#[monoruby_builtin]
fn shareable_lambda(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    let Some(bh) = lfp.block() else {
        return Err(MonorubyErr::create_proc_no_block());
    };
    // A Proc passed with `&` stays what it is.
    if let Some((func_id, _)) = bh.try_proxy() {
        globals.store[func_id].set_method_style();
    }
    make_shareable_proc(vm, globals, lfp, bh, pc)
}

fn make_shareable_proc(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    bh: BlockHandler,
    pc: BytecodePtr,
) -> Result<Value> {
    let proc: Value = vm.generate_proc(globals, bh, pc)?.into();
    let self_val = lfp.try_arg(0).unwrap_or_default();
    let temp = vm.temp_len();
    vm.temp_push(proc);
    let res = vm.invoke_method_inner(
        globals,
        IdentId::get_id("__shareable_proc"),
        lfp.self_val(),
        &[proc, self_val],
        None,
        None,
    );
    vm.temp_clear(temp);
    res
}

fn expect_proc(globals: &Globals, v: Value) -> Result<Proc> {
    v.is_proc()
        .ok_or_else(|| MonorubyErr::wrong_argument_type(&globals.store, v, "Proc"))
}

/// What the block of *func_id* takes from the scopes around it.
fn analyze(globals: &mut Globals, func_id: FuncId) -> Option<Rc<OuterVariables>> {
    let iseq_id = globals.store[func_id].is_iseq()?;
    if let Some(vars) = globals.outer_variables.get(&func_id) {
        return Some(vars.clone());
    }
    let iseq = &globals.store[iseq_id];
    let source = iseq.sourceinfo.clone();
    // The scopes an evaluated source was written in are those around the
    // outermost body it has here.
    let mut outer = iseq.outer;
    while let Some(id) = outer
        && Rc::ptr_eq(&globals.store[id].sourceinfo, &source)
    {
        outer = globals.store[id].outer;
    }
    let mut scopes = vec![];
    while let Some(id) = outer {
        let iseq = &globals.store[id];
        let mut names: Vec<Vec<u8>> = iseq.locals.keys().map(|id| ident_bytes(*id)).collect();
        if let Some(name) = iseq.block_param().map(ident_bytes)
            && !names.contains(&name)
        {
            names.push(name);
        }
        scopes.push(names);
        outer = iseq.outer;
    }
    scopes.reverse();
    // A body that is no block literal (that of a `for`) closes over
    // everything as part of the code around it.
    let vars =
        Rc::new(outer_variables(source.code.as_bytes(), iseq.loc, scopes).unwrap_or_default());
    globals.outer_variables.insert(func_id, vars.clone());
    Some(vars)
}

fn ident_bytes(id: IdentId) -> Vec<u8> {
    id.get_ident_name_clone().as_bytes().to_vec()
}

/// Where the variable *name* seen from the frame *lfp* lives, past the
/// first *shadows* variables of that name.
fn find_variable(
    globals: &Globals,
    lfp: Option<Lfp>,
    name: &[u8],
    mut shadows: usize,
) -> Option<(Lfp, SlotId, IdentId)> {
    let mut lfp = lfp;
    while let Some(frame) = lfp {
        if let Some(iseq_id) = globals.store[frame.func_id()].is_iseq()
            && let Some((id, local)) = globals.store[iseq_id]
                .locals
                .iter()
                .find(|(id, _)| ident_bytes(**id) == name)
        {
            if shadows == 0 {
                return Some((frame, SlotId(1 + local.0), *id));
            }
            shadows -= 1;
        }
        lfp = frame.outer();
    }
    None
}

///
/// `Proc.__outer_variables(proc)`: `[uses_yield, [[name, written,
/// reassigned, value, depth], ...]]` for a block written in Ruby, true for the
/// Proc of a Symbol and false for one of another native body.
///
#[monoruby_builtin]
fn proc_outer_variables(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    pc: BytecodePtr,
    proc: Value,
) -> Result<Value> {
    let proc = expect_proc(globals, proc)?;
    let Some(vars) = analyze(globals, proc.func_id()) else {
        return Ok(Value::bool(proc.func_id() == SYMBOL_TO_PROC_BODY_FUNCID));
    };
    let mut list = Array::new_empty();
    let temp = vm.temp_len();
    vm.temp_push(list.into());
    for var in &vars.variables {
        let found = find_variable(globals, proc.outer_lfp(), &var.name, var.shadows);
        let (name, value) = match found {
            Some((frame, slot, id)) => {
                let value = match frame.register(slot) {
                    Some(value) => value,
                    // A `&block` parameter nothing assigned.
                    None => vm.block_param_proc(globals, frame, pc)?,
                };
                (id, value)
            }
            None => (
                IdentId::get_id(&String::from_utf8_lossy(&var.name)),
                Value::nil(),
            ),
        };
        list.push(Value::array_from_vec(vec![
            Value::symbol(name),
            Value::bool(var.written),
            Value::bool(var.reassigned),
            value,
            Value::integer(var.depth as i64),
        ]));
    }
    vm.temp_clear(temp);
    Ok(Value::array2(Value::bool(vars.uses_yield), list.into()))
}

///
/// `Proc.__for_ractor(proc, self_val, copy)`: *proc* with *self_val* as its
/// self and frames of its own around it, which hold the variables the
/// block reads and nil for the rest. A new Proc with *copy*, else *proc*.
///
#[monoruby_builtin]
fn proc_for_ractor(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    mut proc: Value,
    self_val: Value,
    copy: Value,
) -> Result<Value> {
    let inner = expect_proc(globals, proc)?;
    let (func_id, outer) = (inner.func_id(), inner.outer_lfp());
    let isolated = match analyze(globals, func_id) {
        Some(vars) => outer.map(|outer| copy_frames(globals, outer, &vars, self_val)),
        None => None,
    };
    let self_val = if isolated.is_some() {
        self_val
    } else {
        inner.self_val()
    };
    let new = inner.for_ractor(isolated, self_val);
    if copy.as_bool() {
        let mut res: Value = Proc::from_inner(new).into();
        let class_id = proc.class();
        if class_id != PROC_CLASS {
            res.change_class_fresh(class_id);
        }
        Ok(res)
    } else {
        *proc.as_proc_inner_mut() = new;
        proc.write_barrier_bulk();
        Ok(proc)
    }
}

/// Copies of *outer* and the frames around it. A frame on the heap is what
/// the caller has: the outer frame of a Proc always is.
fn copy_frames(globals: &Globals, outer: Lfp, vars: &OuterVariables, self_val: Value) -> Lfp {
    // Look the variables up first: `find_variable` walks the originals.
    let captured: Vec<_> = vars
        .variables
        .iter()
        .filter(|var| !var.written)
        .filter_map(|var| find_variable(globals, Some(outer), &var.name, var.shadows))
        .collect();
    let mut copies: Vec<Lfp> = vec![];
    let mut frame = Some(outer);
    while let Some(src) = frame {
        let mut dst = Lfp::heap_frame(self_val, *src.meta());
        for (_, slot, _) in captured.iter().filter(|(host, ..)| *host == src) {
            // SAFETY: *dst* has the registers of *src*, and *slot* is one.
            unsafe { dst.set_register(*slot, src.register(*slot)) };
        }
        if let Some(word) = src.scope_word() {
            dst.set_scope_word(word);
        }
        if let Some(entry) = src.super_entry() {
            dst.set_super_entry(entry);
        }
        copies.push(dst);
        frame = src.outer();
    }
    for i in 1..copies.len() {
        let outer = copies[i];
        copies[i - 1].set_outer(Some(outer));
    }
    copies[0]
}

/// `Proc.__shareable?(proc)`
#[monoruby_builtin]
fn proc_is_shareable(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    proc: Value,
) -> Result<Value> {
    Ok(Value::bool(expect_proc(globals, proc)?.is_shareable()))
}

/// `Proc.__self(proc)`: the self the body runs with.
#[monoruby_builtin]
fn proc_self(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    proc: Value,
) -> Result<Value> {
    Ok(expect_proc(globals, proc)?.self_val())
}
