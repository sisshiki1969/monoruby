use super::*;
use crate::alloc::GC;
use crate::ast::{Loc, SourceInfoRef};
use crate::bytecode::BytecodePtr;
use crate::executor::Cfp;
use crate::parser::{SiteOp, SourceLines};
use std::rc::Rc;

//
// TracePoint: the hook table, the events the runtime raises from its slow
// paths, and the primitives `builtins/tracepoint.rb` and the C API layer
// (`ruby/debug.h`) are written on. See doc/tracepoint.md.
//

/// CRuby's `rb_event_flag_t` bits (`ruby/internal/event.h`): the C API
/// passes them through as they are.
pub(crate) mod event {
    pub const LINE: u32 = 0x0001;
    pub const CLASS: u32 = 0x0002;
    pub const END: u32 = 0x0004;
    pub const CALL: u32 = 0x0008;
    pub const RETURN: u32 = 0x0010;
    pub const C_CALL: u32 = 0x0020;
    pub const C_RETURN: u32 = 0x0040;
    pub const RAISE: u32 = 0x0080;
    pub const B_CALL: u32 = 0x0100;
    pub const B_RETURN: u32 = 0x0200;
    pub const THREAD_BEGIN: u32 = 0x0400;
    pub const THREAD_END: u32 = 0x0800;
    pub const FIBER_SWITCH: u32 = 0x1000;
    pub const SCRIPT_COMPILED: u32 = 0x2000;
    pub const RESCUE: u32 = 0x4000;
    /// The events of the ordinary execution path, which the interpreter
    /// raises in its trace mode (`Store::trace_level`): those of a frame
    /// entered or left (level 1) ...
    pub const FRAME: u32 = CALL | RETURN | B_CALL | B_RETURN;
    /// ... and the one tied to an instruction (level 2). `:rescue` is
    /// tied to one too, but to one only the interpreter runs
    /// (`runtime::rescue_matched`): it needs no trace mode.
    pub const STEP: u32 = LINE;
    /// The calls of methods written in Rust (attribute and `Struct`
    /// accessors among them): trace mode level 1, with every native
    /// method entered through the traced stub
    /// (`Globals::set_native_trace`).
    pub const NATIVE: u32 = C_CALL | C_RETURN;
    /// Every event `TracePoint` has (`RUBY_EVENT_TRACEPOINT_ALL`).
    pub const SUPPORTED: u32 = CLASS
        | END
        | RAISE
        | RESCUE
        | THREAD_BEGIN
        | THREAD_END
        | FIBER_SWITCH
        | SCRIPT_COMPILED
        | FRAME
        | NATIVE
        | STEP;
}

/// `(flag, name)` of every `TracePoint` event, in CRuby's bit order.
const EVENT_NAMES: [(u32, &str); 15] = [
    (0x0001, "line"),
    (0x0002, "class"),
    (0x0004, "end"),
    (0x0008, "call"),
    (0x0010, "return"),
    (0x0020, "c_call"),
    (0x0040, "c_return"),
    (0x0080, "raise"),
    (0x0100, "b_call"),
    (0x0200, "b_return"),
    (0x0400, "thread_begin"),
    (0x0800, "thread_end"),
    (0x1000, "fiber_switch"),
    (0x2000, "script_compiled"),
    (0x4000, "rescue"),
];

/// One enabled `TracePoint`.
struct TraceHook {
    tp: Value,
    events: u32,
    proc: Value,
    /// `enable(target_thread:)`: the only thread it fires on.
    thread: Option<Value>,
    /// `enable(target:)`: the only code it fires in.
    target: Option<Target>,
}

///
/// `enable(target:, target_line:)`: a method or a block, with everything
/// written inside it, and possibly one line of it.
///
/// CRuby turns the events on in the target's iseqs alone. Here the hook
/// is on the table like any other and the frame of an event is compared
/// with this.
///
struct Target {
    source: SourceInfoRef,
    start: usize,
    end: usize,
    line: Option<u32>,
}

impl Target {
    fn covers(&self, info: &ISeqInfo) -> bool {
        Rc::ptr_eq(&self.source, &info.sourceinfo)
            && self.start <= info.loc.0
            && info.loc.1 <= self.end
    }

    /// Whether the event *arg* is one of this target's. *first_line* is
    /// the first line of the body it is raised in, when that is asked
    /// for ([`first_line_for`]).
    ///
    /// With a line, CRuby turns on the events of the instructions on
    /// that line: `:call` is on the first instruction of a body (not on
    /// the line it reports, which is that of the `def`), every other
    /// event on the instruction whose line it reports.
    fn matches(&self, store: &Store, arg: &TraceArg, first_line: Option<u32>) -> bool {
        let Some(iseq) = arg
            .frame
            .and_then(|frame| store[frame.lfp().func_id()].is_iseq())
        else {
            return false;
        };
        self.covers(&store[iseq])
            && self.line.is_none_or(|line| {
                if arg.event & (event::CALL | event::B_CALL) != 0 {
                    first_line == Some(line)
                } else {
                    arg.source.as_ref().map(|(_, l)| *l) == Some(line as usize)
                }
            })
    }
}

///
/// The enabled `TracePoint`s of the interpreter (`Globals::trace`).
///
/// `events` is the union of what they ask for: every place that raises an
/// event tests its bit there first, which is one load and a branch for a
/// program that traces nothing.
///
#[derive(Default)]
pub(crate) struct TraceHooks {
    pub(crate) events: u32,
    /// Most recently enabled first, the order CRuby calls them in.
    hooks: Vec<TraceHook>,
    /// Where the bodies stepped through so far (or looked into by
    /// `enable(target:)`) raise `:line` and `:rescue`.
    sites: TraceSites,
    /// How often `ObjectSpace.trace_object_allocations_start` has been
    /// called without its `_stop`.
    alloc_tracers: usize,
}

///
/// The [`TraceSite`]s of the iseqs trace mode has stepped through, in
/// instruction order.
///
/// Compiling a body records its `:rescue` sites only
/// (`ISeqInfo::rescue_sites`). Its `:line` sites are worked out here, the
/// first time an instruction of it is stepped through: the source is
/// parsed once more for the nodes prism gives the newline flag
/// ([`SourceLines`]), and each is tied to its first instruction in the
/// sourcemap. Kept once built: a body's bytecode does not change.
///
#[derive(Default)]
struct TraceSites {
    /// By the address of the `SourceInfo`, which the entry keeps alive.
    sources: HashMap<usize, (SourceInfoRef, Rc<SourceLines>)>,
    iseqs: HashMap<ISeqId, Rc<[TraceSite]>>,
}

impl TraceSites {
    fn of(&mut self, store: &Store, iseq: ISeqId) -> Rc<[TraceSite]> {
        if let Some(sites) = self.iseqs.get(&iseq) {
            return sites.clone();
        }
        let info = &store[iseq];
        let source = &info.sourceinfo;
        if source.untraced {
            return Rc::from([]);
        }
        let lines = self
            .sources
            .entry(Rc::as_ptr(source) as usize)
            .or_insert_with(|| {
                (
                    source.clone(),
                    Rc::new(SourceLines::new(source.code.as_bytes())),
                )
            })
            .1
            .clone();
        let func = &store[info.func_id()];
        // A script's body (a file, an `eval`) is all of its source, though
        // its own extent is that of its first statement.
        let extent = if func.is_toplevel() || info.is_eval || func.name() == Some(IdentId::_MAIN) {
            (0, source.code.len())
        } else {
            (info.loc.0, info.loc.1)
        };
        let sites: Rc<[TraceSite]> =
            Self::build(&lines, info, extent, func.is_method() || func.is_classdef()).into();
        self.iseqs.insert(iseq, sites.clone());
        sites
    }

    ///
    /// The sites of the body *info*, whose source has the nodes *src*:
    /// its `:line` sites ([`SourceLines::line_sites`]), the `Ret` of
    /// each `return` statement, and the clauses of its `rescue`s.
    ///
    /// *extent* is the first and the last byte of the body. *defined* is
    /// whether the body is one a statement of the enclosing body defines
    /// (`def`, `class`).
    ///
    fn build(
        src: &SourceLines,
        info: &ISeqInfo,
        extent: (usize, usize),
        defined: bool,
    ) -> Vec<TraceSite> {
        const RET: u8 = Opcode::Ret.u8();
        let line = |offset: usize| info.sourceinfo.get_line(&Loc(offset, offset)).max(0) as u32;
        let mut sites: Vec<_> = info
            .rare
            .rescue_sites
            .iter()
            .map(|&(idx, loc)| TraceSite {
                idx,
                line: info.sourceinfo.get_line(&loc).max(0) as u32,
                kind: TraceSiteKind::Rescue,
            })
            .collect();
        for (idx, loc) in info.sourcemap.iter().enumerate() {
            let opcode = info.get_pc(BcIndex::from(idx)).opcode();
            if opcode == RET && *loc != Loc::default() && src.is_return(*loc) {
                sites.push(TraceSite {
                    idx: idx as u32,
                    line: line(loc.0),
                    kind: TraceSiteKind::Return,
                });
            }
        }
        let ops = info.sourcemap.iter().enumerate().map(|(idx, loc)| {
            let op = match Opcode::from_u8(info.get_pc(BcIndex::from(idx)).opcode()) {
                Some(Opcode::LoopStart) => SiteOp::LoopStart,
                Some(Opcode::OptCase | Opcode::LoopEnd) => SiteOp::Skip,
                _ => SiteOp::Plain,
            };
            (op, *loc)
        });
        let detached: Vec<_> = (info.rare.detached.iter())
            .map(|&(start, end)| (start as usize, end as usize))
            .collect();
        sites.extend(
            src.line_sites(ops, extent, defined, &detached, line)
                .into_iter()
                .map(|(idx, line)| TraceSite {
                    idx,
                    line,
                    kind: TraceSiteKind::Line,
                }),
        );
        // In instruction order; a clause in front of its body's line.
        sites.sort_by_key(|site| {
            let order = match site.kind {
                TraceSiteKind::Rescue => 0,
                TraceSiteKind::Line => 1,
                TraceSiteKind::Return => 2,
            };
            (site.idx, order)
        });
        sites
    }
}

impl TraceHooks {
    pub(crate) fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        for hook in &self.hooks {
            hook.tp.mark(alloc);
            hook.proc.mark(alloc);
            if let Some(thread) = hook.thread {
                thread.mark(alloc);
            }
        }
    }

    fn is_enabled(&self, tp: Value) -> bool {
        self.hooks.iter().any(|h| h.tp.id() == tp.id())
    }

    fn update(&mut self) {
        self.events = self.hooks.iter().fold(0, |acc, h| acc | h.events);
    }

    /// The trace mode the enabled hooks need (`Store::trace_level`).
    fn level(&self) -> u8 {
        let level = if self.events & event::STEP != 0 {
            2
        } else if self.events & (event::FRAME | event::NATIVE) != 0 {
            1
        } else {
            0
        };
        if self.alloc_tracers != 0 {
            level | TRACE_ALLOC
        } else {
            level
        }
    }
}

///
/// Record where objects are allocated (`ObjectSpace.
/// trace_object_allocations_start`) until [`stop_alloc_trace`] has been
/// called as often.
///
pub(super) fn start_alloc_trace(vm: &mut Executor, globals: &mut Globals) {
    globals.trace.alloc_tracers += 1;
    if globals.trace.alloc_tracers != 1 {
        return;
    }
    globals.set_trace_level(vm.cfp(), globals.trace.level());
    let places = CODEGEN.with(|codegen| codegen.borrow_mut().fresh_alloc_places());
    alloc::ALLOC.with(|alloc| {
        let trace = &mut alloc.borrow_mut().trace;
        trace.get_or_insert_default().start(places, &globals.store);
    });
}

pub(super) fn stop_alloc_trace(vm: &mut Executor, globals: &mut Globals) {
    if globals.trace.alloc_tracers == 0 {
        return;
    }
    globals.trace.alloc_tracers -= 1;
    if globals.trace.alloc_tracers != 0 {
        return;
    }
    alloc::ALLOC.with(|alloc| {
        if let Some(trace) = &mut alloc.borrow_mut().trace {
            trace.stop();
        }
    });
    globals.set_trace_level(vm.cfp(), globals.trace.level());
}

///
/// What a running hook can ask its `TracePoint` about (`rb_trace_arg_t`).
///
/// The frame pointers are those of frames below the hook's own, which
/// stay where they are while it runs.
///
#[derive(Debug)]
pub(crate) struct TraceArg {
    event: u32,
    self_val: Value,
    /// The raised exception of a `:raise` / `:rescue`, the value of a
    /// `:return` / `:b_return`, the source of a `:script_compiled` (nil
    /// for a file).
    value: Value,
    /// Where the event happened: `#path` and `#lineno`.
    source: Option<(SourceInfoRef, usize)>,
    /// The frame the event happened in, native or Ruby: `#method_id`,
    /// `#callee_id` and `#defined_class`.
    frame: Option<Cfp>,
    /// The native method the event happened in when compiled code runs it
    /// without a frame (`Fiber.yield`): its name and the class it is
    /// defined in, which stand in for *frame*.
    inlined: Option<(IdentId, Value)>,
    /// The Ruby frame `#binding` captures: the frame above it (`None`
    /// when the event stopped that very frame), the frame, and its pc.
    site: Option<(Option<Cfp>, Cfp, BytecodePtr)>,
    /// The body a `:script_compiled` compiled: `#instruction_sequence`.
    script: Option<ISeqId>,
}

impl TraceArg {
    pub(crate) fn mark(&self, alloc: &mut alloc::Allocator<RValue>) {
        self.self_val.mark(alloc);
        self.value.mark(alloc);
    }

    /// An event with no frame of its own: `:thread_begin` / `:thread_end`
    /// (no source either) and `:class` / `:end`.
    fn frameless(event: u32, self_val: Value, source: Option<(SourceInfoRef, usize)>) -> Self {
        TraceArg {
            event,
            self_val,
            value: Value::nil(),
            source,
            frame: None,
            inlined: None,
            site: None,
            script: None,
        }
    }

    ///
    /// An event raised inside the native method whose frame is *frame*
    /// (`:script_compiled` in `eval` or `require`, `:fiber_switch` in
    /// `Fiber#resume`): the method is that one and the place is where the
    /// nearest Ruby frame called from, as for a `:raise` in a native
    /// method.
    ///
    fn native(globals: &Globals, event: u32, frame: Cfp, self_val: Value, value: Value) -> Self {
        let site = ruby_level_frame(globals, frame, None);
        let source = site.and_then(|(_, f, pc)| frame_source(globals, f, pc));
        TraceArg {
            event,
            self_val,
            value,
            source,
            frame: Some(frame),
            inlined: None,
            site: site.and_then(|(callee, f, pc)| Some((callee, f, pc?))),
            script: None,
        }
    }
}

pub(super) fn init(globals: &mut Globals, kernel: ClassId) {
    globals.define_builtin(
        kernel,
        builtin_sig("__tp_event_flag", TP_EVENT_FLAG_SIG).class_method(),
    );
    globals.define_builtin(
        kernel,
        builtin_sig("__tp_enable", TP_ENABLE_SIG).class_method(),
    );
    globals.define_builtin(
        kernel,
        builtin_sig("__tp_disable", TP_DISABLE_SIG).class_method(),
    );
    globals.define_builtin(
        kernel,
        builtin_sig("__tp_enabled", TP_ENABLED_SIG).class_method(),
    );
    globals.define_builtin_class_func(kernel, "__tp_attr", tp_attr, 1);
    globals.define_builtin_class_func(kernel, "__tp_allow_reentry", tp_allow_reentry, 0);
    globals.define_builtin_class_func(kernel, "__debug_frames", debug_frames, 0);
    globals.define_builtin(
        kernel,
        builtin_sig("set_trace_func", SET_TRACE_FUNC_SIG).module_function(),
    );
    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig("set_trace_func", THREAD_SET_TRACE_FUNC_SIG),
    );
    globals.define_builtin(
        THREAD_CLASS,
        builtin_sig("add_trace_func", THREAD_ADD_TRACE_FUNC_SIG),
    );
}

///
/// `set_trace_func` / `Thread#set_trace_func` / `Thread#add_trace_func`:
/// *handler* (nil: none) for the whole program or for *thread*, put on
/// `TracePoint`s by `TracePoint.__trace_func` (builtins/tracepoint.rb).
///
/// Written in Rust as they are in C in CRuby, so that the call that turns
/// a trace func on or off is a C call it sees.
///
fn trace_func(
    vm: &mut Executor,
    globals: &mut Globals,
    handler: Value,
    thread: Value,
    add: bool,
) -> Result<Value> {
    if !(handler.is_nil() && !add) && handler.is_proc().is_none() {
        return Err(MonorubyErr::typeerr("trace_func needs to be Proc"));
    }
    let class = vm.get_constant_checked(globals, OBJECT_CLASS, IdentId::get_id("TracePoint"))?;
    let was_traced = globals.store.native_traced();
    vm.invoke_method_inner(
        globals,
        IdentId::get_id("__trace_func"),
        class,
        &[handler, thread, Value::bool(add)],
        None,
        None,
    )?;
    // The first event a trace func sees is the return of the call that
    // set it, which was not entered through the traced stub.
    if !was_traced && globals.trace.events & event::C_RETURN != 0 && native_traced(vm, globals) {
        let arg = native_arg(globals, event::C_RETURN, vm.cfp(), handler);
        fire(vm, globals, arg)?;
    }
    Ok(handler)
}

#[monoruby_builtin]
fn set_trace_func(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    trace_func(vm, globals, arg0, Value::nil(), false)
}

#[monoruby_builtin]
fn thread_set_trace_func(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    trace_func(vm, globals, arg0, lfp.self_val(), false)
}

#[monoruby_builtin]
fn thread_add_trace_func(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    trace_func(vm, globals, arg0, lfp.self_val(), true)
}

/// `Kernel.__tp_event_flag(name)`: the bits of the event *name*
/// (`symbol2event_flag`), or nil for a name that is no event.
#[monoruby_builtin]
fn tp_event_flag(
    _: &mut Executor,
    _: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let Some(name) = arg0.try_symbol() else {
        return Ok(Value::nil());
    };
    let name = name.get_name();
    let flag = match name.as_str() {
        "a_call" => 0x0008 | 0x0100 | 0x0020,
        "a_return" => 0x0010 | 0x0200 | 0x0040,
        // `TracePoint.new` with no event: every event there is.
        "__all" => event::SUPPORTED,
        name => match EVENT_NAMES.iter().find(|(_, n)| *n == name) {
            Some((flag, _)) => *flag,
            None => return Ok(Value::nil()),
        },
    };
    Ok(Value::integer(flag as i64))
}

/// The names of the events in *events* this stage cannot deliver.
fn unsupported_names(events: u32) -> Vec<&'static str> {
    let rest = events & !event::SUPPORTED;
    let mut names: Vec<_> = EVENT_NAMES
        .iter()
        .filter(|(flag, _)| rest & flag != 0)
        .map(|(_, name)| *name)
        .collect();
    if rest & !0xffff != 0 {
        // `RUBY_INTERNAL_EVENT_*` (object allocation, GC) from the C API.
        names.push("internal events");
    }
    names
}

///
/// `Kernel.__tp_enable(tp, events, proc, thread, target, target_line,
/// target_iseq)`: put *tp* on the hook table. Answers whether it was there already (and then changes nothing).
///
/// A set of events with one this stage does not raise is refused rather
/// than traced in part: a tracer that asked for `:call` and is told
/// nothing has not been told the truth.
///
#[monoruby_builtin]
fn tp_enable(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    tp: Value,
    events: Value,
    proc_: Value,
    thread: Value,
    target: Value,
    target_line: Value,
    target_iseq: Value,
) -> Result<Value> {
    let events = events.try_fixnum().unwrap_or(0) as u32;
    if globals.trace.is_enabled(tp) {
        return Ok(Value::bool(true));
    }
    let unsupported = unsupported_names(events);
    if !unsupported.is_empty() {
        return Err(MonorubyErr::not_implemented_err(
            &globals.store,
            format!(
                "TracePoint events not supported yet: {}",
                unsupported.join(", ")
            ),
        ));
    }
    // The target is an object, or the id of the body behind a
    // `TracePoint::InstructionSequence`.
    let iseq = target_iseq
        .try_fixnum()
        .and_then(|id| super::iseq::iseq_of_id(globals, id));
    let (events, target) = if target.is_nil() && iseq.is_none() {
        (events, None)
    } else {
        let line = target_line.try_fixnum();
        let (events, target) = target_of(globals, target, iseq, events, line)?;
        (events, Some(target))
    };
    globals.trace.hooks.insert(
        0,
        TraceHook {
            tp,
            events,
            proc: proc_,
            thread: (!thread.is_nil()).then_some(thread),
            target,
        },
    );
    globals.trace.update();
    globals.set_trace_level(vm.cfp(), globals.trace.level());
    globals.set_native_trace(globals.trace.events & event::NATIVE != 0);
    Ok(Value::bool(false))
}

///
/// `enable(target: target, target_line: line)` of a `TracePoint` for
/// *events*: the [`Target`], and those of the events that something in
/// it raises. A `Method`, an `UnboundMethod` or a `Proc` written in Ruby
/// is a target, and so is any body *target_iseq* names (a
/// `TracePoint::InstructionSequence`, the script's own included);
/// `ArgumentError` when it would never fire.
///
fn target_of(
    globals: &mut Globals,
    target: Value,
    target_iseq: Option<ISeqId>,
    events: u32,
    line: Option<i64>,
) -> Result<(u32, Target)> {
    let (func_id, is_method) = if let Some(iseq) = target_iseq {
        (Some(globals.store[iseq].func_id()), false)
    } else if let Some(method) = target.is_method() {
        (Some(method.func_id()), true)
    } else if let Some(method) = target.is_umethod() {
        (Some(method.func_id()), true)
    } else if target.is_proc().is_some() {
        (Some(target.as_proc_inner().func_id()), false)
    } else {
        (None, false)
    };
    // A method made of a block (`define_method`) is that block.
    let func_id =
        func_id.map(|func_id| globals.store[func_id].proc_method_body().unwrap_or(func_id));
    let Some(iseq) = func_id.and_then(|func_id| globals.store[func_id].is_iseq()) else {
        return Err(MonorubyErr::argumenterr(
            "specified target is not supported",
        ));
    };
    let info = &globals.store[iseq];
    let target = Target {
        source: info.sourceinfo.clone(),
        start: info.loc.0,
        end: info.loc.1,
        // A line no code is on, a negative one included, matches nothing.
        line: line.map(|line| u32::try_from(line).unwrap_or(u32::MAX)),
    };
    let on_line = |line: u32| target.line.is_none_or(|l| l == line);
    // The bodies are what is looked at below, and one that waits for its
    // method's first call (`LazyBody`) is not there yet — nor are the
    // blocks and methods it defines, which is why this goes round.
    loop {
        let lazy = globals
            .store
            .iseqs_where(|info| info.is_lazy() && target.covers(info));
        if lazy.is_empty() {
            break;
        }
        for iseq in lazy {
            let func_id = globals.store[iseq].func_id();
            crate::bytecodegen::compile_lazy(globals, func_id)?;
        }
    }
    // What something in the target raises at all, and what it raises on
    // the line asked for.
    let mut present = 0;
    let mut raised = 0;
    for inner in globals.store.iseqs_where(|info| target.covers(info)) {
        let sites = globals.trace.sites.of(&globals.store, inner);
        let info = &globals.store[inner];
        let func = &globals.store[info.func_id()];
        let (call, ret) = if func.is_method() {
            (event::CALL, event::RETURN)
        } else if func.is_not_block() {
            (0, 0)
        } else if is_method && inner == iseq {
            (event::CALL | event::B_CALL, event::RETURN | event::B_RETURN)
        } else {
            (event::B_CALL, event::B_RETURN)
        };
        present |= call | ret;
        if target.line.is_none() || first_line_of(&sites).is_some_and(on_line) {
            raised |= call;
        }
        // A body runs off its end on the line it ends on.
        let last = info.sourceinfo.get_line(&Loc(info.loc.1, info.loc.1));
        if on_line(last.max(0) as u32) {
            raised |= ret;
        }
        for site in sites.iter() {
            let event = match site.kind {
                TraceSiteKind::Line => event::LINE,
                TraceSiteKind::Rescue => event::RESCUE,
                TraceSiteKind::Return => ret,
            };
            if on_line(site.line) {
                raised |= event;
            }
            present |= event & !event::LINE;
        }
    }
    // CRuby enables only the events of the target's instructions: a C
    // method's are not among them. Asking for them is no error, and
    // nothing is raised.
    present |= event::NATIVE;
    // CRuby counts the instructions it turns an event on for, and the
    // line picks among those of `:line` only: with another event that
    // the target has somewhere, a line nothing is on is accepted, and
    // nothing is raised.
    if events & (raised | present) == 0 {
        return Err(MonorubyErr::argumenterr("can not enable any hooks"));
    }
    Ok((events & raised, target))
}

/// The line of the first `:line` of a body.
fn first_line_of(sites: &[TraceSite]) -> Option<u32> {
    sites
        .iter()
        .find(|site| site.kind == TraceSiteKind::Line)
        .map(|site| site.line)
}

/// `Kernel.__tp_disable(tp)`: take *tp* off the hook table. Answers
/// whether it was there.
#[monoruby_builtin]
fn tp_disable(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    tp: Value,
) -> Result<Value> {
    let before = globals.trace.hooks.len();
    globals.trace.hooks.retain(|h| h.tp.id() != tp.id());
    globals.trace.update();
    globals.set_trace_level(vm.cfp(), globals.trace.level());
    globals.set_native_trace(globals.trace.events & event::NATIVE != 0);
    Ok(Value::bool(globals.trace.hooks.len() != before))
}

/// `Kernel.__tp_enabled(tp)`
#[monoruby_builtin]
fn tp_enabled(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    Ok(Value::bool(globals.trace.is_enabled(arg0)))
}

///
/// `Kernel.__tp_allow_reentry { }`: run the block with this context's
/// hooks armed again, although it is called from inside one
/// (`TracePoint.allow_reentry`).
///
#[monoruby_builtin]
fn tp_allow_reentry(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    if !vm.trace_active {
        return Err(MonorubyErr::runtimeerr("No need to allow reentrance."));
    }
    let bh = lfp.expect_block()?;
    vm.trace_active = false;
    let res = vm.invoke_block_once(globals, bh, &[]);
    vm.trace_active = true;
    res
}

///
/// `Kernel.__tp_attr(name)`: the attribute *name* of the event whose hook
/// is running, for the `TracePoint` accessors.
///
/// As in CRuby the event belongs to the execution context, not to one
/// `TracePoint`: any `TracePoint` object answers for it while a hook runs,
/// and none does outside (`access from outside`).
///
#[monoruby_builtin]
fn tp_attr(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let outside = || MonorubyErr::runtimeerr("access from outside");
    let name = lfp.arg(0).try_symbol().map(|s| s.get_name());
    // `:active`, for `#inspect`: the event, or nil outside a hook.
    let probe = name.as_deref() == Some("active");
    if !vm.trace_active {
        return if probe {
            Ok(Value::nil())
        } else {
            Err(outside())
        };
    }
    let arg = vm.trace_args.last().ok_or_else(outside)?;
    let unsupported = || MonorubyErr::runtimeerr("not supported by this event");
    Ok(match name.as_deref().unwrap_or("") {
        "event" | "active" => {
            let name = EVENT_NAMES
                .iter()
                .find(|(flag, _)| *flag == arg.event)
                .map_or("unknown", |(_, name)| *name);
            Value::symbol_from_str(name)
        }
        "self" => arg.self_val,
        "path" => match &arg.source {
            Some((source, _)) => crate::globals::source_path_fstring(source),
            None => Value::nil(),
        },
        "lineno" => Value::integer(arg.source.as_ref().map_or(0, |(_, line)| *line as i64)),
        "method_id" | "callee_id" if arg.inlined.is_some() => Value::symbol(arg.inlined.unwrap().0),
        "defined_class" if arg.inlined.is_some() => arg.inlined.unwrap().1,
        "method_id" => match arg
            .frame
            .and_then(|f| kernel::frame_method_names(&globals.store, f))
        {
            Some((name, _)) => Value::symbol(name),
            None => Value::nil(),
        },
        "callee_id" => match arg
            .frame
            .and_then(|f| kernel::frame_method_names(&globals.store, f))
        {
            Some((_, name)) => Value::symbol(name),
            None => Value::nil(),
        },
        "defined_class" => match arg.frame.and_then(|f| frame_defined_class(globals, f)) {
            Some(class) => class,
            None => Value::nil(),
        },
        "raised_exception" if arg.event & (event::RAISE | event::RESCUE) != 0 => arg.value,
        "return_value" if arg.event & (event::RETURN | event::B_RETURN | event::C_RETURN) != 0 => {
            arg.value
        }
        // CRuby answers nil for the two thread events and for a fiber
        // switch, which have no frame to take the parameters of, and
        // refuses for the others.
        "parameters"
            if arg.event & (event::THREAD_BEGIN | event::THREAD_END | event::FIBER_SWITCH) != 0 =>
        {
            Value::nil()
        }
        // Those of the method or the block entered or left, as
        // `Method#parameters` / `Proc#parameters` have them.
        "parameters" if arg.event & (event::FRAME | event::NATIVE) != 0 => match arg.frame {
            Some(frame) => {
                let lfp = frame.lfp();
                let func_id = lfp.func_id();
                // A block that runs as a method takes its arguments as
                // one.
                let is_lambda =
                    !globals.store[func_id].is_block_style() || lfp.meta().is_proc_method();
                super::proc::build_parameters(globals, func_id, is_lambda)
            }
            None => Value::nil(),
        },
        // CRuby hands a C method's events no binding: the method has no
        // Ruby frame to capture, and its caller is not where the event is.
        "binding" if arg.event & event::NATIVE != 0 => Value::nil(),
        "binding" => match arg.site {
            Some((callee, frame, pc)) => frame_binding(vm, globals, callee, frame, pc),
            None => Value::nil(),
        },
        // The String an `eval` compiled, nil for a file.
        "eval_script" if arg.event == event::SCRIPT_COMPILED => arg.value,
        // The id of the body compiled, which `builtins/tracepoint.rb`
        // hands out as a `TracePoint::InstructionSequence`.
        "instruction_sequence" if arg.event == event::SCRIPT_COMPILED => match arg.script {
            Some(iseq) => Value::integer(iseq.get() as i64),
            None => Value::nil(),
        },
        // An attribute the event does not have.
        _ => return Err(unsupported()),
    })
}

/// The class or module the method running in *frame* is defined in.
fn frame_defined_class(globals: &Globals, frame: Cfp) -> Option<Value> {
    let (name, _) = kernel::frame_method_names(&globals.store, frame)?;
    let method_lfp = if frame.lfp().meta().is_native() {
        frame.lfp()
    } else {
        frame.outermost_lfp()
    };
    let fid = method_lfp.func_id();
    let self_class = method_lfp.self_val().class();
    let owner = match globals
        .store
        .find_method_for_class(self_class, name, RefinementSetId::EMPTY)
    {
        Ok((found, _, owner)) if found == fid => owner,
        _ => *globals.store[fid].owner_class().first()?,
    };
    Some(globals.store.get_module(owner).as_val())
}

///
/// The nearest Ruby frame from *start* outward: the frame above it, the
/// frame, and the pc it is stopped at when that can be recovered.
///
/// A core method written in Ruby (`builtins/*.rb`) is a Ruby frame here,
/// whatever it is in CRuby: what is Ruby in monoruby is traced as Ruby
/// and what is Rust as C, by one rule (doc/tracepoint.md §3).
///
/// *pc* is the pc of *start* itself, known when the event stopped it.
///
fn ruby_level_frame(
    globals: &Globals,
    start: Cfp,
    pc: Option<BytecodePtr>,
) -> Option<(Option<Cfp>, Cfp, Option<BytecodePtr>)> {
    let mut callee: Option<Cfp> = None;
    let mut cfp = start;
    let mut pc = pc;
    loop {
        if !cfp.lfp().meta().is_native() && globals.store[cfp.lfp().func_id()].is_iseq().is_some() {
            let pc = pc.or_else(|| suspended_pc(globals, callee?, cfp));
            return Some((callee, cfp, pc));
        }
        callee = Some(cfp);
        pc = None;
        cfp = cfp.prev()?;
    }
}

/// `(source, line)` of *frame* stopped at *pc* (its first line without one).
fn frame_source(
    globals: &Globals,
    frame: Cfp,
    pc: Option<BytecodePtr>,
) -> Option<(SourceInfoRef, usize)> {
    let iseq = globals.store[frame.lfp().func_id()].is_iseq()?;
    let info = &globals.store[iseq];
    let loc = match pc {
        Some(pc) => info.sourcemap[info.get_pc_index(Some(pc)).to_usize()],
        None => info.loc,
    };
    Some((
        info.sourceinfo.clone(),
        info.sourceinfo.get_line(&loc) as usize,
    ))
}

///
/// A `Binding` on the Ruby frame *frame*, stopped at *pc* in the call
/// that pushed *callee* (`None`: the running event stopped it), or nil
/// where the frame cannot be captured in place.
///
/// A `Binding` moves the frame to the heap, and what runs in the frame
/// afterwards has to follow it there. That holds for
///
/// - the frame an event stopped (`handle_error` reloads it),
/// - a frame the interpreter suspended at a call instruction, and
/// - a compiled frame suspended at a call site, which is converted to an
///   interpreter frame here, as for `Kernel#binding` reached through a
///   call the JIT did not know to be one.
///
/// It does not hold for a frame inside a runtime helper that called Ruby
/// through an invoker (an operator, `[]`, a string interpolation), in
/// either tier: such a frame answers nil, as a C frame does.
///
pub(crate) fn frame_binding(
    vm: &mut Executor,
    globals: &mut Globals,
    callee: Option<Cfp>,
    frame: Cfp,
    pc: BytecodePtr,
) -> Value {
    if let Some(callee) = callee
        && !CODEGEN.with(|codegen| codegen.borrow_mut().convert_caller_for_capture(callee))
    {
        return Value::nil();
    }
    // Code eval'd against the Binding can reach raw parameter slots on
    // the captured frame's outer chain (`Kernel#binding`), and the frame
    // an event stopped may itself be one that keeps its rest and keyword
    // rest unbuilt (`ParamsInfo::forwards`): `tp.binding` in the `:call`
    // of a delegator reads them by name.
    crate::codegen::runtime::materialize_lazy_forwarding(globals, callee.unwrap_or(frame));
    let binding = Binding::from_outer(frame.lfp(), pc);
    vm.rekey_promoted_deferrals();
    // As `Kernel#binding`: the frame's `&blk` must be readable through
    // the Binding after the frame is gone.
    vm.materialize_escaped_block_handlers(globals, binding.outer_lfp(), pc);
    binding.as_val()
}

/// Where a backtrace taken in a hook shows the frame the event stopped
/// (`fire`).
enum HookFrameSite {
    /// The pc of the instruction it stopped at.
    Pc(usize),
    /// A line no instruction need be on.
    Line(crate::executor::HookSite),
}

/// Whether *pc* is the first instruction of *cfp*'s body: where
/// `trace_enter` leaves a body that has no line of its own (`def m; end`),
/// whose `:call` stands at the `def`'s line. The pc carries none.
fn at_entry(globals: &Globals, cfp: Cfp, pc: BytecodePtr) -> bool {
    globals.store[cfp.lfp().func_id()]
        .is_iseq()
        .is_some_and(|iseq| globals.store[iseq].get_pc(BcIndex::from(0)) == pc)
}

///
/// Call the hooks of *event*.
///
/// The caller has tested `globals.trace.events`. Nothing is called from
/// inside a hook of the same context (`TracePoint.allow_reentry` aside),
/// and `$!` is the hooks' own business: it is put back as it was.
///
fn fire(vm: &mut Executor, globals: &mut Globals, arg: TraceArg) -> Result<()> {
    if vm.trace_active {
        return Ok(());
    }
    let event = arg.event;
    let filtered = globals.trace.hooks.iter().any(|h| h.thread.is_some());
    let current = filtered.then(|| crate::scheduler::current_thread(vm).as_val().id());
    let lined = |h: &TraceHook| h.target.as_ref().is_some_and(|t| t.line.is_some());
    let first_line =
        if event & (event::CALL | event::B_CALL) != 0 && globals.trace.hooks.iter().any(lined) {
            arg.frame
                .and_then(|frame| globals.store[frame.lfp().func_id()].is_iseq())
                .and_then(|iseq| first_line_of(&globals.trace.sites.of(&globals.store, iseq)))
        } else {
            None
        };
    let mut hooks: smallvec::SmallVec<[(Value, Value, bool); 4]> = globals
        .trace
        .hooks
        .iter()
        .filter(|h| h.events & event != 0)
        .filter(|h| h.thread.is_none_or(|t| Some(t.id()) == current))
        .filter(|h| {
            h.target
                .as_ref()
                .is_none_or(|target| target.matches(&globals.store, &arg, first_line))
        })
        .map(|h| (h.tp, h.proc, h.target.is_some()))
        .collect();
    // CRuby runs the hooks of the whole program before those of a target.
    hooks.sort_by_key(|(_, _, targeted)| *targeted);
    if hooks.is_empty() {
        return Ok(());
    }
    // A hook can disable any of them, itself included, and so drop the
    // table's reference to what is still to run.
    let temp = vm.temp_len();
    for (tp, proc, _) in &hooks {
        vm.temp_push(*tp);
        vm.temp_push(*proc);
    }
    // Where a backtrace taken in the hook shows the frame the event
    // stopped. Without this the frame would have no line of its own
    // there: the hook's block is pushed by an invoker, which leaves no pc
    // under it.
    //
    // As a rule that is the instruction the frame stopped at, left under
    // the block as a send leaves its pc (`Executor::at_site_pc`).
    // `:return` / `:b_return` are on the line the body ends on, and
    // `:rescue` on its clause's, which no instruction need be on: that
    // line travels as a hook site instead (`Executor::with_hook_site`),
    // as a `method_added`'s does.
    let site = match (&arg.site, &arg.source) {
        (Some((None, cfp, pc)), Some((source, line)))
            if *cfp == vm.cfp()
                && (event & (event::RETURN | event::B_RETURN | event::RESCUE) != 0
                    || at_entry(globals, *cfp, *pc)) =>
        {
            Some(HookFrameSite::Line(crate::executor::HookSite::Line(
                source.clone(),
                *line as i64,
            )))
        }
        (Some((None, cfp, pc)), _) if *cfp == vm.cfp() => {
            Some(HookFrameSite::Pc(pc.as_ptr() as usize))
        }
        _ => None,
    };
    vm.trace_args.push(arg);
    vm.trace_active = true;
    let errinfo = vm.errinfo();
    let mut res = Ok(());
    for (i, (tp, proc, _)) in hooks.into_iter().enumerate() {
        if i != 0 && !globals.trace.is_enabled(tp) {
            continue;
        }
        let mut run = |vm: &mut Executor| vm.invoke_proc(globals, proc.as_proc_inner(), &[tp]);
        let res_hook = match &site {
            Some(HookFrameSite::Pc(pc)) => vm.at_site_pc(*pc, run),
            Some(HookFrameSite::Line(line)) => vm.with_hook_site(line.clone(), run),
            None => run(vm),
        };
        if let Err(mut err) = res_hook {
            // Raised with the hooks off: it is not announced once it is
            // outside either.
            err.raise_traced = true;
            res = Err(err);
            break;
        }
    }
    vm.set_errinfo(errinfo);
    vm.trace_active = false;
    vm.trace_args.pop();
    vm.temp_clear(temp);
    res
}

///
/// `:raise`, from `handle_error` on the first frame the pending exception
/// reaches (the current one), stopped at *pc* when it is a Ruby frame.
///
/// The exception object has to exist for the hook to be handed it, so the
/// pending error is turned into one here and goes on as a re-raise of
/// that object. Its backtrace is still being collected as it unwinds: the
/// hook sees one completed from the frames above, and the object gets its
/// real one where it is caught, as without a hook.
///
/// Answers whether a hook raised: that exception is then the pending one.
///
pub(crate) fn raise(vm: &mut Executor, globals: &mut Globals, pc: Option<BytecodePtr>) -> bool {
    {
        let err = vm.exception().unwrap();
        if err.raise_traced || !err.is_traced() || err.is_fatal() || err.is_would_block_interrupt()
        {
            return false;
        }
    }
    let frame = vm.cfp();
    let site = ruby_level_frame(globals, frame, pc);
    // A native frame entered from a runtime helper rather than from a
    // call instruction does not know its call site: leave the event to
    // the Ruby frame below, which is stopped at a known pc.
    if pc.is_none() && !matches!(site, Some((_, _, Some(_)))) {
        return false;
    }
    let saved_trace = vm.exception().unwrap().trace.clone();
    let explicit_cause = vm.exception().unwrap().explicit_cause;
    let had_trace = vm
        .exception()
        .unwrap()
        .original
        .and_then(|o| o.is_exception().map(|ex| !ex.trace.is_empty()))
        .unwrap_or(false);
    vm.complete_backtrace_for_rescue(&globals.store);
    let mut ex = vm.take_ex_obj(globals);
    let Some(inner) = ex.is_exception() else {
        // Not an exception object: nothing a hook could be handed.
        return false;
    };
    let mut err = MonorubyErr::new_from_exception(inner).with_original(ex);
    err.trace = saved_trace;
    err.explicit_cause = explicit_cause;
    err.raise_traced = true;
    vm.set_error(err);
    let bt_id = IdentId::get_id("/backtrace");
    let had_backtrace = globals.store.get_ivar(ex, bt_id).is_some();

    let source = site.and_then(|(_, f, pc)| frame_source(globals, f, pc));
    let arg = TraceArg {
        event: event::RAISE,
        self_val: frame.lfp().self_val(),
        value: ex,
        source,
        frame: Some(frame),
        inlined: None,
        site: site.and_then(|(callee, f, pc)| Some((callee, f, pc?))),
        script: None,
    };
    let res = vm.with_pending_error_held(|vm| fire(vm, globals, arg));
    if !had_trace && let Some(inner) = ex.is_exception_mut() {
        inner.trace.clear();
        // What a hook's `#backtrace` memoized is the provisional one.
        if !had_backtrace && globals.store.get_ivar(ex, bt_id).is_some() {
            let _ = globals.store.remove_ivar(ex, bt_id);
        }
    }
    match res {
        Ok(()) => false,
        Err(err) => {
            vm.discard_error();
            vm.set_error(err);
            true
        }
    }
}

/// Whether a native frame takes no `:raise` of its own: the raise
/// machinery and the invocation trampolines, which CRuby runs without a
/// frame. The event goes to the frame that called them.
fn raise_passes_through(globals: &Globals, func_id: FuncId) -> bool {
    kernel::is_transparent_native_frame(globals, func_id)
        || kernel::is_raise_like(globals, func_id)
}

///
/// `:raise` for the exception leaving the native method *func_id*, whose
/// frame is the current one and has just put its entry on the backtrace
/// (`kernel::push_builtin_trace`): an exception no frame has announced
/// yet is announced here, in the native frame, as CRuby announces it in
/// the C frame. The caller has tested `globals.trace.events`.
///
/// Every `#[monoruby_builtin]` trampoline's error path ends in this when
/// `:raise` is traced.
///
#[cold]
#[inline(never)]
pub(crate) fn builtin_raised(vm: &mut Executor, globals: &mut Globals, func_id: FuncId) {
    // As for :c_call and :c_return, an internal primitive belongs to
    // the Ruby method that called it. Let that frame announce the raise.
    if !raise_passes_through(globals, func_id)
        && !kernel::is_hidden_builtin_helper(globals, vm.cfp())
        && raise(vm, globals, None)
    {
        // A hook raised: that exception leaves this frame instead.
        let mut err = vm.take_error();
        kernel::push_builtin_trace(vm, globals, &mut err, func_id);
        vm.set_error(err);
    }
}

//
// Trace mode: the events of the ordinary execution path. The interpreter
// calls these from its trace-mode handlers (`Codegen::set_trace_level`)
// and from `handle_error`; no compiled frame runs while the mode is on.
//

/// An event of the Ruby frame *cfp*, stopped at *pc*.
fn frame_arg(
    globals: &Globals,
    event: u32,
    cfp: Cfp,
    pc: BytecodePtr,
    line: usize,
    value: Value,
) -> TraceArg {
    let lfp = cfp.lfp();
    let source = globals.store[lfp.func_id()]
        .is_iseq()
        .map(|iseq| (globals.store[iseq].sourceinfo.clone(), line));
    TraceArg {
        event,
        self_val: lfp.self_val(),
        value,
        source,
        frame: Some(cfp),
        inlined: None,
        site: Some((None, cfp, pc)),
        script: None,
    }
}

/// What entering or leaving the frame *cfp* raises: `(method event,
/// block event)` out of *call* (`CALL | B_CALL` or `RETURN | B_RETURN`).
///
/// A method raises the first, a block the second, and a block running
/// as a method (`define_method`) both, the block's inside the method's.
/// A class body has `:class` / `:end`, and a script or an `eval` nothing.
/// Neither has a frame of the runtime's own `TracePoint`.
fn frame_events(globals: &Globals, cfp: Cfp, call: u32) -> (u32, u32) {
    let lfp = cfp.lfp();
    let func = &globals.store[lfp.func_id()];
    let method = call & (event::CALL | event::RETURN);
    let block = call & (event::B_CALL | event::B_RETURN);
    if func
        .is_iseq()
        .is_some_and(|iseq| globals.store[iseq].sourceinfo.untraced)
    {
        (0, 0)
    } else if func.is_method() {
        (method, 0)
    } else if !func.is_not_block() {
        if lfp.meta().is_proc_method() {
            (method, block)
        } else {
            (0, block)
        }
    } else {
        (0, 0)
    }
}

fn hook_result(vm: &mut Executor, res: Result<()>) -> Option<Value> {
    match res {
        Ok(()) => Some(Value::nil()),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

///
/// Trace mode's `Init`, once the frame is set up: `:call` / `:b_call`,
/// at the line the method or the block starts on.
///
pub(crate) extern "C" fn trace_enter(
    vm: &mut Executor,
    globals: &mut Globals,
    _pc: BytecodePtr,
) -> Option<Value> {
    if vm.trace_active {
        return Some(Value::nil());
    }
    // A new frame, though it may be where the last one was (a block a
    // Rust method calls again and again).
    vm.trace_prev = None;
    let cfp = vm.cfp();
    let (method, block) = frame_events(globals, cfp, event::CALL | event::B_CALL);
    let events = globals.trace.events;
    if (method | block) & events == 0 {
        return Some(Value::nil());
    }
    let Some(iseq) = globals.store[cfp.lfp().func_id()].is_iseq() else {
        return Some(Value::nil());
    };
    let info = &globals.store[iseq];
    let line = info.sourceinfo.get_line(&info.loc) as usize;
    // The frame stands at the first line of its body (CRuby's pc is on
    // the first instruction past the prologue), for a backtrace or the
    // Binding of a hook: not at `Init`, which carries the `def`'s line.
    // A body with no line (`def m; end`) stands at that line, as on CRuby.
    let pc = globals
        .trace
        .sites
        .of(&globals.store, iseq)
        .iter()
        .find(|site| site.kind == TraceSiteKind::Line)
        .map(|site| globals.store[iseq].get_pc(BcIndex::from(site.idx as usize)))
        .unwrap_or_else(|| globals.store[iseq].get_pc(BcIndex::from(0)));
    let res = (|| {
        for event in [method, block] {
            if event & events != 0 {
                let arg = frame_arg(globals, event, cfp, pc, line, Value::nil());
                fire(vm, globals, arg)?;
            }
        }
        Ok(())
    })();
    hook_result(vm, res)
}

///
/// Trace mode's stub in front of the instruction at *pc*: its `:line`,
/// and `:return` / `:b_return` when it is the `Ret` of the frame.
///
pub(crate) extern "C" fn trace_step(
    vm: &mut Executor,
    globals: &mut Globals,
    pc: BytecodePtr,
) -> Option<Value> {
    if vm.trace_active {
        return Some(Value::nil());
    }
    let res = step(vm, globals, pc);
    hook_result(vm, res)
}

fn step(vm: &mut Executor, globals: &mut Globals, pc: BytecodePtr) -> Result<()> {
    const LOOP_START: u8 = Opcode::LoopStart.u8();
    const RET: u8 = Opcode::Ret.u8();
    let cfp = vm.cfp();
    let prev = vm.trace_prev.replace((cfp, pc));
    let Some(iseq) = globals.store[cfp.lfp().func_id()].is_iseq() else {
        return Ok(());
    };
    let opcode = pc.opcode();
    let idx = globals.store[iseq].get_pc_index(Some(pc)).to_usize() as u32;
    let sites = globals.trace.sites.of(&globals.store, iseq);
    let first = sites.partition_point(|site| site.idx < idx);
    let mut return_line = None;
    for site in sites[first..].iter().take_while(|site| site.idx == idx) {
        match site.kind {
            TraceSiteKind::Line => {
                // A loop announces its line as it is entered. Its first
                // instruction is also where every turn starts over: not
                // when reached from further down the same frame.
                if opcode == LOOP_START
                    && prev.is_some_and(|(frame, from)| frame == cfp && from > pc)
                {
                    continue;
                }
            }
            // Raised by the clause's match (`rescued`).
            TraceSiteKind::Rescue => continue,
            TraceSiteKind::Return => {
                return_line = Some(site.line as usize);
                continue;
            }
        }
        if globals.trace.events & event::LINE != 0 {
            let arg = frame_arg(
                globals,
                event::LINE,
                cfp,
                pc,
                site.line as usize,
                Value::nil(),
            );
            fire(vm, globals, arg)?;
        }
    }
    if opcode == RET {
        let (method, block) = frame_events(globals, cfp, event::RETURN | event::B_RETURN);
        if (method | block) & globals.trace.events != 0 {
            // A body that runs off its end returns on the line it ends on.
            let line = return_line.unwrap_or_else(|| {
                let info = &globals.store[iseq];
                info.sourceinfo.get_line(&Loc(info.loc.1, info.loc.1)) as usize
            });
            // `Ret`'s operand, the slot of the value.
            let slot = SlotId((pc.op1() >> 32) as u16);
            let value = cfp.lfp().register(slot).unwrap_or_default();
            for event in [block, method] {
                if event & globals.trace.events != 0 {
                    let arg = frame_arg(globals, event, cfp, pc, line, value);
                    fire(vm, globals, arg)?;
                }
            }
        }
    }
    Ok(())
}

//
// `:c_call` / `:c_return`. While a hook asks for either, every method
// written in Rust is entered through one traced stub
// (`Codegen::native_trace_stub`, installed by `Globals::set_native_trace`):
// it calls `native_enter` with the native frame pushed, the method's own
// entry, then `native_leave` with what it answered.
//

///
/// Whether the native method of the current frame raises `:c_call` /
/// `:c_return`.
///
/// Not when a hook is running, nor for what CRuby calls without a frame
/// of its own (`send`, `Proc#call`: the target is what is called), nor
/// for a `__` helper of `builtins/*.rb` (a `Primitive`, or a step of a
/// method that is C in CRuby), nor for a call made by the runtime's own
/// `TracePoint` (`# monoruby-untraced`).
///
fn native_traced(vm: &Executor, globals: &Globals) -> bool {
    if vm.trace_active {
        return false;
    }
    let cfp = vm.cfp();
    let func_id = cfp.lfp().func_id();
    if globals.store.is_object_send(func_id) {
        return false;
    }
    let info = &globals.store[func_id];
    if info.owner_class().first() == Some(&PROC_CLASS)
        && let Some(name) = info.name()
        && name
            .with_utf8_name(|name| matches!(name, "call" | "===" | "yield" | "[]" | "()"))
            .unwrap_or(false)
    {
        return false;
    }
    if kernel::is_hidden_builtin_helper(globals, cfp) {
        return false;
    }
    !cfp.prev().is_some_and(|caller| {
        globals.store[caller.lfp().func_id()]
            .is_iseq()
            .is_some_and(|iseq| globals.store[iseq].sourceinfo.untraced)
    })
}

/// The `:c_call` / `:c_return` of the native frame *cfp*: the method is
/// that one, the place where the nearest Ruby frame called from.
fn native_arg(globals: &Globals, event: u32, cfp: Cfp, value: Value) -> TraceArg {
    TraceArg::native(globals, event, cfp, cfp.lfp().self_val(), value)
}

///
/// The traced stub's way in, with the frame of the native method pushed
/// (*lfp* is its frame): `:c_call`, then the method's own entry for the
/// stub to call, or 0 when a hook raised (the error is pending).
///
pub(crate) extern "C" fn native_enter(vm: &mut Executor, globals: &mut Globals, lfp: Lfp) -> u64 {
    let entry = globals.store.native_trace_entry(lfp.func_id());
    if globals.trace.events & event::C_CALL != 0 && native_traced(vm, globals) {
        debug_assert_eq!(vm.cfp().lfp(), lfp);
        let arg = native_arg(globals, event::C_CALL, vm.cfp(), Value::nil());
        if let Err(err) = fire(vm, globals, arg) {
            vm.set_error(err);
            return 0;
        }
    }
    entry.as_ptr() as u64
}

///
/// The traced stub's way out: `:c_return` with *result*, what the native
/// method answered (`None`: it raised, and the error is pending; CRuby
/// raises `:c_return` then too, with a nil value, as the frame unwinds).
/// Answers what the stub returns: a hook's exception replaces the result.
///
pub(crate) extern "C" fn native_leave(
    vm: &mut Executor,
    globals: &mut Globals,
    _lfp: Lfp,
    result: Option<Value>,
) -> Option<Value> {
    if globals.trace.events & event::C_RETURN == 0 || !native_traced(vm, globals) {
        return result;
    }
    let cfp = vm.cfp();
    match result {
        Some(value) => {
            let arg = native_arg(globals, event::C_RETURN, cfp, value);
            match fire(vm, globals, arg) {
                Ok(()) => Some(value),
                Err(err) => {
                    vm.set_error(err);
                    None
                }
            }
        }
        None => {
            let arg = native_arg(globals, event::C_RETURN, cfp, Value::nil());
            if let Err(err) = vm.with_pending_error_held(|vm| fire(vm, globals, arg)) {
                vm.discard_error();
                vm.set_error(err);
            }
            None
        }
    }
}

///
/// `:rescue`: a `rescue` clause of the running frame has matched
/// *exception*, at the match instruction *pc*. The caller has tested
/// `globals.trace.events`.
///
/// Unlike the other events tied to an instruction this one is raised in
/// trace mode and out of it alike, since the matches of a clause are
/// instructions compiled code never runs (`runtime::rescue_matched`).
/// The clause is the one whose body comes next: the first of the
/// iseq's `rescue_sites` past the match.
///
pub(crate) fn rescued(
    vm: &mut Executor,
    globals: &mut Globals,
    pc: BytecodePtr,
    exception: Value,
) -> Result<()> {
    if vm.trace_active {
        return Ok(());
    }
    let cfp = vm.cfp();
    let Some(iseq) = globals.store[cfp.lfp().func_id()].is_iseq() else {
        return Ok(());
    };
    let info = &globals.store[iseq];
    let idx = info.get_pc_index(Some(pc)).to_usize() as u32;
    let sites = &info.rare.rescue_sites;
    let site = sites.get(sites.partition_point(|&(site, _)| site <= idx));
    // Not in the runtime's own `TracePoint` code.
    let Some(&(_, loc)) = site.filter(|_| !info.sourceinfo.untraced) else {
        return Ok(());
    };
    let line = info.sourceinfo.get_line(&loc).max(0) as usize;
    let arg = frame_arg(globals, event::RESCUE, cfp, pc, line, exception);
    fire(vm, globals, arg)
}

///
/// `:return` / `:b_return` for the Ruby frame `handle_error` is about to
/// leave at *pc*: with *value*, the answer of a `return` that has reached
/// its method, or unwinding with the pending exception or non-local exit
/// (`None`: the value is nil, but for the block a `break` was written
/// in, which returns what it breaks with). The caller has tested
/// `globals.trace.events`.
///
/// A hook that raises replaces what the frame is left with: `Err` then
/// says that the frame is unwinding with that exception.
///
pub(crate) fn frame_left(
    vm: &mut Executor,
    globals: &mut Globals,
    pc: BytecodePtr,
    value: Option<Value>,
) -> std::result::Result<(), ()> {
    if vm.trace_active {
        return Ok(());
    }
    let cfp = vm.cfp();
    let func_id = cfp.lfp().func_id();
    let Some(iseq) = globals.store[func_id].is_iseq() else {
        return Ok(());
    };
    let (method, block) = frame_events(globals, cfp, event::RETURN | event::B_RETURN);
    if (method | block) & globals.trace.events == 0 {
        return Ok(());
    }
    let info = &globals.store[iseq];
    let loc = info.sourcemap[info.get_pc_index(Some(pc)).to_usize()];
    let line = info.sourceinfo.get_line(&loc) as usize;
    let unwinding = value.is_none();
    let value = value.unwrap_or_else(|| match vm.exception().map(|err| err.kind()) {
        Some(MonorubyErrKind::BlockBreak(val, block_fid, _)) if *block_fid == func_id => *val,
        _ => Value::nil(),
    });
    let mut res = Ok(());
    for event in [block, method] {
        if event & globals.trace.events != 0 && res.is_ok() {
            let arg = frame_arg(globals, event, cfp, pc, line, value);
            res = if unwinding {
                vm.with_pending_error_held(|vm| fire(vm, globals, arg))
            } else {
                fire(vm, globals, arg)
            };
        }
    }
    res.map_err(|err| {
        if unwinding {
            vm.discard_error();
        }
        vm.set_error(err);
    })
}

///
/// `:class`, as a class or module body is entered. *func_id* is the body.
///
pub(crate) fn class_begin(
    vm: &mut Executor,
    globals: &mut Globals,
    func_id: FuncId,
    self_val: Value,
) -> Result<()> {
    let source = globals.store[func_id].is_iseq().map(|iseq| {
        let info = &globals.store[iseq];
        (
            info.sourceinfo.clone(),
            info.sourceinfo.get_line(&info.loc) as usize,
        )
    });
    fire(
        vm,
        globals,
        TraceArg::frameless(event::CLASS, self_val, source),
    )
}

///
/// `:end`, as a class or module body is left: at its `end`, or, when it
/// is *unwinding* with the pending exception, at the line that exception
/// left it from (the line of `class` for a body that never ran).
///
pub(crate) fn class_end(
    vm: &mut Executor,
    globals: &mut Globals,
    func_id: FuncId,
    self_val: Value,
    unwinding: bool,
) -> Result<()> {
    let left_at = if unwinding {
        // The body's own entry in the backtrace collected so far.
        vm.exception().and_then(|err| {
            err.trace.iter().rev().find_map(|(loc, fid, _)| {
                (*fid == Some(func_id)).then_some(())?;
                loc.as_ref().map(|(loc, _)| *loc)
            })
        })
    } else {
        None
    };
    let source = globals.store[func_id].is_iseq().map(|iseq| {
        let info = &globals.store[iseq];
        let loc = match left_at {
            Some(loc) => loc,
            None if unwinding => info.loc,
            None => crate::ast::Loc(info.loc.1, info.loc.1),
        };
        (
            info.sourceinfo.clone(),
            info.sourceinfo.get_line(&loc) as usize,
        )
    });
    let arg = TraceArg::frameless(event::END, self_val, source);
    if unwinding {
        vm.with_pending_error_held(|vm| fire(vm, globals, arg))
    } else {
        fire(vm, globals, arg)
    }
}

///
/// What `#eval_script` answers for the `eval` of *code*, whose source is
/// *bytes*: `None` when no hook asks for `:script_compiled`, which is all
/// an untraced `eval` pays.
///
/// Taken before the source is compiled (the compiler consumes it) and
/// handed to [`script_compiled`] afterwards.
///
#[inline]
pub(crate) fn eval_script(globals: &Globals, code: Value, bytes: &[u8]) -> Option<Value> {
    if globals.trace.events & event::SCRIPT_COMPILED == 0 {
        return None;
    }
    Some(if code.is_rstring_inner().is_some() {
        code
    } else {
        // What `#to_str` answered.
        Value::string_from_vec(bytes.to_vec())
    })
}

///
/// `:script_compiled`: *script* (the String of an `eval`, nil for a file)
/// has been compiled into the body *compiled* and is about to run. The caller has tested
/// `globals.trace.events`.
///
/// Raised in the native method that compiled it, whose frame is the
/// current one: `eval`, `instance_eval`, `class_eval`, `require`, `load`.
/// A file loaded with no such frame (an autoload from a Ruby frame) is
/// reported in the frame that needed it.
///
#[cold]
#[inline(never)]
pub(crate) fn script_compiled(
    vm: &mut Executor,
    globals: &mut Globals,
    script: Value,
    compiled: Option<FuncId>,
) -> Result<()> {
    let Some(frame) = vm.try_cfp() else {
        return Ok(());
    };
    let self_val = frame.lfp().self_val();
    let arg = TraceArg {
        script: compiled.and_then(|fid| globals.store[fid].is_iseq()),
        ..TraceArg::native(globals, event::SCRIPT_COMPILED, frame, self_val, script)
    };
    fire(vm, globals, arg)
}

///
/// `:fiber_switch`, in the fiber switched to, right after the switch:
/// *res* is what the switch brought, which the hooks run in front of (an
/// exception it relays is raised after them, as in CRuby's
/// `fiber_switch`). The caller has tested `globals.trace.events`.
///
/// The fiber is inside the method it switched away in (`Fiber#resume`,
/// `Fiber.yield`, `Fiber#transfer`, ...), whose frame is the current
/// one. *inlined* is the call site (the body it is in and its pc) of a
/// `Fiber.yield` that compiled code ran without a frame: the event is then given the same method and
/// place as the interpreter's, and no `#binding`, since the compiled
/// frame cannot be captured from inside the yield.
///
/// A hook that raises replaces what the switch brought.
///
#[cold]
#[inline(never)]
pub(crate) fn fiber_switched(
    vm: &mut Executor,
    globals: &mut Globals,
    res: Result<Value>,
    inlined: Option<(ISeqId, BytecodePtr)>,
) -> Result<Value> {
    let thread = crate::scheduler::current_thread(vm).as_val();
    let arg = match (vm.try_cfp(), inlined) {
        (None, _) => TraceArg::frameless(event::FIBER_SWITCH, thread, None),
        (Some(frame), None) => {
            let mut arg =
                TraceArg::native(globals, event::FIBER_SWITCH, frame, thread, Value::nil());
            if frame.lfp().func_id() == YIELDER_FUNCID {
                // The fiber of an external enumeration, back in the block
                // that hands a value to `Enumerator#next`: CRuby reports
                // that method.
                let owner = globals.store.get_module(ENUMERATOR_CLASS).as_val();
                arg.inlined = Some((IdentId::get_id("next"), owner));
            }
            arg
        }
        (Some(_), Some((iseq, pc))) => {
            let info = &globals.store[iseq];
            let loc = info.sourcemap[info.get_pc_index(Some(pc)).to_usize()];
            let line = info.sourceinfo.get_line(&loc) as usize;
            let source = Some((info.sourceinfo.clone(), line));
            let fiber = globals.store.get_module(FIBER_CLASS).as_val();
            let owner = globals.store.get_module(fiber.class()).as_val();
            TraceArg {
                inlined: Some((IdentId::get_id("yield"), owner)),
                ..TraceArg::frameless(event::FIBER_SWITCH, thread, source)
            }
        }
    };
    match res {
        Ok(val) => {
            let temp = vm.temp_len();
            vm.temp_push(val);
            let res = fire(vm, globals, arg);
            vm.temp_clear(temp);
            res.map(|()| val)
        }
        Err(err) => {
            vm.set_error(err);
            let res = vm.with_pending_error_held(|vm| fire(vm, globals, arg));
            let err = vm.take_error();
            res.and(Err(err))
        }
    }
}

///
/// `:fiber_switch` of a fiber that is starting, called by the fiber
/// invokers on the new fiber's stack before its body has a frame
/// (`Invokers::fiber_traced`). Null when a hook raised: the exception is
/// pending on the fiber and ends it.
///
pub(crate) extern "C" fn fiber_started(vm: &mut Executor, globals: &mut Globals) -> Option<Value> {
    match fiber_switched(vm, globals, Ok(Value::nil()), None) {
        Ok(val) => Some(val),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

///
/// `:thread_begin` / `:thread_end`, in the thread itself.
///
pub(crate) fn thread_event(vm: &mut Executor, globals: &mut Globals, event: u32) -> Result<()> {
    let thread = crate::scheduler::current_thread(vm).as_val();
    fire(vm, globals, TraceArg::frameless(event, thread, None))
}

///
/// The events a `TracePoint` can be enabled for in the body *iseq*, each
/// with its line, in the order CRuby's instruction list carries them
/// (`RubyVM::InstructionSequence#to_a`'s body, which the debug gem reads
/// for the lines a breakpoint can go on): each `:line`, the body's entry
/// (`:call` / `:b_call` / `:class`) on its first line, its explicit
/// returns and its exit (`:return` / `:b_return` / `:end`) on the line it
/// ends on. A script or an `eval` has its `:line`s alone.
///
pub(crate) fn traceable_events(globals: &mut Globals, iseq: ISeqId) -> Vec<(u32, u32)> {
    let sites = globals.trace.sites.of(&globals.store, iseq);
    let info = &globals.store[iseq];
    let func = &globals.store[info.func_id()];
    let (enter, leave) = if func.is_method() {
        (event::CALL, event::RETURN)
    } else if func.is_classdef() {
        (event::CLASS, event::END)
    } else if func.is_not_block() || super::iseq::is_script(globals, iseq) {
        (0, 0)
    } else {
        (event::B_CALL, event::B_RETURN)
    };
    let mut events: Vec<(u32, u32)> = vec![];
    let mut push = |line: u32, event: u32| {
        if event != 0 && !events.contains(&(line, event)) {
            events.push((line, event));
        }
    };
    for site in sites.iter() {
        if site.kind == TraceSiteKind::Line {
            push(site.line, event::LINE);
        }
    }
    let first =
        first_line_of(&sites).unwrap_or_else(|| info.sourceinfo.get_line(&info.loc).max(0) as u32);
    push(first, enter);
    for site in sites.iter() {
        if site.kind == TraceSiteKind::Return {
            push(site.line, leave);
        }
    }
    let last = info
        .sourceinfo
        .get_line(&Loc(info.loc.1, info.loc.1))
        .max(0) as u32;
    push(last, leave);
    events
}

/// The name of the event *flag*.
pub(crate) fn event_name(flag: u32) -> &'static str {
    EVENT_NAMES
        .iter()
        .find(|(f, _)| *f == flag)
        .map_or("unknown", |(_, name)| *name)
}

///
/// `Kernel.__debug_frames`: one `[self, class, binding, iseq]` per frame
/// of `Kernel.__caller_frames(0)`, for the debug inspector
/// (`rb_debug_inspector_open`).
///
/// *class* is the class the frame's method is defined in (nil outside a
/// method) and *binding* is nil for a native frame and for a Ruby frame
/// that cannot be captured in place ([`frame_binding`]). *iseq* is the id
/// of the frame's body, which the C API hands out as a
/// `TracePoint::InstructionSequence`: nil for a native frame
/// ([`super::iseq::frame_iseq_id`]).
///
#[monoruby_builtin]
fn debug_frames(vm: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    // The frame an event's hook is running for: stopped by the event, so
    // capturable as it stands, whatever is above it.
    let stopped = match vm.trace_args.last() {
        Some(TraceArg {
            site: Some((None, frame, pc)),
            ..
        }) if vm.trace_active => Some((*frame, *pc)),
        _ => None,
    };
    let temp = vm.temp_len();
    let mut inner: Option<Cfp> = None;
    let mut cfp = vm.cfp();
    // Skip this primitive's own frame, as `__caller_frames(0)` does.
    let mut visible = 0usize;
    for _ in 0..65536usize {
        let prev = cfp.prev();
        let func_id = cfp.lfp().func_id();
        if !kernel::is_transparent_native_frame(globals, func_id) {
            if visible >= 1 {
                let class = frame_defined_class(globals, cfp).unwrap_or_default();
                let iseq = super::iseq::frame_iseq_id(globals, cfp);
                // A frame with no iseq (a native method) has no binding
                // either, as a C frame has none on CRuby.
                let binding = if iseq.is_nil() {
                    Value::nil()
                } else if let Some((_, pc)) = stopped.filter(|(f, _)| *f == cfp) {
                    frame_binding(vm, globals, None, cfp, pc)
                } else if let Some(inner) = inner
                    && let Some(pc) = suspended_pc(globals, inner, cfp)
                {
                    frame_binding(vm, globals, Some(inner), cfp, pc)
                } else {
                    Value::nil()
                };
                // `cfp` may have been moved to the heap just now.
                let frame = Value::array_from_vec(vec![cfp.lfp().self_val(), class, binding, iseq]);
                vm.temp_push(frame);
            }
            visible += 1;
        }
        match prev {
            Some(prev) => {
                inner = Some(cfp);
                cfp = prev;
            }
            None => break,
        }
    }
    let frames = vm.temp_values_from(temp);
    vm.temp_clear(temp);
    Ok(Value::array_from_vec(frames))
}

/// The pc the Ruby frame *frame* saved for the call that pushed *callee*,
/// the frame right above it.
fn suspended_pc(globals: &Globals, callee: Cfp, frame: Cfp) -> Option<BytecodePtr> {
    let iseq = globals.store[frame.lfp().func_id()].is_iseq()?;
    let info = &globals.store[iseq];
    let slot = callee.caller_pc_slot();
    if slot == 0 || slot % 8 != 0 {
        return None;
    }
    // SAFETY: range-checked against the iseq's bytecode.
    unsafe { BytecodePtr::from_raw(slot as *mut _) }.filter(|pc| info.contains_pc(*pc))
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Runs *code* and answers its value and the names of the bodies
    /// that have compiled code afterwards.
    fn run(globals: &mut Globals, code: &str) -> (Value, Vec<String>) {
        let res = globals
            .run(code, std::path::Path::new("."))
            .unwrap_or_else(|err| panic!("{err:?}"));
        let compiled = globals
            .store
            .iseqs_where(|info| info.has_jit_code())
            .into_iter()
            .map(|iseq| globals.store[iseq].name())
            .collect();
        (res, compiled)
    }

    const HOT: &str = r##"
        def tp_hot(n)
          s = 0
          i = 0
          while i < n
            begin
              raise "hot" if i % 10 == 0
              s += i
            rescue
              s -= 1
            end
            i += 1
          end
          s
        end
        $log = []
        50.times { tp_hot(40) }
    "##;

    #[test]
    fn rescue_hook_leaves_compiled_code_alone() {
        // `:rescue` is raised by the interpreter's match of a clause: a
        // hook for it enters no trace mode, and the compiled method keeps
        // running compiled (it raises from compiled code, and its
        // clause goes on interpreted, as with no hook).
        let mut globals = Globals::new_test();
        let (res, compiled) = run(
            &mut globals,
            &format!(
                r##"{HOT}
                $tp = TracePoint.new(:rescue, :raise) {{ |t| $log << [t.event, t.lineno] }}
                $tp.enable
                [tp_hot(40), $log.size, $log.uniq]
                "##
            ),
        );
        assert_eq!(
            res.inspect(&globals.store),
            "[716, 8, [[:raise, 7], [:rescue, 10]]]"
        );
        assert_eq!(globals.store.trace_level, 0);
        assert_ne!(globals.trace.events & event::RESCUE, 0);
        assert!(
            compiled.iter().any(|name| name.contains("tp_hot")),
            "{compiled:?}"
        );
    }

    #[test]
    fn fiber_switch_and_script_compiled_hooks_leave_compiled_code_alone() {
        // Both are raised by the runtime, `:fiber_switch` from the
        // compiled `Fiber.yield` too (it tests the event's bit when the
        // switch stub returns): no trace mode, nothing evicted.
        let mut globals = Globals::new_test();
        let (res, compiled) = run(
            &mut globals,
            r##"
            def tp_gen(n)
              i = 0
              while i < n
                Fiber.yield i
                i += 1
              end
              :over
            end
            def tp_sum(n)
              f = Fiber.new { tp_gen(n) }
              s = 0
              while (v = f.resume) != :over
                s += v
              end
              s
            end
            50.times { tp_sum(40) }
            $log = []
            $tp = TracePoint.new(:fiber_switch, :script_compiled) { |t| $log << [t.event, t.method_id] }
            $tp.enable
            [tp_sum(40), eval("1 + 1"), $log.size, $log.tally.to_a]
            "##,
        );
        assert_eq!(
            res.inspect(&globals.store),
            "[780, 2, 83, [[[:fiber_switch, nil], 1], [[:fiber_switch, :resume], 41], \
             [[:fiber_switch, :yield], 40], [[:script_compiled, :eval], 1]]]"
        );
        assert_eq!(globals.store.trace_level, 0);
        assert_ne!(globals.trace.events & event::FIBER_SWITCH, 0);
        for name in ["tp_gen", "tp_sum"] {
            assert!(compiled.iter().any(|n| n.contains(name)), "{compiled:?}");
        }
    }

    #[test]
    fn line_hook_evicts_compiled_code() {
        // The contrast: an event of the ordinary execution path.
        let mut globals = Globals::new_test();
        let (res, compiled) = run(
            &mut globals,
            &format!(
                r##"{HOT}
                $tp = TracePoint.new(:line) {{ |t| $log << t.lineno }}
                $tp.enable
                [tp_hot(40), $log.size > 100]
                "##
            ),
        );
        assert_eq!(res.inspect(&globals.store), "[716, true]");
        assert_eq!(globals.store.trace_level, 2);
        assert!(compiled.is_empty(), "{compiled:?}");
    }

    #[test]
    fn c_call_hook_evicts_compiled_code_and_disable_restores_the_natives() {
        // While C calls are traced every native is called through the
        // stub and the basic ops are calls; disabling puts both back, and
        // the method compiles again.
        let mut globals = Globals::new_test();
        let (res, compiled) = run(
            &mut globals,
            &format!(
                r##"{HOT}
                $tp = TracePoint.new(:c_call) {{ |t| $log << t.method_id }}
                $tp.enable
                r = tp_hot(40)
                # A copy: `Array#tally` is Ruby here, and the `Array#[]` it
                # calls would grow the log it walks.
                log = $log.dup
                [r, log.tally.sort]
                "##
            ),
        );
        assert_eq!(
            res.inspect(&globals.store),
            "[716, [[:%, 40], [:+, 76], [:-, 4], [:<, 41], [:==, 40], [:===, 4], [:dup, 1], [:raise, 4]]]"
        );
        assert!(globals.store.native_traced());
        assert!(globals.store.basic_op_redefined());
        assert!(compiled.is_empty(), "{compiled:?}");
        let (res, compiled) = run(
            &mut globals,
            r##"
            $tp.disable
            $log.clear
            50.times { tp_hot(40) }
            [tp_hot(40), $log]
            "##,
        );
        assert_eq!(res.inspect(&globals.store), "[716, []]");
        assert!(!globals.store.native_traced());
        assert!(!globals.store.basic_op_redefined());
        assert_eq!(globals.store.trace_level, 0);
        assert!(
            compiled.iter().any(|name| name.contains("tp_hot")),
            "{compiled:?}"
        );
    }
}
