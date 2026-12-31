//!
//! Running a script: the main program, `eval` at the top level and
//! `TOPLEVEL_BINDING`.
//!

use super::*;

/// Where the String command of a `trap` is evaluated
/// ([`Executor::trap_command_scope`]).
pub(crate) enum TrapScope {
    /// As an `eval` in this frame of the program, which is stopped at
    /// *line*: by the poll *site* when the poll is its own, in a call
    /// otherwise.
    Frame { cfp: Cfp, line: i64, site: PollSite },
    /// As a top-level body of its own, with none of the program's
    /// locals, at *line* of *path* and under the frame label *label*.
    Detached {
        path: std::path::PathBuf,
        line: i64,
        label: String,
    },
}

impl Executor {
    ///
    /// Build the `TOPLEVEL_BINDING` object on its first read, and store
    /// it in the constant slot that until now held
    /// [`ConstStateKind::LazyToplevelBinding`].
    ///
    /// The binding is taken over the *main script's* frame when that
    /// frame is on the current call chain — promoting it to the heap
    /// exactly as `Kernel#binding` would, so the binding and the
    /// running script share one set of locals. Delaying this is the
    /// whole point: until someone asks, the main script keeps a plain
    /// stack frame, and its loops stay JIT-compilable.
    ///
    /// With no main script frame in reach — a `-r` require running
    /// before the script starts, an in-process embedding, a read from a
    /// thread — the binding gets a fresh empty frame on the main
    /// object, which is what CRuby exposes at that point too (the
    /// script's locals do not exist yet).
    ///
    pub(super) fn materialize_toplevel_binding(&mut self, globals: &mut Globals) -> Value {
        let lfp = self
            .main_script_lfp(globals)
            .map(|lfp| lfp.move_frame_to_heap())
            .unwrap_or_else(|| {
                let fid = globals
                    .store
                    .empty_toplevel_fid()
                    .expect("empty toplevel body is compiled in `Executor::init`");
                Lfp::heap_frame(globals.main_object, globals.store[fid].meta())
            });
        self.rekey_promoted_deferrals();
        let binding = Value::new_binding(lfp, None);
        globals.set_constant(OBJECT_CLASS, toplevel_binding_id(), binding);
        binding
    }

    ///
    /// The frame of the main script's toplevel body, if it is running
    /// on this executor's call chain.
    ///
    pub(super) fn main_script_lfp(&self, globals: &Globals) -> Option<Lfp> {
        let main_fid = globals.store.main_script_fid()?;
        let mut cfp = self.cfp?;
        loop {
            let lfp = cfp.lfp();
            if lfp.func_id() == main_fid {
                return Some(lfp);
            }
            cfp = cfp.prev()?;
        }
    }

    pub fn exec_script(
        &mut self,
        globals: &mut Globals,
        code: impl Into<Vec<u8>>,
        path: &std::path::Path,
    ) -> Result<Value> {
        self.exec_script_inner(globals, code, path, false)
    }

    ///
    /// Where the String command of a `trap` runs, for a signal that the
    /// poll at *site* delivers ([`PollSite::Runtime`] for the EXIT
    /// pseudo-signal, which the exit sequence runs).
    ///
    /// CRuby evaluates the command as an `eval` written in the Ruby frame
    /// the signal interrupted (`rb_eval_cmd_kw`: the frame's locals, its
    /// constant scopes, its `__method__`, its file and the line it is
    /// stopped at; `self` is the main object all the same). That frame is
    /// the nearest one of the program here: a method of the core written
    /// in Ruby is a C function there, and is passed over like a native
    /// one.
    ///
    /// The frame has to be one an `eval` can be given, as for
    /// `Kernel#binding` reached through a call the JIT did not take for
    /// it (`Codegen::convert_caller_for_capture`):
    ///
    /// - stopped at a call (the signal came while a method it called
    ///   waits, the common case): a compiled frame is converted to an
    ///   interpreter frame first;
    /// - at the interpreter's own poll: it is in its slots;
    /// - at a compiled poll, its own or that of a core frame above it:
    ///   not here (`None`: the signal stays pending until the frame is an
    ///   interpreter frame, `executor::POLL_DEOPT`);
    /// - in the middle of an instruction that entered a method through
    ///   an invoker (an operator, a conversion): it goes on using the
    ///   frame where it left it, so the command runs beside it
    ///   ([`TrapScope::Detached`]), as it does with no frame of the
    ///   program left at all.
    ///
    pub(crate) fn trap_command_scope(
        &self,
        globals: &Globals,
        site: PollSite,
    ) -> Option<TrapScope> {
        let is_program_frame = |cfp: Cfp| {
            globals.store[cfp.lfp().func_id()]
                .is_iseq()
                .is_some_and(|iseq| {
                    !crate::globals::is_builtins_path(&globals.store[iseq].sourceinfo.path)
                })
        };
        // The frame, and the frame it called (`None`: it polls itself).
        let mut callee = None;
        let mut frame = self.try_cfp();
        let target = loop {
            match frame {
                Some(cfp) if is_program_frame(cfp) => break Some(cfp),
                Some(cfp) => {
                    callee = Some(cfp);
                    frame = cfp.prev();
                }
                None => break None,
            }
        };
        let Some(target) = target else {
            // The program has run to its end (CRuby: its top frame, at no
            // line).
            let path = globals.store.main_script_fid().map(|fid| {
                let iseq = globals.store[fid].as_iseq();
                globals.store[iseq].sourceinfo.path.clone()
            });
            return Some(TrapScope::Detached {
                path: path.unwrap_or_else(|| "(trap)".into()),
                line: 0,
                label: "<main>".to_string(),
            });
        };
        // The frame's own pc, where it is the interpreter that polls.
        let own_pc = match site {
            PollSite::Compiled(_) => return None,
            PollSite::Interpreter(pc) => Some(pc),
            PollSite::Runtime => None,
        };
        let pc = callee.map_or(own_pc, |callee| {
            crate::codegen::runtime::suspended_pc(globals, callee)
        });
        let (source, line) = globals
            .store
            .get_caller_loc(target, pc)
            .expect("a frame of the program has a source");
        let capturable = match callee {
            Some(callee) => {
                CODEGEN.with(|codegen| codegen.borrow_mut().convert_caller_for_capture(callee))
            }
            None => own_pc.is_some(),
        };
        Some(if capturable {
            TrapScope::Frame {
                cfp: target,
                line,
                // What the frame called is the eval's caller then, and
                // has the frame's pc.
                site: callee.map_or(site, |_| PollSite::Runtime),
            }
        } else {
            TrapScope::Detached {
                path: source.path.clone(),
                line,
                label: globals
                    .store
                    .func_description_for(target.lfp().func_id(), Some(target.lfp().self_val())),
            }
        })
    }

    ///
    /// Evaluate the String *command* that `trap` was given, as it reads
    /// now, in *scope* ([`Self::trap_command_scope`]). `self` is the main
    /// object in every case.
    ///
    pub(crate) fn eval_trap_command(
        &mut self,
        globals: &mut Globals,
        command: Value,
        scope: TrapScope,
    ) -> Result<Value> {
        let code = command.as_rstring_inner().as_bytes().to_vec();
        let src_encoding = crate::builtins::eval_src_encoding(command);
        let main_object = globals.main_object;
        match scope {
            TrapScope::Frame { cfp, line, site } => {
                // The eval'd code's file is the frame's own.
                let iseq = globals.store[cfp.lfp().func_id()].as_iseq();
                let source = globals.store[iseq].sourceinfo.clone();
                crate::parser::set_eval_name_encoding(Some(source.path_encoding()));
                let fid = globals.compile_script_eval(
                    code,
                    source.path.clone(),
                    cfp,
                    None,
                    line,
                    src_encoding,
                );
                let fid = self.flush_compile_warnings_with(globals, fid)?;
                let proc = ProcData::new(cfp.lfp(), fid);
                let scope = ScopeWord::eval_in(&self.def_scope(globals, cfp.lfp()));
                self.at_poll_site(site, |vm| {
                    vm.invoke_block_with_self(globals, &proc, main_object, scope, &[], None)
                })
            }
            TrapScope::Detached { path, line, label } => {
                let res =
                    crate::parser::parse_program_eval(code, path, None, line - 1, src_encoding);
                let res = self.warned(globals, res)?;
                let fid = bytecodegen::bytecode_compile_script(globals, res);
                let fid = self.warned(globals, fid)?;
                self.flush_compile_warnings(globals);
                // Its frame reads as the one it runs beside.
                let name = IdentId::get_id(&label);
                globals.store[fid].set_name(name);
                let iseq = globals.store[fid].as_iseq();
                globals.store[iseq].set_name(name);
                self.eval_toplevel(globals, fid)
            }
        }
    }

    ///
    /// Run the main script as a plain toplevel body — the fast path,
    /// whose frame lives on the stack and whose loops the JIT can
    /// therefore compile.
    ///
    /// Returns `Ok(Err(()))` *without running anything* when the
    /// compiled script names `TOPLEVEL_BINDING` anywhere in its own
    /// source (a mention inside a block counts — a thread body, an
    /// `at_exit` handler). Such a script has to run inside the binding
    /// instead: those two read it at a point where this frame may no
    /// longer be reachable — a thread runs on its own call chain, an
    /// `at_exit` handler runs after the toplevel frame is gone — and a
    /// binding built then would not see the script's locals. Any
    /// *other* code reaching `TOPLEVEL_BINDING` (a required library, an
    /// `eval`) does so while this frame is running, and gets a binding
    /// built over it on the spot (`materialize_toplevel_binding`).
    ///
    /// The scan reads the constant sites this compilation recorded, so
    /// it sees exactly the literal `TOPLEVEL_BINDING` references the
    /// script compiled — no more (a comment does not count), no less
    /// (a reference nested in a block or a `def` does).
    ///
    pub(super) fn try_exec_main_script_plain(
        &mut self,
        globals: &mut Globals,
        code: &[u8],
        path: &std::path::Path,
    ) -> Result<std::result::Result<Value, ()>> {
        let res = crate::parser::parse_program(code.to_vec(), path);
        let res = self.warned(globals, res)?;
        let data_offset = res.data_offset;
        let const_site_start = globals.store.const_site_len();
        let fid = bytecodegen::bytecode_compile_script(globals, res);
        let fid = self.warned(globals, fid)?;
        if globals
            .store
            .names_constant_since(const_site_start, toplevel_binding_id())
        {
            // Compiled code is inert until it runs (`def` and class
            // bodies execute, they do not merely compile), so dropping
            // this one on the floor changes nothing but memory.
            return Ok(Err(()));
        }
        self.define_data(globals, path, data_offset);
        globals.store.set_main_script_fid(fid);
        self.flush_compile_warnings(globals);
        self.eval_toplevel(globals, fid).map(Ok)
    }

    ///
    /// Execute the *main* script. In addition to `exec_script`, when the
    /// source contains `__END__` this defines the `DATA` constant: a
    /// read-only `File` on the script, positioned just past the `__END__`
    /// line. Only the main script does this — a required file's `__END__`
    /// must not (re)define `DATA` — hence the separate entry point.
    ///
    pub fn exec_main_script(
        &mut self,
        globals: &mut Globals,
        code: impl Into<Vec<u8>>,
        path: &std::path::Path,
    ) -> Result<Value> {
        // Normally the main script runs as a plain toplevel body, on a
        // stack frame the JIT can compile loops in. Only when
        // TOPLEVEL_BINDING has *already been built* — something read it
        // while a `-r` require ran, before we got here — must the script
        // execute inside that binding, so its locals are the ones the
        // binding already handed out. A still-lazy (or absent, under
        // MONORUBY_SKIP_STARTUP) constant takes the plain path; a later
        // first read builds the binding over this script's own frame
        // (`materialize_toplevel_binding`).
        let code: Vec<u8> = code.into();
        let binding = globals
            .store
            .get_constant_noautoload(OBJECT_CLASS, toplevel_binding_id())
            .and_then(crate::value::rvalue::Binding::try_new);
        // The warnings an abandoned plain compile left queued.
        let mut plain_warnings = None;
        let binding = match binding {
            Some(binding) => binding,
            None => match self.try_exec_main_script_plain(globals, &code, path)? {
                Ok(res) => return Ok(res),
                // The script names TOPLEVEL_BINDING itself: build the
                // binding and run inside it, below.
                Err(()) => {
                    plain_warnings = Some(globals.store.compile_warnings.len());
                    let v = self.materialize_toplevel_binding(globals);
                    crate::value::rvalue::Binding::try_new(v)
                        .expect("materialized TOPLEVEL_BINDING is a Binding")
                }
            },
        };
        let data_offset =
            globals.compile_main_script_binding(code, path.to_string_lossy().into_owned(), binding);
        // The script has now been parsed and compiled twice. Its
        // warnings are the first parse's, which was the script's own
        // (`-e`, a `#!` line, a top level that is not an eval's); the
        // second would only repeat them.
        if let Some(len) = plain_warnings {
            globals.store.compile_warnings.truncate(len);
            crate::parser::take_error_warnings();
        }
        let data_offset = self.flush_compile_warnings_with(globals, data_offset)?;
        self.define_data(globals, path, data_offset);
        self.invoke_binding(globals, binding.binding().unwrap())
    }

    /// Define the `DATA` constant: a read-only `File` on the main script,
    /// positioned at *offset* (just past its `__END__` line). No-op when
    /// the source has no `__END__` or no backing file (`-e`, stdin),
    /// matching CRuby.
    pub(super) fn define_data(
        &mut self,
        globals: &mut Globals,
        path: &std::path::Path,
        data_offset: Option<usize>,
    ) {
        if let Some(offset) = data_offset
            && let Ok(mut file) = std::fs::File::open(path)
        {
            use std::io::Seek;
            let _ = file.seek(std::io::SeekFrom::Start(offset as u64));
            let data =
                Value::new_file(file, path.to_string_lossy().into_owned(), None, true, false);
            globals.set_constant_by_str(OBJECT_CLASS, "DATA", data);
        }
    }

    ///
    /// Execute a script like [`Self::exec_script`], but inside *wrap*
    /// when one is given (`Kernel#load(path, wrap)`): the file's
    /// lexical scope is the wrap module — so unqualified constants
    /// created at its top level land there, not on `Object` — and
    /// `self` is a fresh copy of *main* (singleton class included)
    /// extended with the module, mirroring CRuby's
    /// `rb_obj_clone(top_self)` + `rb_extend_object`.
    ///
    pub(super) fn exec_script_with_wrap(
        &mut self,
        globals: &mut Globals,
        code: impl Into<Vec<u8>>,
        path: &std::path::Path,
        wrap: Option<Module>,
    ) -> Result<Value> {
        let Some(wrap) = wrap else {
            return self.exec_script_inner(globals, code, path, true);
        };
        let res = crate::parser::parse_program(code, path);
        let res = self.warned(globals, res)?;
        let fid = bytecodegen::bytecode_compile_script(globals, res);
        let fid = self.flush_compile_warnings_with(globals, fid)?;
        self.script_compiled(globals, fid)?;
        if let Some(iseq) = globals.store.iseq_mut(fid) {
            iseq.set_lexical_context(vec![wrap.id()]);
        }
        let main_object = globals.main_object;
        let top_self = self.invoke_method_inner(
            globals,
            IdentId::get_id("clone"),
            main_object,
            &[],
            None,
            None,
        )?;
        self.invoke_method_inner(
            globals,
            IdentId::get_id("extend"),
            top_self,
            &[wrap.as_val()],
            None,
            None,
        )?;
        self.eval_toplevel_with_self(globals, fid, top_self)
    }

    pub(super) fn exec_script_inner(
        &mut self,
        globals: &mut Globals,
        code: impl Into<Vec<u8>>,
        path: &std::path::Path,
        loaded: bool,
    ) -> Result<Value> {
        let res = crate::parser::parse_program(code, path);
        let res = self.warned(globals, res)?;
        let fid = bytecodegen::bytecode_compile_script(globals, res);
        let fid = self.warned(globals, fid)?;
        self.flush_compile_warnings(globals);
        // A file `require` / `load` runs; not one the embedder hands
        // over (`exec_script`).
        if loaded {
            self.script_compiled(globals, fid)?;
        }
        self.eval_toplevel(globals, fid)
    }

    /// `:script_compiled` for a file `require` / `load` has compiled and
    /// is about to run (`TracePoint#eval_script` is nil for one).
    #[inline]
    pub(super) fn script_compiled(&mut self, globals: &mut Globals, fid: FuncId) -> Result<()> {
        use crate::builtins::tracepoint;
        if globals.trace.events & tracepoint::event::SCRIPT_COMPILED != 0 {
            tracepoint::script_compiled(self, globals, Value::nil(), Some(fid))
        } else {
            Ok(())
        }
    }

    ///
    /// Execute top level method.
    ///
    /// *main* object is set to *self*.
    ///
    pub fn eval_toplevel(&mut self, globals: &mut Globals, func_id: FuncId) -> Result<Value> {
        let main_object = globals.main_object;
        self.eval_toplevel_with_self(globals, func_id, main_object)
    }

    ///
    /// Execute a top level method with an explicit `self` — used by
    /// `Kernel#load(path, wrap)`, where `self` is a copy of *main*
    /// extended with the wrap module rather than *main* itself.
    ///
    pub(super) fn eval_toplevel_with_self(
        &mut self,
        globals: &mut Globals,
        func_id: FuncId,
        self_val: Value,
    ) -> Result<Value> {
        #[cfg(feature = "emit-bc")]
        globals.dump_bc();

        let res = (globals.invokers.method)(
            self,
            globals,
            func_id,
            self_val,
            ([]).as_ptr(),
            0,
            None,
            None,
        );
        res.ok_or_else(|| self.take_error())
    }

    ///
    /// Execute top level method.
    ///
    /// *main* object is set to *self*.
    ///
    pub fn invoke_binding(&mut self, globals: &mut Globals, binding_lfp: Lfp) -> Result<Value> {
        #[cfg(feature = "emit-bc")]
        globals.dump_bc();

        let mark = self.jit_helper_cfp;
        let res = (globals.invokers.binding)(self, globals, binding_lfp);
        self.jit_helper_cfp = mark;
        res.ok_or_else(|| self.take_error())
    }
}
