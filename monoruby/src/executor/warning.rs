//!
//! Warnings: whether they are on, and writing them through `Warning.warn`.
//!

use super::*;

impl Executor {
    ///
    /// Emit warnings buffered during bytecode compilation
    /// (`Store::compile_warnings`, e.g. a duplicated hash-literal key)
    /// through the current `$stderr`, so they honour a redirected
    /// `$stderr` (as CRuby's compile-time warnings do). Must be called
    /// after compilation and before the compiled code runs.
    ///
    /// `rb_warn`'s gate: warnings print unless `$VERBOSE` is `nil`
    /// (`-W0`, or code that silences itself with `$VERBOSE = nil`).
    /// `rb_warning` (verbose-only) additionally needs `$VERBOSE == true`.
    pub(crate) fn warnings_enabled(globals: &mut Globals) -> bool {
        globals
            .get_gvar(IdentId::get_id("$VERBOSE"))
            .is_some_and(|v| !v.is_nil())
    }

    /// The "already initialized constant Foo::Bar" warning (an `rb_warn`,
    /// so silent under `$VERBOSE = nil`) when `parent::name` is already
    /// defined, delivered through `Warning.warn` (whose default writes
    /// the current `$stderr`, so mspec's `complain` matcher captures it). Shared by constant assignment,
    /// `Module#const_set` and `Struct.new("Name")`. The qualified name
    /// uses the full path (`Foo::Bar::Leaf`; anonymous parents render as
    /// `#<Module:0x..>::Leaf`, `Object` bare).
    ///
    /// Like CRuby's `const_tbl_update`, the message is prefixed with
    /// *location* (the `"file:line"` of the assignment, when known) and
    /// followed by a "previous definition of Leaf was here" line at the
    /// old constant's recorded location. A constant without one (defined
    /// natively, like CRuby's C-defined constants) gets no second line.
    pub(crate) fn warn_already_initialized_constant(
        &mut self,
        globals: &mut Globals,
        parent: ClassId,
        name: IdentId,
        location: Option<String>,
    ) {
        if globals
            .store
            .get_constant_noautoload(parent, name)
            .is_none()
            || !Self::warnings_enabled(globals)
        {
            return;
        }
        let parent_name = globals.store.qualified_name(parent);
        let qual = if parent_name.is_empty() {
            name.get_name().to_string()
        } else {
            format!("{parent_name}::{}", name.get_name())
        };
        let prefix = location.map_or(String::new(), |loc| format!("{loc}: "));
        let mut msgs = vec![format!(
            "{prefix}warning: already initialized constant {qual}\n"
        )];
        if let Some((file, line)) = globals.store[parent].get_constant_location(name) {
            msgs.push(format!(
                "{file}:{line}: warning: previous definition of {name} was here\n"
            ));
        }
        for msg in msgs {
            self.write_warning(globals, msg);
        }
    }

    /// `Struct.new("Name")` over an existing `Struct::Name`: CRuby's
    /// struct.c warns "redefining constant Struct::Name" (an `rb_warn`,
    /// at the caller's location) instead of the generic reassignment
    /// pair, since it removes the old constant before defining the new
    /// class.
    pub(crate) fn warn_redefining_struct_constant(
        &mut self,
        globals: &mut Globals,
        parent: ClassId,
        name: IdentId,
    ) {
        if globals
            .store
            .get_constant_noautoload(parent, name)
            .is_none()
            || !Self::warnings_enabled(globals)
        {
            return;
        }
        let parent_name = globals.store.qualified_name(parent);
        let prefix = self
            .nearest_caller_location(&globals.store)
            .map_or(String::new(), |loc| format!("{loc}: "));
        self.write_warning(
            globals,
            format!("{prefix}warning: redefining constant {parent_name}::{name}\n"),
        );
    }

    ///
    /// A parse's or a compile's result on its way to `?`: CRuby prints
    /// the warnings of a source before it raises that source's
    /// SyntaxError, so a failure flushes them here, where the success
    /// path flushes them once the code is ready to run.
    ///
    pub(crate) fn warned<T>(&mut self, globals: &mut Globals, res: Result<T>) -> Result<T> {
        if res.is_err() {
            return self.flush_compile_warnings_with(globals, res);
        }
        res
    }

    ///
    /// [`Self::flush_compile_warnings`] while *res*, the outcome of a
    /// parse or compile, waits in a Rust local, which the collector does
    /// not scan. Printing a warning runs Ruby (`Warning.warn`) and
    /// allocates, so a collection can come in between, and the error of
    /// a source that does not parse carries a `Value`: the String of its
    /// `SyntaxError#path`, made when the error was. The error's values
    /// are rooted on the temp stack for the flush.
    ///
    pub(crate) fn flush_compile_warnings_with<T>(
        &mut self,
        globals: &mut Globals,
        res: Result<T>,
    ) -> Result<T> {
        let len = self.temp_len();
        if let Err(err) = &res {
            err.for_each_value(|v| self.temp_push(v));
        }
        self.flush_compile_warnings(globals);
        self.temp_clear(len);
        res
    }

    pub(crate) fn flush_compile_warnings(&mut self, globals: &mut Globals) {
        // Onigmo compile-time diagnostics ("character class has
        // duplicated range", "nested repeat operator ... was replaced
        // with ...") are queued on a thread-local by `RegexpInner` and
        // join the same flush. A regexp *literal* drains its own at
        // compile time, prefixed with its location (`const_regexp`);
        // what is left here was built at run time (`Regexp.new`), which
        // CRuby reports at the location of the Ruby code that called it.
        let regexp_warnings = if crate::value::rvalue::RegexpInner::has_pending_warnings() {
            let location = self.nearest_caller_location(&globals.store);
            crate::value::rvalue::RegexpInner::drain_pending_warnings(location.as_deref())
        } else {
            vec![]
        };
        // The warnings of a parse that ended in an error never reached
        // `Store::compile_warnings`: the parser left them aside.
        let error_warnings = crate::parser::take_error_warnings();
        if globals.store.compile_warnings.is_empty()
            && error_warnings.is_empty()
            && regexp_warnings.is_empty()
        {
            return;
        }
        let mut msgs = std::mem::take(&mut globals.store.compile_warnings);
        msgs.extend(error_warnings);
        msgs.extend(regexp_warnings);
        // `rb_warn`-level warnings print unless `$VERBOSE` is nil;
        // verbose-level ones (CRuby's `rb_warning`) only when `$VERBOSE`
        // is exactly `true` at flush time.
        let enabled = Self::warnings_enabled(globals);
        let verbose = globals
            .get_gvar(IdentId::get_id("$VERBOSE"))
            .is_some_and(|v| v.as_bool());
        for (m, verbose_only) in msgs {
            if !enabled || (verbose_only && !verbose) {
                continue;
            }
            self.write_warning(globals, format!("{m}\n"));
        }
    }

    ///
    /// CRuby's warning for a circular require (`load_lock`): the message
    /// with the requiring line's `file:line: warning: ` in front — twice,
    /// since the message is made by `rb_warning_string` and then handed
    /// to `rb_warning` — followed by the backtrace as `rb_backtrace_each`
    /// prints it, outermost frame first, and the blank line `rb_warning`'s
    /// own newline leaves after it (#2300).
    ///
    pub(super) fn warn_circular_require(&mut self, globals: &mut Globals, path: &std::path::Path) {
        let prefix = match self.nearest_caller_location(&globals.store) {
            Some(loc) => format!("{loc}: warning: "),
            None => "warning: ".to_string(),
        };
        let mut msg = format!(
            "{prefix}{prefix}loading in progress, circular require considered harmful - {}\n",
            path.display()
        )
        .into_bytes();
        for line in crate::builtins::old_style_backtrace(globals, self.cfp()) {
            msg.extend_from_slice(line.as_rstring_inner().as_bytes());
        }
        msg.push(b'\n');
        self.write_warning_value(globals, Value::string_from_vec(msg));
    }

    /// Deliver one complete warning line (*msg* ends with `\n`) the way
    /// CRuby's `rb_warn` does: through `Warning.warn`, which a program
    /// may override, or `$stderr.write` before the module exists. Errors
    /// are ignored (e.g. a nil / broken `$stderr` during early
    /// bootstrap): a warning must never mask the program's result.
    pub(crate) fn write_warning(&mut self, globals: &mut Globals, msg: String) {
        self.write_warning_value(globals, Value::string(msg));
    }

    /// [`Self::write_warning`] for a message already made a String.
    pub(super) fn write_warning_value(&mut self, globals: &mut Globals, msg_val: Value) {
        let warning = globals
            .store
            .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("Warning"));
        let (recv, method) = match warning {
            Some(warning) => (warning, IdentId::get_id("warn")),
            None => (
                globals
                    .get_gvar(IdentId::get_id("$stderr"))
                    .unwrap_or_default(),
                IdentId::get_id("write"),
            ),
        };
        let _ = self.invoke_method_inner(globals, method, recv, &[msg_val], None, None);
    }
}
