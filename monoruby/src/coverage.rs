//!
//! `Coverage`: what it has counted, and how a body gets its counters.
//!
//! CRuby gives every iseq compiled while coverage is set up a counter
//! array and counts through event hooks, which turns its JIT off. Here
//! the counting is compiled in instead: bytecodegen puts a `Cover`
//! instruction in front of each instruction CRuby raises a coverage event
//! at (a `:line` site, the entry of a method), and `Cover` adds one to a
//! counter whose address it carries. The VM and the JIT both run it as a
//! plain increment, so a covered file stays compiled, and code compiled
//! when coverage was not set up pays nothing. See `doc/coverage.md`.
//!
//! Counters never move and are never freed: compiled code may keep
//! adding to a counter after the measurement that made it has ended.
//! Suspending does not stop that either. It takes a snapshot, and
//! resuming subtracts what was counted in between, so the increment
//! needs no test of the state.
//!

use std::cell::Cell;
use std::rc::Rc;

use crate::parser::{BranchKey, CodePos, SourceLines};
use crate::*;

pub(crate) mod mode {
    pub const LINES: u32 = 1;
    pub const BRANCHES: u32 = 2;
    pub const METHODS: u32 = 4;
    pub const EVAL: u32 = 8;
    pub const ONESHOT_LINES: u32 = 16;
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum CoverState {
    Idle,
    Suspended,
    Running,
}

///
/// Counters that compiled code adds to, and what of them is reported.
///
/// What is reported of counter *i* is `raw[i] - base[i]` while running,
/// and `snap[i] - base[i]` while suspended (`snap` is `raw` as it was at
/// the suspension).
///
pub(crate) struct CounterBlock {
    /// Machine code adds to these behind Rust's back, hence the `Cell`s.
    raw: Box<[Cell<u64>]>,
    snap: Box<[u64]>,
    base: Box<[u64]>,
}

impl CounterBlock {
    fn new(len: usize) -> Self {
        Self {
            raw: (0..len).map(|_| Cell::new(0)).collect(),
            snap: vec![0; len].into_boxed_slice(),
            base: vec![0; len].into_boxed_slice(),
        }
    }

    /// The address `Cover` adds to.
    fn addr(&self, i: usize) -> usize {
        self.raw[i].as_ptr() as usize
    }

    fn get(&self, i: usize, state: CoverState) -> u64 {
        let raw = match state {
            CoverState::Suspended => self.snap[i],
            _ => self.raw[i].get(),
        };
        raw.wrapping_sub(self.base[i])
    }

    fn suspend(&mut self) {
        for (s, r) in self.snap.iter_mut().zip(self.raw.iter()) {
            *s = r.get();
        }
    }

    fn resume(&mut self) {
        for i in 0..self.raw.len() {
            self.base[i] = self.base[i].wrapping_add(self.raw[i].get().wrapping_sub(self.snap[i]));
        }
    }

    fn clear(&mut self, state: CoverState) {
        for i in 0..self.raw.len() {
            self.base[i] = match state {
                CoverState::Suspended => self.snap[i],
                _ => self.raw[i].get(),
            };
        }
    }
}

///
/// A method a covered body defines (`methods: true`).
///
pub(crate) struct MethodCoverage {
    func_id: FuncId,
    counter: CounterBlock,
    /// First line, first column, last line, last column of the `def`.
    pos: (i64, usize, i64, usize),
    /// Where it has been defined: the owner and the name.
    defs: Vec<(ClassId, IdentId)>,
}

///
/// A conditional a covered unit holds (`branches: true`), as CRuby
/// declares it (`parser::branch_bases`): one counter per branch.
///
pub(crate) struct BranchCoverage {
    /// `:if`, `:while`, ...
    label: &'static str,
    pos: CodePos,
    /// Each branch's label and position, by branch id.
    arms: Vec<(&'static str, CodePos)>,
    counter: CounterBlock,
}

///
/// What is counted for one file (or one `eval` path).
///
pub(crate) struct FileCoverage {
    id: u64,
    lines: CounterBlock,
    /// Whether a line has a counter that runs (`0`, not `nil`, in the
    /// result).
    executable: Vec<bool>,
    methods: Vec<MethodCoverage>,
    /// In the order CRuby declares them.
    branches: Vec<BranchCoverage>,
}

impl FileCoverage {
    fn new(id: u64, line_count: usize) -> Self {
        Self {
            id,
            lines: CounterBlock::new(line_count),
            executable: vec![false; line_count],
            methods: vec![],
            branches: vec![],
        }
    }

    fn blocks(&mut self) -> impl Iterator<Item = &mut CounterBlock> {
        std::iter::once(&mut self.lines)
            .chain(self.methods.iter_mut().map(|m| &mut m.counter))
            .chain(self.branches.iter_mut().map(|b| &mut b.counter))
    }
}

///
/// The unit (a file, an `eval`) being compiled, while it is covered.
///
pub(crate) struct CoverUnit {
    file: u64,
    src: Rc<SourceLines>,
    /// Whether its lines are counted: an `eval` that is not measured
    /// (no `eval: true`) under the path of a covered file has only the
    /// calls of its methods counted, which CRuby counts wherever the
    /// method was compiled.
    lines: bool,
    /// Its conditionals, when branches are counted: the index of each
    /// in the file's `branches`.
    branch_of: HashMap<BranchKey, usize>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum UnitKind {
    /// A file `require` / `load` or the main script runs.
    Script,
    /// An `eval` (and `instance_eval` / `class_eval` of a String).
    Eval,
}

pub(crate) struct Coverage {
    pub(crate) state: CoverState,
    /// What the measurement was set up for (`mode`). `0` is the legacy
    /// form, `Coverage.setup` with no argument: lines are counted and
    /// each file's result is a bare Array.
    pub(crate) mode: u32,
    /// In the order the paths were first covered, as CRuby's Hash.
    files: Vec<(String, FileCoverage)>,
    /// Counters out of the result that compiled code may still add to.
    retired: Vec<FileCoverage>,
    next_id: u64,
    /// The unit being compiled, when it is covered.
    unit: Option<CoverUnit>,
    /// The methods a covered body defines, by body: the file and the
    /// index in its `methods`.
    method_of: HashMap<FuncId, (u64, usize)>,
    /// The blocks a covered unit holds, when methods are covered: their
    /// file and place, for a `define_method` that makes one a method.
    blocks: HashMap<FuncId, (u64, (i64, usize, i64, usize))>,
    /// `Coverage.line_stub`: the number of lines of the file it is about
    /// to compile, and then what that compile found.
    stub_request: Option<usize>,
    stub: Option<FileCoverage>,
}

/// The file id of [`Coverage::stub`].
const STUB: u64 = u64::MAX;

impl Default for Coverage {
    fn default() -> Self {
        Self {
            state: CoverState::Idle,
            mode: 0,
            files: vec![],
            retired: vec![],
            next_id: 0,
            unit: None,
            method_of: HashMap::default(),
            blocks: HashMap::default(),
            stub_request: None,
            stub: None,
        }
    }
}

impl Coverage {
    /// The modes counted: the legacy form counts lines.
    fn counted(&self) -> u32 {
        if self.mode == 0 {
            mode::LINES
        } else {
            self.mode
        }
    }

    fn file_mut(&mut self, id: u64) -> Option<&mut FileCoverage> {
        if id == STUB {
            return self.stub.as_mut();
        }
        self.files.iter_mut().map(|(_, f)| f).find(|f| f.id == id)
    }

    fn new_file(&mut self, path: String, line_count: usize) -> u64 {
        let id = self.next_id;
        self.next_id += 1;
        let file = FileCoverage::new(id, line_count);
        if let Some(i) = self.files.iter().position(|(p, _)| *p == path) {
            // Loaded again: counted afresh, under the same key.
            let old = std::mem::replace(&mut self.files[i].1, file);
            self.retired.push(old);
        } else {
            self.files.push((path, file));
        }
        id
    }

    ///
    /// Decide whether the unit about to be compiled from *code*, under
    /// the name *path*, is covered, and if so get it its counters.
    ///
    /// As in CRuby: a file is covered whenever coverage is set up (it is
    /// counted afresh when it is loaded again); an `eval` only with
    /// `eval: true`, a file name of its own, and then into the counters
    /// of that path (made for it when there are none yet).
    ///
    pub(crate) fn begin_unit(
        &mut self,
        kind: UnitKind,
        path: &str,
        code: &str,
        newline_added: bool,
        first_lineno: i64,
        untraced: bool,
    ) {
        self.unit = None;
        if let Some(len) = self.stub_request.take() {
            self.stub = Some(FileCoverage::new(STUB, len));
            self.unit = Some(CoverUnit {
                file: STUB,
                src: Rc::new(SourceLines::new(code.as_bytes())),
                lines: true,
                branch_of: HashMap::default(),
            });
            return;
        }
        if self.state == CoverState::Idle || untraced {
            return;
        }
        // CRuby counts the newlines: an unterminated last line is not
        // one of the file's lines.
        let newlines = code.bytes().filter(|b| *b == b'\n').count() - newline_added as usize;
        let mut lines = true;
        let file = match kind {
            UnitKind::Script => self.new_file(path.to_string(), newlines),
            UnitKind::Eval if self.mode & mode::EVAL == 0 => {
                match self.files.iter().find(|(p, _)| p == path) {
                    Some((_, f)) if self.mode & mode::METHODS != 0 => {
                        lines = false;
                        f.id
                    }
                    _ => return,
                }
            }
            UnitKind::Eval => {
                if path == "(local_variable_set)" {
                    return;
                }
                // An eval gets an entry for its path when there is none
                // yet, also under the default "(eval at ...)" path ...
                let file = match self.files.iter().find(|(p, _)| p == path) {
                    Some((_, f)) => f.id,
                    None => {
                        let len = (newlines as i64 + first_lineno - 1).max(0) as usize;
                        self.new_file(path.to_string(), len)
                    }
                };
                // ... but only one given a path is counted
                // (`pm_eval_make_iseq`).
                if path.starts_with("(eval at ") {
                    return;
                }
                file
            }
        };
        let mut branch_of = HashMap::default();
        if lines && self.counted() & mode::BRANCHES != 0 {
            let bases = crate::parser::branch_bases(code.as_bytes(), first_lineno);
            if let Some(f) = self.file_mut(file) {
                for base in bases {
                    branch_of.insert(base.key, f.branches.len());
                    f.branches.push(BranchCoverage {
                        label: base.label,
                        pos: base.pos,
                        counter: CounterBlock::new(base.arms.len()),
                        arms: base.arms,
                    });
                }
            }
        }
        self.unit = Some(CoverUnit {
            file,
            src: Rc::new(SourceLines::new(code.as_bytes())),
            lines,
            branch_of,
        });
    }

    ///
    /// A `def` of the covered unit *path* is about to be compiled once more
    /// (`bytecodegen::copy_method`): what runs of it counts for the lines
    /// and the branches the unit has. *is_eval*: the unit is an `eval`.
    ///
    pub(crate) fn rejoin_unit(
        &mut self,
        path: &str,
        code: &str,
        first_lineno: i64,
        is_eval: bool,
    ) {
        let Some((_, file)) = self.files.iter().find(|(p, _)| p == path) else {
            return;
        };
        let lines = !is_eval || self.mode & mode::EVAL != 0;
        let mut branch_of = HashMap::default();
        if lines && self.counted() & mode::BRANCHES != 0 {
            for base in crate::parser::branch_bases(code.as_bytes(), first_lineno) {
                if let Some(i) = file
                    .branches
                    .iter()
                    .position(|b| b.label == base.label && b.pos == base.pos)
                {
                    branch_of.insert(base.key, i);
                }
            }
        }
        self.unit = Some(CoverUnit {
            file: file.id,
            src: Rc::new(SourceLines::new(code.as_bytes())),
            lines,
            branch_of,
        });
    }

    ///
    /// The counter of branch *arm* of the conditional *key* in the unit
    /// being compiled, when its branches are counted.
    ///
    pub(crate) fn branch_counter(&mut self, key: BranchKey, arm: u8) -> Option<usize> {
        let unit = self.unit.as_ref()?;
        let idx = *unit.branch_of.get(&key)?;
        let id = unit.file;
        let branch = self.file_mut(id)?.branches.get(idx)?;
        let arm = arm as usize;
        (arm < branch.arms.len()).then(|| branch.counter.addr(arm))
    }

    /// Whether the next unit compiled needs [`Self::begin_unit`].
    pub(crate) fn wants_unit(&self) -> bool {
        self.state != CoverState::Idle || self.stub_request.is_some()
    }

    ///
    /// `Coverage.line_stub`: have the next unit compiled, *len* lines
    /// long, find its lines without counting them ...
    ///
    pub(crate) fn request_stub(&mut self, len: usize) {
        self.stub_request = Some(len);
    }

    /// ... and take what it found: `Some(0)` for a line that runs.
    pub(crate) fn take_stub(&mut self) -> Option<Vec<Option<u64>>> {
        self.stub_request = None;
        let stub = self.stub.take()?;
        let lines = stub.executable.iter().map(|&e| e.then_some(0)).collect();
        // Nothing runs the bodies compiled for it, but they hold the
        // addresses of its counters.
        self.retired.push(stub);
        Some(lines)
    }

    /// Whether the unit being compiled is covered.
    pub(crate) fn covering(&self) -> bool {
        self.unit.is_some()
    }

    pub(crate) fn end_unit(&mut self) {
        self.unit = None;
    }

    /// The source lines of the unit being compiled, when it is covered
    /// for its lines.
    pub(crate) fn unit_lines(&self) -> Option<Rc<SourceLines>> {
        let unit = self.unit.as_ref()?;
        if !unit.lines || (unit.file != STUB && self.counted() & mode::LINES == 0) {
            return None;
        }
        Some(unit.src.clone())
    }

    ///
    /// The counter of *line* (1-based) in the unit being compiled, now
    /// known to run: `None` for a line past the counted ones.
    ///
    pub(crate) fn line_counter(&mut self, line: u32) -> Option<usize> {
        let id = self.unit.as_ref()?.file;
        let file = self.file_mut(id)?;
        let i = (line as usize).checked_sub(1)?;
        if i >= file.executable.len() {
            return None;
        }
        file.executable[i] = true;
        Some(file.lines.addr(i))
    }

    ///
    /// The counter of the method body *func_id* the unit being compiled
    /// defines, when methods are covered.
    ///
    pub(crate) fn method_counter(
        &mut self,
        func_id: FuncId,
        pos: (i64, usize, i64, usize),
    ) -> Option<usize> {
        let id = self.unit.as_ref()?.file;
        if id == STUB || self.counted() & mode::METHODS == 0 {
            return None;
        }
        let file = self.file_mut(id)?;
        let idx = file.methods.len();
        let counter = CounterBlock::new(1);
        let addr = counter.addr(0);
        file.methods.push(MethodCoverage {
            func_id,
            counter,
            pos,
            defs: vec![],
        });
        self.method_of.insert(func_id, (id, idx));
        Some(addr)
    }

    ///
    /// The block *func_id* the unit being compiled holds, at *pos*: kept
    /// for [`Self::bmethod_counter`].
    ///
    pub(crate) fn block_compiled(&mut self, func_id: FuncId, pos: (i64, usize, i64, usize)) {
        if let Some(unit) = &self.unit
            && unit.file != STUB
            && self.counted() & mode::METHODS != 0
        {
            self.blocks.insert(func_id, (unit.file, pos));
        }
    }

    ///
    /// `define_method` made *entry* (a `FuncKind::Proc`) of the covered
    /// block *block*: the method gets a counter of its own, which the
    /// call of *entry* counts (its wrapper, or the JIT at the call site),
    /// so calling the block as a block is not a call of the method, as in
    /// CRuby.
    ///
    pub(crate) fn bmethod_counter(&mut self, entry: FuncId, block: FuncId) -> Option<usize> {
        if self.state == CoverState::Idle {
            return None;
        }
        let &(id, pos) = self.blocks.get(&block)?;
        let file = self.file_mut(id)?;
        let idx = file.methods.len();
        let counter = CounterBlock::new(1);
        let addr = counter.addr(0);
        file.methods.push(MethodCoverage {
            func_id: entry,
            counter,
            pos,
            defs: vec![],
        });
        self.method_of.insert(entry, (id, idx));
        Some(addr)
    }

    /// The counter [`Self::bmethod_counter`] gave *entry*.
    pub(crate) fn bmethod_addr(&self, entry: FuncId) -> Option<usize> {
        let &(id, idx) = self.method_of.get(&entry)?;
        let file = self.files.iter().find(|(_, f)| f.id == id)?;
        let m = file.1.methods.get(idx)?;
        (m.func_id == entry).then(|| m.counter.addr(0))
    }

    ///
    /// *func_id*, a covered method body, has been defined as *name* in
    /// *owner*.
    ///
    pub(crate) fn method_defined(&mut self, func_id: FuncId, owner: ClassId, name: IdentId) {
        let Some(&(id, idx)) = self.method_of.get(&func_id) else {
            return;
        };
        if let Some(file) = self.file_mut(id)
            && let Some(m) = file.methods.get_mut(idx)
            && m.func_id == func_id
            && !m.defs.contains(&(owner, name))
        {
            m.defs.push((owner, name));
        }
    }

    ///
    /// `Coverage.setup`.
    ///
    pub(crate) fn setup(&mut self, mode: u32) -> Result<()> {
        if self.state != CoverState::Idle {
            return Err(MonorubyErr::runtimeerr(
                "coverage measurement is already setup",
            ));
        }
        self.mode = mode;
        self.state = CoverState::Suspended;
        crate::vm::BRANCH_MARKERS.set(mode & mode::BRANCHES != 0);
        Ok(())
    }

    pub(crate) fn resume(&mut self) -> Result<()> {
        match self.state {
            CoverState::Idle => Err(MonorubyErr::runtimeerr(
                "coverage measurement is not set up yet",
            )),
            CoverState::Running => Err(MonorubyErr::runtimeerr(
                "coverage measurement is already running",
            )),
            CoverState::Suspended => {
                for (_, file) in &mut self.files {
                    file.blocks().for_each(CounterBlock::resume);
                }
                self.state = CoverState::Running;
                Ok(())
            }
        }
    }

    pub(crate) fn suspend(&mut self) -> Result<()> {
        if self.state != CoverState::Running {
            return Err(MonorubyErr::runtimeerr(
                "coverage measurement is not running",
            ));
        }
        for (_, file) in &mut self.files {
            file.blocks().for_each(CounterBlock::suspend);
        }
        self.state = CoverState::Suspended;
        Ok(())
    }

    pub(crate) fn clear(&mut self) {
        let state = self.state;
        for (_, file) in &mut self.files {
            file.blocks().for_each(|b| b.clear(state));
        }
    }

    /// End the measurement (`Coverage.result` with `stop: true`).
    pub(crate) fn stop(&mut self) {
        for (_, file) in std::mem::take(&mut self.files) {
            self.retired.push(file);
        }
        self.method_of.clear();
        self.blocks.clear();
        self.state = CoverState::Idle;
        self.mode = 0;
        crate::vm::BRANCH_MARKERS.set(false);
    }

    ///
    /// What has been counted, for `Coverage.peek_result`: per path, the
    /// line counts (`None` for a line without a counter), the methods
    /// as `(owner, name, position, count)` and the conditionals with
    /// the counts of their branches.
    ///
    pub(crate) fn snapshot(&self) -> Vec<FileResult> {
        let state = self.state;
        self.files
            .iter()
            .map(|(path, file)| {
                let lines = (0..file.executable.len())
                    .map(|i| file.executable[i].then(|| file.lines.get(i, state)))
                    .collect();
                let methods = file
                    .methods
                    .iter()
                    .flat_map(|m| {
                        let count = m.counter.get(0, state);
                        m.defs.iter().map(move |&(owner, name)| MethodResult {
                            owner,
                            name,
                            pos: m.pos,
                            count,
                        })
                    })
                    .collect();
                let branches = file
                    .branches
                    .iter()
                    .map(|b| BranchResult {
                        label: b.label,
                        pos: b.pos,
                        arms: b
                            .arms
                            .iter()
                            .enumerate()
                            .map(|(i, &(label, pos))| (label, pos, b.counter.get(i, state)))
                            .collect(),
                    })
                    .collect();
                FileResult {
                    path: path.clone(),
                    lines,
                    methods,
                    branches,
                }
            })
            .collect()
    }
}

///
/// Whether the lowerer marks the branches of conditionals: while branch
/// coverage is set up.
///
pub(crate) fn branch_markers() -> bool {
    crate::vm::BRANCH_MARKERS
        .try_with(|c| c.get())
        .unwrap_or(false)
}

pub(crate) struct FileResult {
    pub path: String,
    pub lines: Vec<Option<u64>>,
    pub methods: Vec<MethodResult>,
    pub branches: Vec<BranchResult>,
}

pub(crate) struct BranchResult {
    pub label: &'static str,
    pub pos: CodePos,
    pub arms: Vec<(&'static str, CodePos, u64)>,
}

pub(crate) struct MethodResult {
    pub owner: ClassId,
    pub name: IdentId,
    pub pos: (i64, usize, i64, usize),
    pub count: u64,
}
