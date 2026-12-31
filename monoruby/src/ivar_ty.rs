//! Per-(class, instance variable) type tracking.
//!
//! Every write of an instance variable is checked against a small type
//! state kept per class and per [`IvarId`], which only ever widens:
//!
//! ```text
//!   Empty ──> Mono(kind) ──> Top
//!     (each non-Top state also carries a "nil was written" bit)
//! ```
//!
//! Because *every* write path observes (the Rust chokepoint
//! [`RValue::set_ivar_by_ivarid`], a class change of the object, and the
//! JIT's inline stores through [`IvarTy`]-keyed checks), the state is an
//! over-approximation of every value any instance of the class has ever
//! held in that slot — not a sample. That is what lets the JIT treat a
//! load as typed.
//!
//! The state is keyed by the object's *actual* class (a singleton class
//! included), which is also what the JIT specializes `self` on and what
//! the ivar slot layout (`ClassInfo::ivar_names`) is keyed on.

use std::cell::RefCell;
use std::sync::atomic::AtomicU64;

use monoasm::DestLabel;

use crate::*;

/// The type state of one instance variable slot of one class.
///
/// Encoding (one word, so the JIT can bake it in as an immediate):
/// - bits 0..=2: kind tag ([`IvarTy::EMPTY`], [`IvarTy::FIXNUM`], …)
/// - bit 3: some `nil` was written
/// - bits 32..: the class id of a [`IvarTy::CLASS`] kind
#[derive(Clone, Copy, PartialEq, Eq, Default)]
#[repr(transparent)]
pub(crate) struct IvarTy(u64);

impl std::fmt::Debug for IvarTy {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let nil = if self.nil() { "|nil" } else { "" };
        match self.tag() {
            Self::EMPTY => write!(f, "Empty{nil}"),
            Self::FIXNUM => write!(f, "Fixnum{nil}"),
            Self::FLOAT => write!(f, "Float{nil}"),
            Self::BOOL => write!(f, "Bool{nil}"),
            Self::CLASS => write!(f, "Class({:?}){nil}", self.class_id()),
            Self::CONST => write!(f, "Const({:?}){nil}", self.const_value()),
            _ => write!(f, "Top"),
        }
    }
}

/// What a single written value contributes to an [`IvarTy`].
#[derive(Clone, Copy, PartialEq, Eq)]
enum Kind {
    Nil,
    Mono(u64),
    Top,
}

impl IvarTy {
    const EMPTY: u64 = 0;
    pub(crate) const FIXNUM: u64 = 1;
    pub(crate) const FLOAT: u64 = 2;
    pub(crate) const BOOL: u64 = 3;
    pub(crate) const CLASS: u64 = 4;
    /// Every non-nil write so far wrote the same immediate (a Fixnum,
    /// `true` or `false`), whose `Value` bits fit in an `i32`: kept
    /// sign-extended in bits 32..63.
    pub(crate) const CONST: u64 = 5;
    const TOP_TAG: u64 = 7;
    pub(crate) const NIL_BIT: u64 = 0b1000;

    pub(crate) const TOP: Self = Self(Self::TOP_TAG);

    fn tag(self) -> u64 {
        self.0 & 0b111
    }

    /// Some `nil` was written.
    pub(crate) fn nil(self) -> bool {
        self.0 & Self::NIL_BIT != 0
    }

    pub(crate) fn is_top(self) -> bool {
        self.tag() == Self::TOP_TAG
    }

    fn class_id(self) -> ClassId {
        ClassId::new((self.0 >> 32) as u32)
    }

    /// The single non-nil type every write so far agreed on, as the class
    /// the JIT guards on: `INTEGER_CLASS` means a Fixnum (never a Bignum),
    /// `FLOAT_CLASS` a flonum or heap Float. `None` for Empty / nil-only /
    /// Top.
    pub(crate) fn mono_class(self) -> Option<ClassId> {
        match self.tag() {
            Self::CONST => Some(if self.const_bits().is_fixnum() {
                INTEGER_CLASS
            } else {
                BOOL_CLASS
            }),
            Self::FIXNUM => Some(INTEGER_CLASS),
            Self::FLOAT => Some(FLOAT_CLASS),
            Self::BOOL => Some(BOOL_CLASS),
            Self::CLASS => Some(self.class_id()),
            _ => None,
        }
    }

    /// The one value every non-nil write so far wrote, if they agreed on
    /// one (a Fixnum, `true` or `false`). With [`Self::nil`] the slot may
    /// also hold `nil`.
    pub(crate) fn const_value(self) -> Option<Value> {
        (self.tag() == Self::CONST).then(|| self.const_bits())
    }

    fn const_bits(self) -> Value {
        Value::from_u64((self.0 >> 32) as i32 as i64 as u64)
    }

    /// The [`IvarTy::CONST`] state of a write of *val* alone, if *val* is
    /// an immediate whose bits fit.
    fn const_of(val: Value) -> Option<u64> {
        let bits = val.id();
        let fits = bits as i64 == bits as i32 as i64;
        ((val.is_fixnum() || bits == TRUE_VALUE || bits == FALSE_VALUE) && fits)
            .then(|| Self::CONST | ((bits as u32 as u64) << 32))
    }

    /// The class of a [`IvarTy::CLASS`] state whose instances are heap
    /// objects (which can change class); `None` otherwise.
    pub(crate) fn heap_class(self) -> Option<ClassId> {
        if self.tag() == Self::CLASS && self.class_id() != SYMBOL_CLASS {
            Some(self.class_id())
        } else {
            None
        }
    }

    /// Nothing but `nil` was ever written (or nothing at all, if `!nil()`).
    #[cfg(test)]
    pub(crate) fn is_nil_or_empty(self) -> bool {
        self.tag() == Self::EMPTY
    }

    /// `nil` was written and nothing else was: every instance holds `nil`
    /// in this slot or has it unset, which reads as `nil` too.
    pub(crate) fn is_nil_only(self) -> bool {
        self.0 == Self::NIL_BIT
    }

    #[inline]
    fn kind_of(val: Value) -> Kind {
        if let Some(rv) = val.try_rvalue() {
            // Heap objects first: one header read gives the class.
            match rv.class() {
                FLOAT_CLASS => Kind::Mono(Self::FLOAT),
                // A Bignum is an `Integer` the Fixnum guard rejects; keep
                // `INTEGER_CLASS` meaning "Fixnum" by never recording it.
                INTEGER_CLASS => Kind::Top,
                class => Kind::Mono(Self::CLASS | ((class.u32() as u64) << 32)),
            }
        } else if val.is_nil() {
            Kind::Nil
        } else if val.is_fixnum() {
            Kind::Mono(Self::FIXNUM)
        } else if val.id() & 0b11 == 0b10 {
            // flonum
            Kind::Mono(Self::FLOAT)
        } else if val.id() == TRUE_VALUE || val.id() == FALSE_VALUE {
            Kind::Mono(Self::BOOL)
        } else {
            Kind::Mono(Self::CLASS | ((val.class().u32() as u64) << 32))
        }
    }

    /// The state after one more write of *val*.
    #[inline]
    fn join(self, val: Value) -> Self {
        if self.is_top() {
            return self;
        }
        match Self::kind_of(val) {
            Kind::Nil => Self(self.0 | Self::NIL_BIT),
            Kind::Top => Self::TOP,
            Kind::Mono(k) => {
                let nil = self.0 & Self::NIL_BIT;
                if self.tag() == Self::EMPTY {
                    Self(Self::const_of(val).unwrap_or(k) | nil)
                } else if self.tag() == Self::CONST {
                    if Self::const_of(val) == Some(self.0 & !Self::NIL_BIT) {
                        self
                    } else if Self::kind_of(self.const_bits()) == Kind::Mono(k) {
                        // A second value of the same kind.
                        Self(k | nil)
                    } else {
                        Self::TOP
                    }
                } else if self.0 & !Self::NIL_BIT == k {
                    self
                } else {
                    Self::TOP
                }
            }
        }
    }

    /// The state after one more write of *val*, without recording it.
    pub(crate) fn joined(self, val: Value) -> Self {
        self.join(val)
    }

    /// The raw word (for the JIT).
    pub(crate) fn get(self) -> u64 {
        self.0
    }
}

/// One slot's state, and the compilation units that assumed it.
#[derive(Default)]
struct Entry {
    ty: IvarTy,
    /// The units compiled on the assumption that `ty` holds, by the
    /// address of their class-version word (see [`register_unit`]).
    /// Poisoned and dropped when `ty` changes.
    deps: Vec<u64>,
    /// A copy of `ty` at a fixed address, for the JIT store checks to read
    /// ([`state_word`]); allocated on first request and never freed.
    mirror: Option<&'static AtomicU64>,
}

/// One assumption a compilation unit made: ivar slot `ivarid` of `class`
/// had state `ty` when the unit was compiled.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) struct IvarTyDep {
    pub class: ClassId,
    pub ivarid: IvarId,
    pub ty: IvarTy,
}

/// A compiled unit some assumption of which still holds.
struct Unit {
    /// Its class-version snapshot word, which a poison overwrites.
    label: DestLabel,
    /// What it assumed; each of these names the unit in its entry's
    /// `deps` (and `class_deps`, for a class-typed state).
    deps: Vec<IvarTyDep>,
}

/// The type states, indexed by class id, then [`IvarId`].
#[derive(Default)]
pub(crate) struct IvarTyTable {
    table: Vec<Vec<Entry>>,
    /// The units no broken assumption has poisoned yet, keyed by the
    /// address of their class-version snapshot word.
    units: HashMap<u64, Unit>,
    /// The units a broken assumption has poisoned. Their words stay
    /// poisoned for good: salvage refuses them ([`unit_holds`]), and they
    /// are listed nowhere else, so a later poison never visits them again.
    dead: HashSet<u64>,
    /// Classes some instance of which changed class (got a singleton
    /// class, an `IO#reopen`, …) after it could have been stored: an ivar
    /// whose state records such a class may now hold an object of another
    /// class, so a load is not typed by it.
    escaped: HashSet<ClassId>,
    /// Classes some state has recorded ([`IvarTy::heap_class`]). Only an
    /// instance of one of these can sit in an ivar whose state types its
    /// loads by that class, so a class change of any other class's
    /// instance (the builtin singletons made at startup, a metaclass) is
    /// not an escape.
    recorded: HashSet<ClassId>,
    /// The units whose typed loads relied on a class not escaping.
    class_deps: HashMap<ClassId, Vec<u64>>,
    /// Bumped whenever an assumption some unit made is broken: the
    /// safepoint poll compares it across its call ([`poison_epoch`]).
    epoch: u64,
}

impl IvarTyTable {
    #[inline]
    fn get(&self, class: ClassId, id: IvarId) -> IvarTy {
        self.table
            .get(class.u32() as usize)
            .and_then(|v| v.get(id.into_usize()))
            .map(|e| e.ty)
            .unwrap_or_default()
    }

    fn entry(&mut self, class: ClassId, id: IvarId) -> &mut Entry {
        let c = class.u32() as usize;
        if self.table.len() <= c {
            self.table.resize_with(c + 1, Vec::new);
        }
        let v = &mut self.table[c];
        let i = id.into_usize();
        if v.len() <= i {
            v.resize_with(i + 1, Entry::default);
        }
        &mut v[i]
    }

    /// Record *val*; returns the version words to poison, if the state
    /// changed under units that assumed it.
    fn observe(&mut self, class: ClassId, id: IvarId, val: Value) -> Vec<DestLabel> {
        let e = self.entry(class, id);
        let new = e.ty.join(val);
        if new == e.ty {
            return vec![];
        }
        e.ty = new;
        if let Some(m) = e.mirror {
            m.store(new.0, std::sync::atomic::Ordering::Relaxed);
        }
        let deps = std::mem::take(&mut e.deps);
        if let Some(c) = new.heap_class() {
            self.recorded.insert(c);
        }
        self.kill(deps)
    }

    /// An instance of *class* is changing class: returns the version words
    /// to poison (see `escaped`).
    fn escape(&mut self, class: ClassId) -> Vec<DestLabel> {
        if self.recorded.contains(&class) && self.escaped.insert(class) {
            let addrs = self.class_deps.remove(&class).unwrap_or_default();
            self.kill(addrs)
        } else {
            vec![]
        }
    }

    /// File the unit whose class-version word *label* is at *addr* under
    /// each of its assumptions *deps*.
    fn register(&mut self, deps: Vec<IvarTyDep>, label: &DestLabel, addr: u64) {
        for dep in &deps {
            let e = self.entry(dep.class, dep.ivarid);
            // `e.ty != dep.ty` cannot happen: no Ruby code runs during a
            // compile. If it did, salvage would refuse the unit
            // (`holds`) at its first version miss.
            if !e.deps.contains(&addr) {
                e.deps.push(addr);
            }
            if let Some(c) = dep.ty.heap_class() {
                let v = self.class_deps.entry(c).or_default();
                if !v.contains(&addr) {
                    v.push(addr);
                }
            }
        }
        self.units.insert(
            addr,
            Unit {
                label: label.clone(),
                deps,
            },
        );
    }

    /// Do all assumptions of the unit whose class-version word is at
    /// *addr* still hold?
    fn holds(&self, addr: u64) -> bool {
        match self.units.get(&addr) {
            None => !self.dead.contains(&addr),
            Some(unit) => unit.deps.iter().all(|d| {
                self.get(d.class, d.ivarid) == d.ty
                    && d.ty.heap_class().is_none_or(|c| !self.escaped.contains(&c))
            }),
        }
    }

    /// Retire the units at *addrs*, which a broken assumption poisons:
    /// they leave the dependency list of every other slot (and class)
    /// they assumed, so no later change visits them again, and salvage
    /// refuses them from now on. Returns their version words to poison.
    ///
    /// A unit poisoned once is dead for good: states only widen and a
    /// class never stops having escaped, so the assumption that broke
    /// cannot come back, and nothing re-stamps the word of a unit whose
    /// assumptions fail. Left in the other lists (#2536), a unit was
    /// poisoned again by every later change of any slot it had assumed,
    /// long after a recompile had replaced it: before #2541, one poison
    /// in prism's `Loader#load_nodes` visited up to 93 such units.
    fn kill(&mut self, addrs: Vec<u64>) -> Vec<DestLabel> {
        let mut labels = Vec::with_capacity(addrs.len());
        for addr in addrs {
            let Some(unit) = self.units.remove(&addr) else {
                continue;
            };
            for dep in &unit.deps {
                self.entry(dep.class, dep.ivarid)
                    .deps
                    .retain(|a| *a != addr);
                if let Some(c) = dep.ty.heap_class()
                    && let Some(v) = self.class_deps.get_mut(&c)
                {
                    v.retain(|a| *a != addr);
                    if v.is_empty() {
                        self.class_deps.remove(&c);
                    }
                }
            }
            self.dead.insert(addr);
            labels.push(unit.label);
        }
        labels
    }
}

vm::vm_field! {
    static IVAR_TYS(IvarTysField): RefCell<IvarTyTable> = |vm| vm::ivar_tys(vm);
}

/// The type state of *class*'s ivar slot *id*.
pub(crate) fn ivar_ty(class: ClassId, id: IvarId) -> IvarTy {
    IVAR_TYS.with_borrow(|t| t.get(class, id))
}

/// Record that *val* was written to ivar slot *id* of an instance of
/// *class*. A change of a state some compiled unit assumed poisons that
/// unit's class-version word: its next class-version guard misses, and
/// salvage ([`unit_holds`]) refuses, so the unit is recompiled — and a
/// frame running it deopts at that guard, which every typed ivar load is
/// dominated by since the last point Ruby code (or this store) could run.
#[inline(never)]
pub(crate) fn observe(class: ClassId, id: IvarId, val: Value) {
    // Nearly every write leaves the state as it is: decide that under a
    // shared borrow, without touching the dependency lists.
    let unchanged = IVAR_TYS.with_borrow(|t| {
        let ty = t.get(class, id);
        ty.is_top() || ty.join(val) == ty
    });
    if !unchanged {
        widen(class, id, val);
    }
}

#[cold]
fn widen(class: ClassId, id: IvarId, val: Value) {
    let labels = IVAR_TYS.with_borrow_mut(|t| t.observe(class, id, val));
    if !labels.is_empty() {
        poison(labels);
    }
}

#[cold]
fn poison(labels: Vec<DestLabel>) {
    IVAR_TYS.with_borrow_mut(|t| t.epoch += 1);
    crate::codegen::CODEGEN.with(|codegen| {
        let mut codegen = codegen.borrow_mut();
        for label in &labels {
            codegen.set_class_version(crate::codegen::VERSION_IMM_SENTINEL as u32, label);
        }
    });
}

/// The address of a word that always holds the current state of *class*'s
/// ivar slot *id* (see `AsmInst::IvarTyCheck`).
pub(crate) fn state_word(class: ClassId, id: IvarId) -> u64 {
    IVAR_TYS.with_borrow_mut(|t| {
        let e = t.entry(class, id);
        let ty = e.ty;
        let m = *e
            .mirror
            .get_or_insert_with(|| Box::leak(Box::new(AtomicU64::new(ty.0))));
        m as *const AtomicU64 as u64
    })
}

/// How many times an assumption of a compiled unit has been broken.
///
/// A loop's typed ivar loads are not re-guarded after its safepoint poll,
/// which is the one point inside a call-free loop body where other Ruby
/// code (another thread, a trap handler, a finalizer) can run. The poll
/// instead deopts the frame (`executor::POLL_DEOPT`) when this moved
/// while it was away.
pub(crate) fn poison_epoch() -> u64 {
    IVAR_TYS.with_borrow(|t| t.epoch)
}

/// An instance of *class* is changing class. See `IvarTyTable::escaped`.
pub(crate) fn note_class_escape(class: ClassId) {
    let labels = IVAR_TYS.with_borrow_mut(|t| t.escape(class));
    if !labels.is_empty() {
        poison(labels);
    }
}

/// An object has moved to a class with another ivar layout
/// (`IO#reopen`): a compiled frame that another thread left at a safepoint
/// poll knows the object's slots by its old class, and is to deopt there.
pub(crate) fn note_relayout() {
    IVAR_TYS.with_borrow_mut(|t| t.epoch += 1);
}

/// May a load typed by state *ty* rely on its class? `false` once an
/// instance of the class has changed class.
pub(crate) fn class_reliable(ty: IvarTy) -> bool {
    match ty.heap_class() {
        Some(c) => IVAR_TYS.with_borrow(|t| !t.escaped.contains(&c)),
        None => true,
    }
}

/// The type state of *class*'s ivar slot *id* in words, for listings:
/// `Integer`, `Point|nil`, `nil`, `Empty`, `Top`, with ` (escaped)` when
/// the class is not trusted for typed loads (see [`note_class_escape`]).
#[cfg(any(feature = "emit-asm", feature = "jit-log"))]
pub(crate) fn describe(store: &crate::globals::Store, class: ClassId, id: IvarId) -> String {
    let ty = ivar_ty(class, id);
    let nil = if ty.nil() { "|nil" } else { "" };
    match ty.mono_class() {
        Some(c) => {
            let name = match ty.tag() {
                IvarTy::CONST => format!("={}", ty.const_bits().debug(store)),
                IvarTy::FIXNUM => "Integer".to_string(),
                IvarTy::BOOL => "true|false".to_string(),
                _ => store.debug_class_name(c),
            };
            let escaped = if class_reliable(ty) { "" } else { " (escaped)" };
            format!("{name}{nil}{escaped}")
        }
        None if ty.is_top() => "Top".to_string(),
        None if ty.nil() => "nil".to_string(),
        None => "Empty".to_string(),
    }
}

/// Every ivar slot of *class* with its type state, for the JIT listing's
/// per-method header: `@x: Integer, @y: Point|nil`. `None` for a class
/// with no ivar slots.
#[cfg(any(feature = "emit-asm", feature = "jit-log"))]
pub(crate) fn describe_class(store: &crate::globals::Store, class: ClassId) -> Option<String> {
    let v: Vec<_> = store[class]
        .ivar_names()
        .map(|(name, id)| format!("{name}: {}", describe(store, class, *id)))
        .collect();
    if v.is_empty() {
        None
    } else {
        Some(v.join(", "))
    }
}

/// File a freshly compiled unit's assumptions under its class-version
/// word *label* (at *addr*).
pub(crate) fn register_unit(deps: Vec<IvarTyDep>, label: &DestLabel, addr: u64) {
    if deps.is_empty() {
        return;
    }
    IVAR_TYS.with_borrow_mut(|t| t.register(deps, label, addr));
}

/// Do all assumptions of the unit whose class-version word is at *addr*
/// still hold? (Salvage refuses otherwise.)
pub(crate) fn unit_holds(addr: u64) -> bool {
    IVAR_TYS.with_borrow(|t| t.holds(addr))
}

/// The JIT's out-of-line half of an inline store's type check (reached
/// through the `ivar_ty_observe` stub only when the inline test failed).
pub(crate) extern "C" fn jit_ivar_ty_observe(base: Value, id: u32, val: Value) {
    observe(base.class(), IvarId::new(id), val)
}

#[cfg(test)]
mod tests {
    use super::*;

    fn dep(class: ClassId, id: usize, ty: IvarTy) -> IvarTyDep {
        IvarTyDep {
            class,
            ivarid: IvarId::new(id as u32),
            ty,
        }
    }

    /// A poisoned unit leaves every list it was on: a later change of
    /// another slot it assumed poisons only the units still alive (#2536).
    #[test]
    fn poisoned_unit_leaves_every_list() {
        let mut t = IvarTyTable::default();
        let c = OBJECT_CLASS;
        let zero = Value::integer(0);
        for id in 0..3 {
            t.observe(c, IvarId::new(id), zero);
        }
        let k = t.get(c, IvarId::new(0));
        let (a, b) = (DestLabel::new(), DestLabel::new());
        // Unit A assumed slots 0, 1 and 2; unit B only slot 1.
        t.register((0..3).map(|i| dep(c, i, k)).collect(), &a, 0x100);
        t.register(vec![dep(c, 1, k)], &b, 0x200);
        assert!(t.holds(0x100) && t.holds(0x200));

        let hit = t.observe(c, IvarId::new(0), Value::integer(1));
        assert_eq!(1, hit.len());
        assert!(!t.holds(0x100) && t.holds(0x200));
        assert_eq!(vec![0x200], t.entry(c, IvarId::new(1)).deps);
        assert!(t.entry(c, IvarId::new(2)).deps.is_empty());

        // Slot 1 widening poisons B alone, and slot 2 nobody.
        let hit = t.observe(c, IvarId::new(1), Value::integer(1));
        assert_eq!(1, hit.len());
        assert!(t.observe(c, IvarId::new(2), Value::integer(1)).is_empty());
        assert!(!t.holds(0x100) && !t.holds(0x200));
        assert!(t.units.is_empty());
        // A unit with nothing on record holds.
        assert!(t.holds(0x300));
    }

    /// The same for a unit that relied on a class not escaping.
    #[test]
    fn poisoned_unit_leaves_the_class_list() {
        let mut t = IvarTyTable::default();
        let c = OBJECT_CLASS;
        let s = Value::string_from_str("s");
        t.observe(c, IvarId::new(0), s);
        t.observe(c, IvarId::new(1), Value::integer(0));
        let ks = t.get(c, IvarId::new(0));
        let ki = t.get(c, IvarId::new(1));
        assert_eq!(Some(STRING_CLASS), ks.heap_class());
        let a = DestLabel::new();
        t.register(vec![dep(c, 0, ks), dep(c, 1, ki)], &a, 0x100);
        assert_eq!(Some(&vec![0x100]), t.class_deps.get(&STRING_CLASS));
        assert_eq!(1, t.observe(c, IvarId::new(1), Value::integer(1)).len());
        assert!(!t.class_deps.contains_key(&STRING_CLASS));
        assert!(t.escape(STRING_CLASS).is_empty());
        assert!(!t.holds(0x100));
    }

    #[test]
    fn join_widens_monotonically() {
        let t = IvarTy::default();
        let t = t.join(Value::nil());
        assert!(t.nil() && t.is_nil_or_empty());
        let t = t.join(Value::integer(1));
        assert_eq!(Some(INTEGER_CLASS), t.mono_class());
        assert_eq!(Some(Value::integer(1)), t.const_value());
        assert!(t.nil());
        assert_eq!(t, t.join(Value::integer(1)));
        let t = t.join(Value::integer(2));
        assert_eq!(Some(INTEGER_CLASS), t.mono_class());
        assert_eq!(None, t.const_value());
        assert!(t.nil());
        let n = IvarTy::default().join(Value::integer(-5));
        assert_eq!(Some(Value::integer(-5)), n.const_value());
        assert!(!n.nil());
        assert!(n.join(Value::bool(true)).is_top());
        let huge = IvarTy::default().join(Value::integer(1 << 40));
        assert_eq!(None, huge.const_value());
        assert_eq!(Some(INTEGER_CLASS), huge.mono_class());
        let f = IvarTy::default().join(Value::bool(false));
        assert_eq!(Some(Value::bool(false)), f.const_value());
        assert_eq!(Some(BOOL_CLASS), f.mono_class());
        let t2 = t.join(Value::float(1.0));
        assert!(t2.is_top());
        assert!(t2.join(Value::integer(3)).is_top());
        let b = IvarTy::default()
            .join(Value::bool(true))
            .join(Value::bool(false));
        assert_eq!(Some(BOOL_CLASS), b.mono_class());
        let big = IvarTy::default()
            .join(Value::integer(1))
            .join(Value::bigint(num::BigInt::from(1u64) << 100));
        assert!(big.is_top());
    }
}
