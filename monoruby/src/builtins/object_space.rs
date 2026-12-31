//! `ObjectSpace::WeakMap` — a map that holds neither its keys nor its
//! values.
//!
//! The storage is `ObjTy::WEAKMAP` (`value/rvalue/weakmap.rs`), whose
//! `mark` traces nothing; the collector breaks pairs whose halves did
//! not survive, between the mark and the sweep. Everything here is the
//! Ruby surface over that.
//!
//! Keys are compared by identity (`equal?`), as CRuby's WeakMap does —
//! never by `hash` / `eql?`, which would have to re-enter the
//! interpreter from inside a collection.

use super::*;

mod dump;

pub(super) fn init(globals: &mut Globals) {
    let name = IdentId::get_id("ObjectSpace");
    let object_space = match globals.store.get_constant_noautoload(OBJECT_CLASS, name) {
        Some(v) => v.as_class_id(),
        None => globals
            .store
            .define_module_with_identid(name, OBJECT_CLASS)
            .id(),
    };
    let object = globals.store.get_module(OBJECT_CLASS);
    let weakmap = globals
        .store
        .define_class_with_instance_ty("WeakMap", object, object_space, ObjTy::WEAKMAP)
        .id();
    globals.store[weakmap].set_alloc_func(weakmap_alloc);

    globals.define_builtin(weakmap, builtin_sig("[]", WEAKMAP_INDEX_SIG));
    globals.define_builtin(weakmap, builtin_sig("[]=", WEAKMAP_INDEX_ASSIGN_SIG));
    globals.define_builtin(weakmap, builtin_sig("delete", WEAKMAP_DELETE_SIG));
    globals.define_builtin(weakmap, builtin_sig("key?", WEAKMAP_KEY_P_SIG));
    globals.define_builtin_func(weakmap, "size", weakmap_size, 0);
    globals.define_builtin_func(weakmap, "keys", weakmap_keys, 0);
    globals.define_builtin_func(weakmap, "values", weakmap_values, 0);
    // The pairs as a flat Array, which the Ruby half turns into each /
    // each_key / each_value. Taking a snapshot keeps a block free to
    // allocate — and so to collect — without walking a map that is
    // being mutated underneath it.
    globals.define_builtin_func(weakmap, "__entries", weakmap_entries, 0);
    globals.define_builtin(weakmap, builtin_sig("delete", WEAKMAP_DELETE_SIG));
    globals.define_builtin_func(weakmap, "inspect", weakmap_inspect, 0);
    // No `to_s` of its own: CRuby leaves `WeakMap#to_s` to `Kernel`, so a
    // map stringifies to the address form and only `#inspect` lists the
    // pairs.

    // `WeakKeyMap` shares `WeakMap`'s cell: it is the same pairs, with
    // the value half held strongly instead of weakly (see
    // `WeakMapInner::weak_values`). What differs is the lookup — CRuby
    // compares a `WeakKeyMap`'s keys with `#hash` / `#eql?` rather than
    // by identity — so it gets its own methods rather than sharing
    // `WeakMap`'s.
    let weakkeymap = globals
        .store
        .define_class_with_instance_ty("WeakKeyMap", object, object_space, ObjTy::WEAKMAP)
        .id();
    globals.store[weakkeymap].set_alloc_func(weakkeymap_alloc);
    globals.define_builtin(weakkeymap, builtin_sig("[]", WEAKKEYMAP_INDEX_SIG));
    globals.define_builtin(weakkeymap, builtin_sig("[]=", WEAKKEYMAP_INDEX_ASSIGN_SIG));
    globals.define_builtin(weakkeymap, builtin_sig("getkey", WEAKKEYMAP_GETKEY_SIG));
    globals.define_builtin(weakkeymap, builtin_sig("key?", WEAKKEYMAP_KEY_P_SIG));
    globals.define_builtin(weakkeymap, builtin_sig("delete", WEAKKEYMAP_DELETE_SIG));
    globals.define_builtin_func(weakkeymap, "clear", weakkeymap_clear, 0);
    globals.define_builtin_func(weakkeymap, "inspect", weakkeymap_inspect, 0);
    // No `#size` and no `#to_s`: CRuby's WeakKeyMap has exactly `[]`,
    // `[]=`, `clear`, `delete`, `getkey`, `inspect` and `key?`. The
    // size shows up inside `#inspect` and nowhere else.

    // The heap walk behind `ObjectSpace.each_object`. It answers a
    // snapshot Array, which the Ruby half yields from — see there for
    // why iteration cannot walk the heap directly.
    globals.define_builtin(
        object_space,
        builtin_sig("__live_objects", LIVE_OBJECTS_SIG).module_function(),
    );
    globals.define_builtin(
        object_space,
        builtin_sig("__id2ref", ID2REF_SIG).module_function(),
    );
    globals.define_builtin(
        object_space,
        builtin_sig("__address", ADDRESS_SIG).module_function(),
    );
    // The counts behind `ObjectSpace.count_objects` and objspace's
    // `count_*`: each answers `[key, count, …]`, which `__store_counts`
    // puts into the Hash of the caller.
    globals.define_builtin(
        object_space,
        builtin("__count_objects", count_objects, 0).module_function(),
    );
    globals.define_builtin(
        object_space,
        builtin("__count_tdata_objects", count_tdata_objects, 0).module_function(),
    );
    globals.define_builtin(
        object_space,
        builtin("__count_objects_size", count_objects_size, 0).module_function(),
    );
    globals.define_builtin(
        object_space,
        builtin_sig("__store_counts", STORE_COUNTS_SIG).module_function(),
    );
    dump::init(globals, object_space);
    // objspace's record of where objects were allocated.
    globals.define_builtin(
        object_space,
        builtin("__alloc_trace_start", alloc_trace_start, 0).module_function(),
    );
    globals.define_builtin(
        object_space,
        builtin("__alloc_trace_stop", alloc_trace_stop, 0).module_function(),
    );
    globals.define_builtin(
        object_space,
        builtin("__alloc_trace_clear", alloc_trace_clear, 0).module_function(),
    );
    globals.define_builtin(
        object_space,
        builtin_sig("__alloc_info", ALLOC_INFO_SIG).module_function(),
    );
    // objspace's references.
    globals.define_builtin(
        object_space,
        builtin_sig("__reachable_objects_from", REACHABLE_OBJECTS_FROM_SIG).module_function(),
    );
    globals.define_builtin(
        object_space,
        builtin_sig(
            "__reachable_objects_from_root",
            REACHABLE_OBJECTS_FROM_ROOT_SIG,
        )
        .module_function(),
    );
    globals.define_builtin(
        object_space,
        builtin_sig("__internal_object_info", INTERNAL_OBJECT_INFO_SIG).module_function(),
    );
    // objspace's sizes.
    globals.define_builtin(
        object_space,
        builtin_sig("__memsize_of", MEMSIZE_OF_SIG).module_function(),
    );
    globals.define_builtin(
        object_space,
        builtin_sig("__memsize_of_all", MEMSIZE_OF_ALL_SIG).module_function(),
    );
}

///
/// Internal: the object `ObjectSpace._id2ref` resolves an id to.
///
/// The `#object_id` of an immediate is its own bit pattern (see
/// `Globals::object_id`), so such an id needs decoding rather than a
/// lookup, as CRuby's `id2ref` decodes a special constant. Any other id
/// is a heap object's, and is looked for among those that were issued.
/// Raises CRuby's RangeErrors for an id that is nobody's. *id* is already
/// an Integer.
///
#[monoruby_builtin]
fn id2ref(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    id: Value,
) -> Result<Value> {
    let err = |globals: &Globals, what: &str| {
        Err(MonorubyErr::rangeerr(format!(
            "{} {what}",
            id.debug(&globals.store)
        )))
    };
    // CRuby's `NUM2PTR`: an Integer that fits a pointer, negative ones
    // as their two's complement.
    let (bits, negative) = match id.unpack() {
        RV::Fixnum(i) => (Some(i as u64), i < 0),
        RV::BigInt(b) => (
            b.to_u64().or_else(|| b.to_i64().map(|i| i as u64)),
            b.sign() == num::bigint::Sign::Minus,
        ),
        _ => (None, false),
    };
    if bits.is_none()
        && negative
        && let RV::BigInt(b) = id.unpack()
        && b.bits() <= 64
    {
        return Err(MonorubyErr::rangeerr(
            "bignum out of range of unsigned long",
        ));
    }
    if let Some(bits) = bits {
        // `true` and `false` answer CRuby's ids, not their own words.
        for b in [true, false] {
            if bits == globals.object_id(Value::bool(b)) {
                return Ok(Value::bool(b));
            }
        }
        let is_immediate = bits & 0b1 == 1 // Fixnum
            || bits & 0b11 == 0b10 // Flonum
            || bits == NIL_VALUE;
        if is_immediate {
            return Ok(Value::from_u64(bits));
        }
        if bits & 0xff == TAG_SYMBOL {
            let valid = bits & 0xffff_ff00 == 0 && IdentId::exists((bits >> 32) as u32);
            if valid {
                return Ok(Value::from_u64(bits));
            }
            return Err(MonorubyErr::rangeerr(format!(
                "{bits:#018x} is not a symbol id value"
            )));
        }
        if bits & 0b111 != 0 {
            return err(globals, "is not an id value");
        }
        if let Some(obj) = globals.object_of_id(bits) {
            return Ok(obj);
        }
    }
    // CRuby's `object_id_to_ref` compares the Integer itself with the next
    // id, so a negative one is "recycled" too.
    let issued = negative || bits.is_some_and(|bits| bits < globals.next_object_id());
    err(
        globals,
        if issued {
            "is a recycled object"
        } else {
            "is not an id value"
        },
    )
}

///
/// Internal: the address of an object's cell, for the `inspect`s that show
/// it (`Thread#to_s`). The `object_id` is not it.
///
#[monoruby_builtin]
fn address(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    obj: Value,
) -> Result<Value> {
    Ok(Value::integer(obj.id() as i64))
}

///
/// The objects currently on the heap, as an Array, optionally only
/// those that are `kind_of?` `klass`.
///
/// `alloc.rs` already knows which cells hold an object — a free cell's
/// header is a `next` pointer — so this is that walk, filtered.
///
/// Two things it has to be careful about. The walk itself must not
/// collect, because a collection would free cells it is part way
/// through reading, so the whole of it runs with GC disabled. And the
/// class test is a plain ancestor check rather than a `#kind_of?` call:
/// dispatching into Ruby for every cell on the heap would allocate, and
/// a redefined `#kind_of?` would be running while the heap is being
/// walked.
///
#[monoruby_builtin]
fn live_objects(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let filter = arg0.filter(|v| !v.is_nil());
    let class = match filter {
        Some(v) => Some(v.expect_class_or_module(&globals.store)?.id()),
        None => None,
    };
    // What the walk hides as the state of a built-in class, and the
    // templates of literals.
    let mut internal: HashSet<u64> = HashSet::default();
    literal_templates(&globals.store, &mut internal);
    let gc_was_on = Globals::gc_enable(false);
    let mut found: Vec<Value> = vec![];
    crate::alloc::ALLOC.with(|alloc| {
        alloc.borrow_mut().for_each_live(|rv| {
            // A frame is the interpreter's own bookkeeping, not a Ruby
            // object; CRuby hides its equivalents from this walk too.
            //
            // Handing out the objects that *do* reach a frame — a
            // `Binding`, or a `Proc` and its `#binding` — does not
            // weaken I5 (`doc/jit_invariants.md` §3.5). The JIT reads
            // locals as rbp-relative slots only while a frame is
            // uncaptured, and the very act of taking a binding or
            // capturing a proc promotes the frame to the heap,
            // tombstones the stack slots and makes `GuardCapture`
            // deopt. So a `Binding` cannot exist for a frame that is
            // still being speculated on, and this walk creates no such
            // capability — it only finds the ones already made. A
            // method that never captures has no `Binding` on the heap
            // at all, so its locals stay unreachable from here; both
            // halves are pinned by `each_object_cannot_reach_an_
            // uncaptured_frame`.
            //
            // The rest of what is no object of the program's is told by
            // `is_internal`.
            if is_internal(rv) {
                return;
            }
            let v = Value::from_rvalue_ref(rv);
            internal_state(&globals.store, rv, &mut internal);
            handed_out(v);
            if let Some(class) = class
                && !v.is_kind_of(&globals.store, class)
            {
                return;
            }
            found.push(v);
        });
    });
    found.retain(|v| !internal.contains(&v.id()));
    // The Array allocates, so it is built only once the walk is over —
    // and before GC comes back on, since until the Array exists nothing
    // is holding what the walk found.
    let result = Value::array_from_vec(found);
    Globals::gc_enable(gc_was_on);
    Ok(result)
}

/// The object whose cell is at `addr`; None if there is no live one, or it
/// is the interpreter's own.
pub(super) fn object_at(addr: usize) -> Option<Value> {
    crate::alloc::ALLOC.with(|alloc| {
        let alloc = alloc.borrow();
        let rv = alloc.live_cell(addr)?;
        (!is_internal(rv)).then(|| Value::from_rvalue_ref(rv))
    })
}

/// Whether an object is the interpreter's own and never handed to a
/// program, CRuby's `rb_objspace_internal_object_p`.
fn is_internal(rv: &RValue) -> bool {
    // A frame, or the hidden root of a shared buffer.
    if rv.ty() == ObjTy::FRAME || rv.is_hidden_root() {
        return true;
    }
    let Some(module) = Value::from_rvalue_ref(rv).is_class_or_module() else {
        return false;
    };
    // An iclass is the proxy a module becomes when it is included; it is
    // not a Ruby object and CRuby skips it. Nor a class shared by
    // `extend`ed objects, which stands in for singleton classes CRuby would
    // have made. Nor is a *hidden metaclass* — the singleton class of a
    // singleton class, which exists only to carry the chain. CRuby tells
    // them apart by what the singleton is attached to, and skips the ones
    // attached to another singleton.
    module.is_iclass()
        || module.is_extension()
        || module.is_singleton().is_some_and(|attached| {
            attached
                .is_class_or_module()
                .is_some_and(|a| a.is_singleton().is_some())
        })
}

/// Add the objects that are the state of the built-in object *rv* to
/// *internal*: the Arrays of a class written in Ruby (`Thread::Queue`,
/// `ConditionVariable`, …; `doc/hidden_ivars.md`), C structs in CRuby, and
/// the tables of fiber-local variables. Named one by one: what other hidden
/// variables hold is as often the program's, like the receiver of a
/// KeyError.
fn internal_state(store: &Store, rv: &RValue, internal: &mut HashSet<u64>) {
    static STATE: std::sync::LazyLock<[IdentId; 2]> =
        std::sync::LazyLock::new(|| ["/__items", "/__waiters"].map(IdentId::get_id));
    let v = Value::from_rvalue_ref(rv);
    match rv.ty() {
        ObjTy::OBJECT => {
            for &name in STATE.iter() {
                internal.extend(rv.get_ivar(store, name).map(|v| v.id()));
            }
        }
        ObjTy::THREAD => internal.extend(v.as_thread_inner().root_locals.map(|v| v.id())),
        ObjTy::FIBER => internal.extend(v.as_fiber_inner().locals().map(|v| v.id())),
        _ => {}
    }
}

/// Add the templates an Array or a Hash literal is copied from at every
/// evaluation to *internal*: a change to one would change the literal.
fn literal_templates(store: &Store, internal: &mut HashSet<u64>) {
    let mut templates: Vec<Value> = store.literals().to_vec();
    while let Some(v) = templates.pop() {
        if v.is_frozen() {
            continue;
        }
        if let Some(ary) = v.try_array_ty() {
            templates.extend(ary.iter().copied());
        } else if v.try_hash_ty().is_none() {
            continue;
        }
        internal.insert(v.id());
    }
}

/// To be called with an object found on the heap before a program gets it:
/// a MatchData that a `gsub` walk would write its next match into stops
/// being the walk's, like one the program got from the block.
fn handed_out(mut v: Value) {
    if v.ty() == Some(ObjTy::MATCHDATA) {
        v.as_match_data_mut().set_walk_owned(false);
    }
}

/// The class of *rv*, which for an iclass is the module it stands for; a
/// frame and the hidden root of a shared buffer have none to speak of.
fn class_of(store: &Store, rv: &RValue) -> Option<Value> {
    if rv.ty() == ObjTy::FRAME || rv.is_hidden_root() {
        return None;
    }
    let class = match Value::from_rvalue_ref(rv).is_class_or_module() {
        Some(module) if module.is_iclass() => module.id(),
        _ => rv.class(),
    };
    Some(store[class].get_module().as_val())
}

/// The objects *rv* refers to directly, its class first, each once. Besides
/// what the collector marks through it, that is what it keeps outside of
/// itself: the constants, class variables and method bodies of a class.
///
/// An Integer or a Float has none, not even its class, as in CRuby.
fn references_of(store: &Store, rv: &RValue) -> Vec<std::ptr::NonNull<RValue>> {
    if matches!(rv.ty(), ObjTy::BIGNUM | ObjTy::FLOAT) {
        return vec![];
    }
    use crate::alloc::GC;
    use crate::alloc::GCBox;
    let v = Value::from_rvalue_ref(rv);
    crate::alloc::ALLOC.with(|alloc| {
        let mut found = alloc.borrow_mut().collect_marked(|alloc| {
            if let Some(class) = class_of(store, rv) {
                class.mark(alloc);
            }
            rv.mark_children(alloc);
            if let Some(module) = v.is_class_or_module()
                && !module.is_iclass()
            {
                store[module.id()].mark(alloc);
                store.mark_method_bodies(module.id(), alloc);
            }
        });
        found.retain(|ptr| !std::ptr::eq(ptr.as_ptr(), rv));
        found
    })
}

/// The hidden variable of an `InternalObjectWrapper`: what it wraps.
fn wrapped_name() -> IdentId {
    IdentId::get_id("/__object")
}

/// The object a program names by *obj*: what it wraps if it is an
/// `InternalObjectWrapper`, whose class is *wrapper*.
fn unwrap_internal(store: &Store, obj: Value, wrapper: ClassId) -> Value {
    if obj.class() == wrapper {
        obj.rvalue().get_ivar(store, wrapped_name()).unwrap_or(obj)
    } else {
        obj
    }
}

/// An Array of *found* for a program: an object of the interpreter's own,
/// or one of *internal*, is in an `InternalObjectWrapper`, whose class is
/// *wrapper*. Nothing collects on the way: only a safepoint does.
fn hand_out(
    globals: &mut Globals,
    found: Vec<std::ptr::NonNull<RValue>>,
    internal: &HashSet<u64>,
    wrapper: ClassId,
) -> Result<Value> {
    let mut res = Vec::with_capacity(found.len());
    for ptr in found {
        // SAFETY: a live cell the mark functions just reached.
        let rv = unsafe { ptr.as_ref() };
        let v = Value::from_rvalue_ref(rv);
        if is_internal(rv) || internal.contains(&v.id()) {
            let obj = Value::object(wrapper);
            globals.store.set_ivar(obj, wrapped_name(), v)?;
            res.push(obj);
        } else {
            handed_out(v);
            res.push(v);
        }
    }
    Ok(Value::array_from_vec(res))
}

///
/// Internal: `ObjectSpace.reachable_objects_from`. *wrapper* is the class
/// `InternalObjectWrapper`.
///
#[monoruby_builtin]
fn reachable_objects_from(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    obj: Value,
    wrapper: Value,
) -> Result<Value> {
    if obj.is_packed_value() {
        return Ok(Value::nil());
    }
    let wrapper = wrapper.as_class_id();
    let obj = unwrap_internal(&globals.store, obj, wrapper);
    let mut internal = HashSet::default();
    internal_state(&globals.store, obj.rvalue(), &mut internal);
    let found = references_of(&globals.store, obj.rvalue());
    hand_out(globals, found, &internal, wrapper)
}

///
/// Internal: `ObjectSpace.reachable_objects_from_root` as `[name, objects,
/// …]`.
///
#[monoruby_builtin]
fn reachable_objects_from_root(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    wrapper: Value,
) -> Result<Value> {
    let wrapper = wrapper.as_class_id();
    let mut internal = HashSet::default();
    literal_templates(&globals.store, &mut internal);
    let mut res = vec![];
    for (name, found) in crate::executor::root_references(globals, vm) {
        res.push(Value::string_from_str(name));
        res.push(hand_out(globals, found, &internal, wrapper)?);
    }
    Ok(Value::array_from_vec(res))
}

///
/// Internal: the type, address and `object_id` of what the
/// `InternalObjectWrapper` *obj* wraps.
///
#[monoruby_builtin]
fn internal_object_info(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    obj: Value,
) -> Result<Value> {
    if obj.is_packed_value() {
        return Err(MonorubyErr::argumenterr("not an internal object"));
    }
    let inner = unwrap_internal(&globals.store, obj, obj.class());
    let ty = HeapTypes::new(&globals.store).of(&globals.store, inner.rvalue());
    Ok(Value::array_from_vec(vec![
        Value::symbol_from_str(HEAP_TYPE_NAMES[ty as usize]),
        Value::integer(inner.id() as i64),
        Value::integer(globals.object_id(inner) as i64),
    ]))
}

/// CRuby's `ruby_value_type` of a heap object, as `count_objects` names
/// it. The types monoruby has no cell for (`T_SYMBOL`: every Symbol is an
/// immediate; `T_NODE`, `T_MOVED`, `T_ZOMBIE`, …) are left out.
#[derive(Clone, Copy, PartialEq, Eq)]
enum HeapType {
    Object,
    Class,
    Module,
    Float,
    String,
    Regexp,
    Array,
    Hash,
    Struct,
    Bignum,
    File,
    Data,
    Match,
    Complex,
    Rational,
    Imemo,
    IClass,
}

/// The names of [`HeapType`], in its order (CRuby's order of the types).
const HEAP_TYPE_NAMES: [&str; 17] = [
    "T_OBJECT",
    "T_CLASS",
    "T_MODULE",
    "T_FLOAT",
    "T_STRING",
    "T_REGEXP",
    "T_ARRAY",
    "T_HASH",
    "T_STRUCT",
    "T_BIGNUM",
    "T_FILE",
    "T_DATA",
    "T_MATCH",
    "T_COMPLEX",
    "T_RATIONAL",
    "T_IMEMO",
    "T_ICLASS",
];

/// The core classes whose instances are plain objects here, since the
/// class is written in Ruby, and `T_DATA` in CRuby.
const DATA_CLASSES_IN_RUBY: [&[&str]; 14] = [
    &["Thread", "Mutex"],
    &["Thread", "Queue"],
    &["Thread", "SizedQueue"],
    &["Thread", "ConditionVariable"],
    &["Monitor"],
    &["ThreadGroup"],
    &["TracePoint"],
    &["Random"],
    &["Dir"],
    &["File", "Stat"],
    &["Encoding"],
    &["Enumerator", "Lazy"],
    &["Enumerator", "Chain"],
    &["Enumerator", "Product"],
];

/// Tells the [`HeapType`] of the cells of a heap walk.
struct HeapTypes {
    /// The loaded ones of [`DATA_CLASSES_IN_RUBY`].
    data_classes: Vec<ClassId>,
    /// Whether the instances of a class are of one of those.
    is_data: HashMap<ClassId, bool>,
}

impl HeapTypes {
    fn new(store: &Store) -> Self {
        let data_classes = DATA_CLASSES_IN_RUBY
            .iter()
            .filter_map(|path| {
                path.iter().try_fold(OBJECT_CLASS, |class, name| {
                    let v = store.get_constant_noautoload(class, IdentId::get_id(name))?;
                    v.is_class_or_module().map(|m| m.id())
                })
            })
            .collect();
        Self {
            data_classes,
            is_data: HashMap::default(),
        }
    }

    fn of(&mut self, store: &Store, rv: &RValue) -> HeapType {
        match rv.ty() {
            ObjTy::CLASS | ObjTy::MODULE => {
                let module = Value::from_rvalue_ref(rv).as_class();
                if module.is_iclass() {
                    HeapType::IClass
                } else if rv.ty() == ObjTy::CLASS {
                    HeapType::Class
                } else {
                    HeapType::Module
                }
            }
            ObjTy::OBJECT => {
                let is_data = *self.is_data.entry(rv.class()).or_insert_with(|| {
                    let v = Value::from_rvalue_ref(rv);
                    self.data_classes.iter().any(|c| v.is_kind_of(store, *c))
                });
                if is_data {
                    HeapType::Data
                } else {
                    HeapType::Object
                }
            }
            ObjTy::EXCEPTION => HeapType::Object,
            ObjTy::BIGNUM => HeapType::Bignum,
            ObjTy::FLOAT => HeapType::Float,
            ObjTy::STRING => HeapType::String,
            ObjTy::ARRAY => HeapType::Array,
            ObjTy::RANGE | ObjTy::STRUCT => HeapType::Struct,
            // A Set is a Hash's table under another class.
            ObjTy::HASH if Value::from_rvalue_ref(rv).is_kind_of(store, SET_CLASS) => {
                HeapType::Data
            }
            ObjTy::HASH => HeapType::Hash,
            ObjTy::REGEXP => HeapType::Regexp,
            ObjTy::IO => HeapType::File,
            ObjTy::MATCHDATA => HeapType::Match,
            ObjTy::COMPLEX => HeapType::Complex,
            ObjTy::RATIONAL => HeapType::Rational,
            // CRuby's captured environments are imemo_env.
            ObjTy::FRAME => HeapType::Imemo,
            _ => HeapType::Data,
        }
    }
}

///
/// Internal: how many cells the heap has, how many of them are free and
/// how many hold an object of each type, `[:TOTAL, n, :FREE, n, :T_OBJECT,
/// n, …]`. As in CRuby, a type there is no object of is left out, and the
/// objects no program can reach (frames, the hidden roots of shared
/// buffers) are counted.
///
#[monoruby_builtin]
fn count_objects(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let mut types = HeapTypes::new(&globals.store);
    let mut counts = [0usize; HEAP_TYPE_NAMES.len()];
    let total = crate::alloc::ALLOC.with(|alloc| {
        let mut alloc = alloc.borrow_mut();
        alloc.for_each_live(|rv| counts[types.of(&globals.store, rv) as usize] += 1);
        alloc.available_slots()
    });
    let free = total - counts.iter().sum::<usize>();
    let pairs = [("TOTAL", total), ("FREE", free)].into_iter().chain(
        HEAP_TYPE_NAMES
            .into_iter()
            .zip(counts)
            .filter(|(_, n)| *n != 0),
    );
    Ok(Value::array_from_iter(pairs.flat_map(|(name, n)| {
        [Value::symbol_from_str(name), Value::integer(n as i64)]
    })))
}

///
/// Internal: how many `T_DATA` objects there are of each class, `[class,
/// n, …]`.
///
#[monoruby_builtin]
fn count_tdata_objects(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let store = &globals.store;
    let mut types = HeapTypes::new(store);
    let mut counts: indexmap::IndexMap<ClassId, usize> = Default::default();
    crate::alloc::ALLOC.with(|alloc| {
        alloc.borrow_mut().for_each_live(|rv| {
            if types.of(store, rv) == HeapType::Data {
                *counts.entry(rv.class()).or_default() += 1;
            }
        });
    });
    let mut by_class: indexmap::IndexMap<ClassId, usize> = Default::default();
    for (class, n) in counts {
        // A class `extend`ed objects share is not one a program may see.
        let mut module = store[class].get_module();
        while module.is_extension() || module.is_iclass() {
            module = module.superclass().unwrap();
        }
        *by_class.entry(module.id()).or_default() += n;
    }
    Ok(Value::array_from_iter(by_class.into_iter().flat_map(
        |(class, n)| [store[class].get_module().as_val(), Value::integer(n as i64)],
    )))
}

impl Globals {
    ///
    /// The bytes an object takes, CRuby's `rb_obj_memsize_of`: its cell and
    /// what it owns outside of it (`RValue::memsize`), with the tables of a
    /// class and the C data of an extension's object. 0 for an immediate.
    ///
    /// It may call into an extension, so not while the heap is walked.
    ///
    fn memsize_of(&self, v: Value) -> usize {
        match v.try_rvalue() {
            Some(rv) => self.memsize_in_walk(rv) + self.ext.native_size(v),
            None => 0,
        }
    }

    /// `memsize_of` without the C data of an extension's object, so that
    /// the walk itself runs nothing but this.
    fn memsize_in_walk(&self, rv: &RValue) -> usize {
        let tables = match Value::from_rvalue_ref(rv).is_class_or_module() {
            // An iclass has the id of the module it stands for, whose
            // tables they are.
            Some(module) if !module.is_iclass() => self.store[module.id()].memsize(),
            _ => 0,
        };
        rv.memsize() + tables
    }
}

/// Where an object was allocated, for a program to read.
struct AllocInfo {
    source: Option<(crate::ast::SourceInfoRef, usize)>,
    /// The class the method is defined in, when it has a name.
    class: Option<ClassId>,
    method: Option<IdentId>,
    generation: usize,
}

impl Globals {
    /// What was recorded when *rv* was allocated.
    fn alloc_info(&self, rv: &RValue) -> Option<AllocInfo> {
        let cell = rv as *const RValue as usize;
        let site = crate::alloc::ALLOC.with(|alloc| alloc.borrow().trace.as_ref()?.get(cell))?;
        let store = &self.store;
        let source = site
            .source
            .and_then(|func_id| store[func_id].is_iseq())
            .map(|iseq| {
                let info = &store[iseq];
                // SAFETY: only used once it is known to be in the bytecode.
                let pc = unsafe { BytecodePtr::from_raw(site.pc as *mut _) }
                    .filter(|pc| site.pc % 8 == 0 && info.contains_pc(*pc));
                let loc = match pc {
                    Some(pc) => info.sourcemap[info.get_pc_index(Some(pc)).to_usize()],
                    None => info.loc,
                };
                let line = info.sourceinfo.get_line(&loc) as usize;
                (info.sourceinfo.clone(), line)
            });
        // The outermost body of a frame that is in no method is the
        // program's or a class's.
        let method = site
            .method
            .filter(|func_id| !store[*func_id].is_toplevel() && !store[*func_id].is_classdef());
        let name = method
            .and_then(|func_id| store[func_id].name())
            .filter(|name| *name != IdentId::_MAIN);
        let class = name
            .and_then(|_| store[method?].owner_class().first().copied())
            .filter(|class| {
                store.get_module(*class).is_singleton().is_none()
                    && store[*class].get_name().is_some()
            });
        Some(AllocInfo {
            source,
            class,
            method: name,
            generation: site.generation(),
        })
    }
}

///
/// Internal: `ObjectSpace.trace_object_allocations_start`.
///
#[monoruby_builtin]
fn alloc_trace_start(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    super::tracepoint::start_alloc_trace(vm, globals);
    Ok(Value::nil())
}

///
/// Internal: `ObjectSpace.trace_object_allocations_stop`.
///
#[monoruby_builtin]
fn alloc_trace_stop(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    super::tracepoint::stop_alloc_trace(vm, globals);
    Ok(Value::nil())
}

///
/// Internal: `ObjectSpace.trace_object_allocations_clear`. Allocations go
/// on being recorded if they were.
///
#[monoruby_builtin]
fn alloc_trace_clear(
    _vm: &mut Executor,
    _globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    crate::alloc::ALLOC.with(|alloc| {
        if let Some(trace) = &mut alloc.borrow_mut().trace {
            trace.clear();
        }
    });
    Ok(Value::nil())
}

///
/// Internal: `[file, line, class path, method, generation]` of the
/// allocation of *obj*, or nil when it was not recorded.
///
#[monoruby_builtin]
fn alloc_info(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    obj: Value,
) -> Result<Value> {
    let Some(info) = obj.try_rvalue().and_then(|rv| globals.alloc_info(rv)) else {
        return Ok(Value::nil());
    };
    let store = &globals.store;
    let (path, line) = match &info.source {
        Some((source, line)) => (
            crate::globals::source_path_binary_value(source),
            Value::integer(*line as i64),
        ),
        None => (Value::nil(), Value::nil()),
    };
    Ok(Value::array_from_vec(vec![
        path,
        line,
        info.class.map_or(Value::nil(), |class| {
            Value::string(store.get_class_name(class))
        }),
        info.method.map_or(Value::nil(), Value::symbol),
        Value::integer(info.generation as i64),
    ]))
}

///
/// Internal: the bytes *obj* takes.
///
#[monoruby_builtin]
fn memsize_of(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    obj: Value,
) -> Result<Value> {
    Ok(Value::integer(globals.memsize_of(obj) as i64))
}

///
/// Internal: the bytes of all the objects, or of those that are `kind_of?`
/// *klass*. As in CRuby, the VM's own are not among them (iclasses, and the
/// captured frames that CRuby keeps in a T_IMEMO), but without a *klass*
/// the hidden root of a shared buffer is, or the buffer would be missing.
///
#[monoruby_builtin]
fn memsize_of_all(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    klass: Option<Value>,
) -> Result<Value> {
    let class = match klass {
        Some(v) => match v.is_class_or_module() {
            Some(module) => Some(module.id()),
            None => return Err(MonorubyErr::typeerr("class or module required")),
        },
        None => None,
    };
    let mut total = 0;
    let mut natives = vec![];
    let globals = &*globals;
    let mut types = HeapTypes::new(&globals.store);
    crate::alloc::ALLOC.with(|alloc| {
        alloc.borrow_mut().for_each_live(|rv| {
            if matches!(
                types.of(&globals.store, rv),
                HeapType::Imemo | HeapType::IClass
            ) {
                return;
            }
            let v = Value::from_rvalue_ref(rv);
            if let Some(class) = class
                && (rv.is_hidden_root() || !v.is_kind_of(&globals.store, class))
            {
                return;
            }
            total += globals.memsize_in_walk(rv);
            if rv.ty() == ObjTy::NATIVE {
                natives.push(v);
            }
        });
    });
    // Nothing is allocated on the way, so no collection can take one of
    // these before it is asked.
    total += natives
        .into_iter()
        .map(|v| globals.ext.native_size(v))
        .sum::<usize>();
    Ok(Value::integer(total as i64))
}

///
/// Internal: the bytes of the objects of each type, `[:T_OBJECT, n, …,
/// :TOTAL, n]`, those no program can reach included.
///
#[monoruby_builtin]
fn count_objects_size(
    _vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let globals = &*globals;
    let mut types = HeapTypes::new(&globals.store);
    let mut sizes = [0usize; HEAP_TYPE_NAMES.len()];
    let mut natives = vec![];
    crate::alloc::ALLOC.with(|alloc| {
        alloc.borrow_mut().for_each_live(|rv| {
            sizes[types.of(&globals.store, rv) as usize] += globals.memsize_in_walk(rv);
            if rv.ty() == ObjTy::NATIVE {
                natives.push(Value::from_rvalue_ref(rv));
            }
        });
    });
    sizes[HeapType::Data as usize] += natives
        .into_iter()
        .map(|v| globals.ext.native_size(v))
        .sum::<usize>();
    let total = sizes.iter().sum::<usize>();
    let pairs = HEAP_TYPE_NAMES
        .into_iter()
        .zip(sizes)
        .filter(|(_, n)| *n != 0)
        .chain([("TOTAL", total)]);
    Ok(Value::array_from_iter(pairs.flat_map(|(name, n)| {
        [Value::symbol_from_str(name), Value::integer(n as i64)]
    })))
}

///
/// Internal: put *counts*, `[key, count, …]`, into the Hash *result* and
/// answer it. The values it already has become 0 first, whatever their
/// keys are, as in CRuby.
///
#[monoruby_builtin]
fn store_counts(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    result: Value,
    counts: Value,
) -> Result<Value> {
    if !result.is_kind_of(&globals.store, HASH_CLASS) {
        return Err(MonorubyErr::typeerr("non-hash given"));
    }
    let mut hash = result.as_hash();
    let counts = counts.as_array();
    if !hash.is_empty() || !counts.is_empty() {
        result.ensure_not_frozen(&globals.store)?;
    }
    for key in hash.keys() {
        hash.insert(key, Value::integer(0), vm, globals)?;
    }
    for pair in counts.chunks(2) {
        hash.insert(pair[0], pair[1], vm, globals)?;
    }
    Ok(result)
}

extern "C" fn weakmap_alloc(class_id: ClassId, _globals: &mut Globals) -> Value {
    Value::new_weakmap(class_id)
}

/// The receiver's pairs, or a TypeError for a bare `allocate`-alike of
/// another class.
fn map_of<'a>(globals: &Globals, v: &'a Value) -> Result<&'a WeakMapInner> {
    match v.try_weakmap_inner() {
        Some(m) => Ok(m),
        None => Err(MonorubyErr::typeerr(format!(
            "wrong argument type {} (expected ObjectSpace::WeakMap)",
            v.builtin_class_name(&globals.store)
        ))
        .quoting(&globals.store, *v)),
    }
}

/// WeakMap#[](key) -> value or nil
#[monoruby_builtin]
fn weakmap_index(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let this = lfp.self_val();
    let m = map_of(globals, &this)?;
    Ok(m.get(arg0).unwrap_or_default())
}

/// WeakMap#[]=(key, value) -> nil
///
/// An immediate key is accepted and reads back, but has no cell to
/// watch, so the collector drops the pair on its next pass — CRuby
/// behaves the same way. The assignment answers nil, not the value.
#[monoruby_builtin]
fn weakmap_index_assign(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    map_of(globals, &lfp.self_val())?;
    lfp.self_val()
        .as_weakmap_inner_mut()
        .insert(arg0, arg1);
    Ok(Value::nil())
}

/// WeakMap#delete(key) { |key| } -> the value, the block's answer, or nil
#[monoruby_builtin]
fn weakmap_delete(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    map_of(globals, &lfp.self_val())?;
    if let Some(v) = lfp.self_val().as_weakmap_inner_mut().remove(arg0) {
        return Ok(v);
    }
    // A miss runs the block on the key, if one was given.
    match lfp.block() {
        Some(bh) => {
            let data = vm.get_block_data(globals, bh)?;
            vm.invoke_block(globals, &data, &[arg0])
        }
        None => Ok(Value::nil()),
    }
}

/// WeakMap#key?(key) -> bool
#[monoruby_builtin]
fn weakmap_key_p(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let this = lfp.self_val();
    let m = map_of(globals, &this)?;
    Ok(Value::bool(m.get(arg0).is_some()))
}

/// WeakMap#size -> Integer
#[monoruby_builtin]
fn weakmap_size(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let this = lfp.self_val();
    let m = map_of(globals, &this)?;
    Ok(Value::integer(m.len() as i64))
}

/// WeakMap#keys -> Array
#[monoruby_builtin]
fn weakmap_keys(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let this = lfp.self_val();
    let m = map_of(globals, &this)?;
    Ok(Value::array_from_iter(m.iter().map(|(k, _)| k)))
}

/// WeakMap#values -> Array
#[monoruby_builtin]
fn weakmap_values(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let this = lfp.self_val();
    let m = map_of(globals, &this)?;
    Ok(Value::array_from_iter(m.iter().map(|(_, v)| v)))
}

/// WeakMap#__entries -> [k1, v1, k2, v2, …] (private)
#[monoruby_builtin]
fn weakmap_entries(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let this = lfp.self_val();
    let m = map_of(globals, &this)?;
    let mut out = Vec::with_capacity(m.len() * 2);
    for (k, v) in m.iter() {
        out.push(k);
        out.push(v);
    }
    Ok(Value::array_from_vec(out))
}

#[cfg(test)]
mod tests {
    use crate::tests::*;

    /// The Arrays and Hashes that hold the state of a built-in object
    /// are not the program's: a block that empties "every" Array must
    /// leave a Queue as it is.
    #[test]
    fn each_object_skips_the_state_of_builtin_objects() {
        run_test_once(
            r##"
            q = Queue.new
            q << 7_654_321 << 22
            sq = SizedQueue.new(3)
            sq << 7_654_321
            Thread.current[:each_object_local] = 7_654_321
            f = Fiber.new { Thread.current[:in_fiber] = 7_654_321; Fiber.yield; Thread.current[:in_fiber] }
            f.resume
            t = Thread.new { Thread.current[:in_thread] = 7_654_321; Thread.stop; Thread.current[:in_thread] }
            Thread.pass until t.stop?
            GC.start
            seen = 0
            [Array, Hash].each do |c|
              ObjectSpace.each_object(c) do |a|
                next if a.frozen? || !(c == Array ? a.first == 7_654_321 : a.value?(7_654_321))
                a.clear
                seen += 1
              end
            end
            mine = [7_654_321]
            seen += 100 * ObjectSpace.each_object(Array).count { |a| a.equal?(mine) }
            t.run
            [seen, mine, q.size, q.pop, sq.size, Thread.current[:each_object_local], f.resume, t.value]
            "##,
        );
    }

    /// Nor is the template a literal is copied from: a change to it
    /// changed what the literal evaluates to.
    #[test]
    fn each_object_skips_the_templates_of_literals() {
        run_test_once(
            r##"
            literals = -> { [[7_654_321, 1], [[7_654_321, 2], [3]], { k: 7_654_321 }, { k: [7_654_321, 4] }] }
            before = literals.call.inspect
            GC.start
            [Array, Hash].each do |c|
              ObjectSpace.each_object(c) do |a|
                a.clear if !a.frozen? && (c == Array ? a.first : a[:k]) == 7_654_321
              end
            end
            [before == literals.call.inspect, literals.call]
            "##,
        );
    }

    /// The hidden root of a shared buffer is not an object of the
    /// program, but its views are, and so is a root a method answers.
    #[test]
    fn each_object_skips_the_roots_of_shared_buffers() {
        run_test_once(
            r##"
            s = "each_obj" * 50
            v = s[8, 300]
            a = Array.new(100) { _1 + 7_654_321 }
            b = a[1, 90]
            GC.start
            strings = 0
            ObjectSpace.each_object(String) { |x| strings += 1 if x.size >= 300 && x.start_with?("each_obj" * 30) }
            arrays = 0
            ObjectSpace.each_object(Array) { |x| arrays += 1 if x.size >= 90 && x[5].is_a?(Integer) && x[5] - x[0] == 5 && x[0] >= 7_654_321 }
            m = /_o/.match(s)
            str = m.string
            answered = ObjectSpace.each_object(String).any? { |x| x.equal?(str) }
            copy = str.dup
            copied = ObjectSpace.each_object(String).any? { |x| x.equal?(copy) }
            [strings, arrays, answered, copied, v.size, b.size]
            "##,
        );
    }

    /// `each_object` hands out every object on the heap, including the
    /// `Binding`s and `Proc`s that can write another frame's locals.
    /// That is safe, and it is worth a test rather than an argument.
    ///
    /// The JIT reads locals as rbp-relative stack slots only while a
    /// frame is *uncaptured* (`doc/jit_invariants.md` §3.5, I5).
    /// Taking a binding or capturing a proc promotes the frame to the
    /// heap and tombstones those slots, so a `Binding` can only ever
    /// name a frame the JIT has already stopped speculating about.
    /// This walk finds such capabilities; it never manufactures one.
    #[test]
    fn each_object_cannot_reach_an_uncaptured_frame() {
        run_tests(&[
            // A method that never captures: its locals are unreachable,
            // and it keeps computing the right answer.
            r#"
            def untouched
              secret = 7
              t = 0
              i = 0
              while i < 400
                t += secret
                i += 1
              end
              t
            end
            50.times { untouched }
            reachable = 0
            ObjectSpace.each_object(Binding) do |b|
              reachable += 1 if b.local_variables.include?(:secret)
            end
            [reachable, untouched]
            "#,
            // A local rewritten from outside, through `each_object`,
            // while the frame is still running its JIT-compiled loop —
            // the loop must see the new value from that iteration on.
            r#"
            def rewrite_from_outside
              ObjectSpace.each_object(Binding) do |b|
                b.local_variable_set(:x, 100) if b.local_variables.include?(:x)
              end
            end
            def live_frame
              x = 1
              b = binding
              total = 0
              i = 0
              while i < 400
                total += x
                i += 1
                rewrite_from_outside if i == 200
              end
              total
            end
            live_frame
            "#,
            // The same through a `Proc`'s binding rather than one taken
            // directly.
            r#"
            def via_proc
              ObjectSpace.each_object(Proc) do |pr|
                b = (pr.binding rescue nil)
                next unless b && b.local_variables.include?(:y)
                b.local_variable_set(:y, 100)
              end
            end
            def live_proc_frame
              y = 1
              keep = proc { y }
              total = 0
              i = 0
              while i < 400
                total += y
                i += 1
                via_proc if i == 200
              end
              total
            end
            live_proc_frame
            "#,
            // Walking everything, repeatedly, from inside hot code and
            // across collections, leaves the hot code's own arithmetic
            // alone.
            r#"
            def churn(n)
              acc = 0
              i = 0
              while i < n
                acc += i
                a = [i, i.to_s, {i => i}]
                acc += a.size
                i += 1
              end
              acc
            end
            swept = 0
            5.times do
              churn(200)
              ObjectSpace.each_object { |o| swept += 1 }
              GC.start
            end
            [swept > 0, churn(200) == (0...200).sum + 200 * 3]
            "#,
        ]);
    }

    /// `ObjectSpace::WeakKeyMap` (#1422), which did not exist.
    ///
    /// It is weak-key and *strong*-value, and unlike `WeakMap` it
    /// compares keys with `#hash` / `#eql?` rather than by identity.
    #[test]
    fn weak_key_map() {
        run_tests(&[
            // Equality semantics, and the first key is the one kept.
            r#"
            m = ObjectSpace::WeakKeyMap.new
            k1, k2 = %w[a a].map(&:upcase)
            m[k1] = 1
            [m[k2], m.key?(k2), m.getkey(k2).equal?(k1), m.getkey("X"), k1, k2]
            "#,
            // An equal key replaces the value, not the key, so the size
            // does not grow.
            r#"
            m = ObjectSpace::WeakKeyMap.new
            a, b, c = "foo", "bar", "bar"
            m[a] = 1; m[b] = 2; m[c] = 3
            [m[b], m[c], m.getkey(b).equal?(c), m.getkey(b).equal?(b), a, b, c]
            "#,
            // A key with no cell can never be collected, so it is
            // refused — and never found.
            r#"
            m = ObjectSpace::WeakKeyMap.new
            r = [1, 1.0, :a, true, false, nil].map do |k|
              begin
                m[k] = "x"
                :stored
              rescue ArgumentError => e
                e.message
              end
            end
            r << [m.getkey(1), m.getkey(:a), m.delete(1), m.key?(nil)]
            "#,
            // `#delete` answers the value, and runs the block on a miss.
            r#"
            m = ObjectSpace::WeakKeyMap.new
            k = "K"
            m[k] = 42
            got = []
            r1 = m.delete("K")
            r2 = m.delete(Object.new) { |key| got << key.class.to_s; 5 }
            r3 = m.delete(Object.new)
            [r1, r2, r3, got, m.key?(k), k]
            "#,
            // `#clear` and `#size`.
            r#"
            m = ObjectSpace::WeakKeyMap.new
            a, b = "a", "b"
            m[a] = 1; m[b] = 2
            [m.key?(a), m.clear.equal?(m), m.key?(a), m[a], a, b]
            "#,
            // `#inspect` shows the size and nothing else — the pairs are
            // weak, so rendering them would be a promise it cannot keep.
            r#"
            m = ObjectSpace::WeakKeyMap.new
            a = "foo"
            empty = m.inspect
            m[a] = 1
            one = m.inspect
            [!!(empty =~ /\A#<ObjectSpace::WeakKeyMap:0x[0-9a-f]+ size=0>\z/),
             !!(one =~ /\A#<ObjectSpace::WeakKeyMap:0x[0-9a-f]+ size=1>\z/),
             a]
            "#,
            // A key is compared by `#hash` first: a different hash never
            // reaches `#eql?`.
            r#"
            calls = []
            k = Object.new
            k.define_singleton_method(:hash) { calls << :hash; 42 }
            k.define_singleton_method(:eql?) { |o| calls << :eql; false }
            other = Object.new
            other.define_singleton_method(:hash) { 7 }
            m = ObjectSpace::WeakKeyMap.new
            m[other] = 1
            [m[k], calls, other.class.to_s]
            "#,
            // An identical key finds itself even when `#eql?` says no.
            r#"
            k = Object.new
            k.define_singleton_method(:eql?) { |o| false }
            m = ObjectSpace::WeakKeyMap.new
            m[k] = 7
            [m[k], m.key?(k), m.getkey(k).equal?(k)]
            "#,
            // A value reachable only from the map survives a collection:
            // that is the whole difference from `WeakMap`.
            r#"
            m = ObjectSpace::WeakKeyMap.new
            key = "held"
            m[key] = "value that only the map holds"
            GC.start
            [m[key], m.key?(key), key]
            "#,
        ]);
        // A key with no `#hash` cannot be stored.
        run_test_error(
            r#"ObjectSpace::WeakKeyMap.new[BasicObject.new] = 1"#,
        );
    }

    /// A `WeakKeyMap` lookup calls `#hash` and `#eql?` — collecting, here
    /// — while it scans the keys. The keys it has not looked at yet stay
    /// reachable meanwhile, though the map holds them weakly, and the
    /// pair found is the one of the key that matched, however the
    /// collection rearranged the map.
    #[test]
    fn weak_key_map_lookup_survives_collections() {
        run_test_once(
            r##"
            class WkGcKey
              attr_reader :v
              attr_accessor :gc
              def initialize(v, gc = true) = (@v = v; @gc = gc)
              def hash
                if @gc
                  GC.start
                  $wk_junk = Array.new(2000) { [_1] }
                end
                @v.hash
              end
              def eql?(o) = o.is_a?(WkGcKey) && o.v == v
            end
            # Keys nothing else holds, freed by the first `#hash` of a scan.
            def wk_gc_dead_keys
              m = ObjectSpace::WeakKeyMap.new
              keep = WkGcKey.new(:kept)
              m[keep] = :kept_value
              5.times { |i| m[WkGcKey.new(i)] = i }
              [m[WkGcKey.new(:kept)], m.key?(WkGcKey.new(:kept)), m.getkey(WkGcKey.new(:kept)).equal?(keep)]
            end
            # A collection in the middle of a scan that would drop the
            # first pair and move the others down.
            def wk_gc_moved_pairs
              m = ObjectSpace::WeakKeyMap.new
              m[WkGcKey.new(:a, false)] = :a_value
              live = WkGcKey.new(:b, false)
              m[live] = :b_value
              c = WkGcKey.new(:c, false)
              m[c] = :c_value
              live.gc = true
              r = [m[WkGcKey.new(:b, false)]]
              b2 = WkGcKey.new(:b, false)
              m[b2] = :b2
              r << m[c] << m.getkey(live).equal?(b2) << m.delete(WkGcKey.new(:b, false)) << m[c]
            end
            [wk_gc_dead_keys, wk_gc_moved_pairs]
            "##,
        );
    }

    /// The `WeakMap` corners its own specs cover, which were failing
    /// alongside the missing `WeakKeyMap`.
    #[test]
    fn weak_map_each_delete_and_inspect() {
        run_tests(&[
            // `#delete` runs the block on a miss, as `WeakKeyMap`'s does.
            r#"
            m = ObjectSpace::WeakMap.new
            k, v = Object.new, Object.new
            m[k] = v
            [m.delete(k).equal?(v), m.delete(Object.new) { |key| 5 },
             m.delete(Object.new), m.key?(k)]
            "#,
            // `#each` is not an Enumerator without a block: an empty map
            // answers itself, a non-empty one raises on the first pair.
            r#"
            m = ObjectSpace::WeakMap.new
            r = [m.each.equal?(m), m.each_key.equal?(m), m.each_value.equal?(m)]
            k, v = "k", "v"
            m[k] = v
            r << [(m.each rescue $!.class.to_s),
                  (m.each_key rescue $!.class.to_s),
                  (m.each_value rescue $!.class.to_s)]
            r << k << v
            "#,
            // It is Enumerable, which needs the include to happen after
            // the module exists.
            r#"ObjectSpace::WeakMap.include?(Enumerable)"#,
            // `#inspect` shows the pairs, and an empty map shows none.
            r#"
            m = ObjectSpace::WeakMap.new
            empty = m.inspect
            k, v = Object.new, Object.new
            m[k] = v
            one = m.inspect
            [!!(empty =~ /\A#<ObjectSpace::WeakMap:0x[0-9a-f]+>\z/),
             !!(one =~ /\A#<ObjectSpace::WeakMap:0x[0-9a-f]+: #<Object:0x[0-9a-f]+> => #<Object:0x[0-9a-f]+>>\z/),
             k.class.to_s, v.class.to_s]
            "#,
        ]);
    }

    /// `ObjectSpace.each_object` (#1422). It answered nothing at all —
    /// `builtins/object_space.rb` said so in as many words — where
    /// CRuby walks the heap.
    #[test]
    fn each_object_walks_the_heap() {
        // Each expression builds its own class so the counts do not
        // depend on what else the process happens to be holding.
        run_tests(&[
            // The instances of a fresh class, and the count `each_object`
            // answers.
            r#"
            k = Class.new
            a, b = k.new, k.new
            n = ObjectSpace.each_object(k) { |o| }
            found = []
            ObjectSpace.each_object(k) { |o| found << o.equal?(a) || o.equal?(b) }
            [n, found.size, found.all?, a.class == k, b.class == k]
            "#,
            // No block answers an Enumerator, and `each` on it counts
            // the same.
            r#"
            k = Class.new
            o = k.new
            e = ObjectSpace.each_object(k)
            [e.class.to_s, e.each {}, e.to_a.size, e.to_a.first.equal?(o)]
            "#,
            // An object reachable only from a constant, a global, an
            // Array, a Hash key and an ivar is still on the heap.
            r#"
            k = Class.new
            K = k.new
            $each_object_global = k.new
            arr = [k.new]
            h = {k.new => 1}
            holder = Object.new
            holder.instance_variable_set(:@x, k.new)
            n = ObjectSpace.each_object(k) { |o| }
            [n, arr.size, h.size, holder.instance_variable_get(:@x).class == k]
            "#,
            // A class is found by `each_object(Class)`, a module by
            // `each_object(Module)` — and a class is a Module too.
            r#"
            k = Class.new
            m = Module.new
            [ObjectSpace.each_object(Class).include?(k),
             ObjectSpace.each_object(Module).include?(m),
             ObjectSpace.each_object(Module).include?(k),
             ObjectSpace.each_object(Class).include?(m)]
            "#,
            // A singleton class is walked; the *hidden* metaclass above
            // one is not, which is the only thing CRuby's walk hides
            // among classes.
            r#"
            k = Class.new
            sclass = k.new.singleton_class
            meta = k.singleton_class
            hidden = Class.new.singleton_class
            ancestors = ObjectSpace.each_object(Class).select { |c| hidden.is_a?(c) }
            [ObjectSpace.each_object(meta).to_a.include?(sclass),
             ancestors.find { |h| h.inspect.include?(hidden.inspect) }.nil?]
            "#,
            // The block is free to allocate: the walk hands back a
            // snapshot rather than iterating the live heap. The instances
            // are held, so a collection before the walk (any safepoint,
            // under gc-stress) cannot take them.
            r#"
            k = Class.new
            held = Array.new(3) { k.new }
            seen = 0
            ObjectSpace.each_object(k) { |o| seen += 1; 200.times { Object.new } }
            seen >= 3
            "#,
            // Every object of a class with no instances at all.
            r#"
            k = Class.new
            [ObjectSpace.each_object(k) { |o| }, ObjectSpace.each_object(k).to_a]
            "#,
        ]);
    }
}

extern "C" fn weakkeymap_alloc(class_id: ClassId, _globals: &mut Globals) -> Value {
    Value::new_weakkeymap(class_id)
}

///
/// The key the map holds that is `eql?` to `key`, by CRuby's rule for a
/// `WeakKeyMap`: `#hash` first, then `#eql?`. The caller finds its pair
/// with [`weakkeymap_position`].
///
/// An immediate — Integer, Float, Symbol, `true`, `false`, `nil` — is
/// never a key, because it has no cell and so can never be collected;
/// CRuby refuses to store under one and answers `nil` for every lookup.
/// That check is the caller's, since only `#[]=` raises for it.
///
/// The scan is linear. A weak map is a registry of a few entries, which
/// is the same reasoning `WeakMap` records for its own identity scan,
/// and it keeps the comparison in one place — `#eql?` can run arbitrary
/// Ruby, which a hash table would have to do while rehashing too.
///
/// That Ruby can collect, and a collection breaks the pairs whose keys
/// died and compacts the map, so the scan reads the keys from a
/// snapshot it keeps on the temp stack, and answers a key rather than
/// a position in the map.
///
fn weakkeymap_find(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    key: Value,
) -> Result<Option<Value>> {
    if key.try_rvalue().is_none() {
        return Ok(None);
    }
    let entries: Vec<Value> = map_of(globals, &self_val)?
        .entries()
        .iter()
        .map(|(k, _)| *k)
        .collect();
    // Identity first, so a key finds itself however its `#eql?`
    // behaves — CRuby has an example for exactly that.
    if entries.iter().any(|k| k.id() == key.id()) {
        return Ok(Some(key));
    }
    vm.with_temp_scope(|vm| {
        // The map holds its keys weakly, so nothing but the temp stack
        // keeps the snapshot's alive while `#hash` and `#eql?` run.
        for &k in &entries {
            vm.temp_push(k);
        }
        // Then `#hash`, once, on the key being looked up. A key with no
        // `#hash` fails here, which is what makes `map[BasicObject.new]
        // = 1` a NoMethodError rather than a stored pair. Its answer is
        // compared after each of the other calls, so it is kept too.
        let hash = IdentId::get_id("hash");
        let key_hash = vm.invoke_method_inner(globals, hash, key, &[], None, None)?;
        vm.temp_push(key_hash);
        for k in entries {
            let k_hash = vm.invoke_method_inner(globals, hash, k, &[], None, None)?;
            if !vm.eq_values_funcall(globals, k_hash, key_hash)?.as_bool() {
                continue;
            }
            // `#eql?` goes to the key being looked up, not the one held:
            // CRuby asks the argument, and the specs check that the
            // stored key is never asked.
            let eq =
                vm.invoke_method_inner(globals, IdentId::get_id("eql?"), key, &[k], None, None)?;
            if eq.as_bool() {
                return Ok(Some(k));
            }
        }
        Ok(None)
    })
}

/// Where the map holds *key* now, by identity. The lookup that found
/// it ran Ruby, which may have removed it, or moved the pairs after a
/// collection broke others; a key no longer held is a miss.
fn weakkeymap_position(globals: &Globals, self_val: Value, key: Value) -> Result<Option<usize>> {
    Ok(map_of(globals, &self_val)?
        .entries()
        .iter()
        .position(|(k, _)| k.id() == key.id()))
}

/// The pair of *self_val* whose key is `eql?` to *key*, as its position
/// in the map ([`weakkeymap_find`], then [`weakkeymap_position`]).
fn weakkeymap_find_position(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    key: Value,
) -> Result<Option<usize>> {
    match weakkeymap_find(vm, globals, self_val, key)? {
        Some(found) => weakkeymap_position(globals, self_val, found),
        None => Ok(None),
    }
}

/// WeakKeyMap#[](key) -> the value, or nil
#[monoruby_builtin]
fn weakkeymap_index(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    map_of(globals, &self_val)?;
    let found = weakkeymap_find_position(vm, globals, self_val, arg0)?;
    Ok(match found {
        Some(i) => map_of(globals, &self_val)?.entries()[i].1,
        None => Value::nil(),
    })
}

/// WeakKeyMap#[]=(key, value) -> value
#[monoruby_builtin]
fn weakkeymap_index_assign(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let mut self_val = lfp.self_val();
    map_of(globals, &self_val)?;
    let (key, value) = (arg0, arg1);
    // A key with no cell can never be collected, so the pair could
    // never be cleared and the map would leak. CRuby refuses it.
    if key.try_rvalue().is_none() {
        return Err(MonorubyErr::argumenterr(
            "WeakKeyMap keys must be garbage collectable",
        ));
    }
    // The lookup calls `#hash` on the key, so one that has none fails
    // there — `map[BasicObject.new] = 1` is a NoMethodError.
    match weakkeymap_find_position(vm, globals, self_val, key)? {
        // An equal key replaces the one already held, as well as its
        // value: CRuby's newest key wins, so `#getkey` afterwards
        // answers the one stored most recently rather than the first.
        Some(i) => self_val.as_weakmap_inner_mut().set_at(i, key, value),
        None => self_val.as_weakmap_inner_mut().push(key, value),
    }
    // The values are the strong half here, so an old map taking a young
    // one has to be remembered for the next minor collection.
    self_val.write_barrier(value);
    Ok(value)
}

/// WeakKeyMap#getkey(key) -> the key the map holds, or nil
#[monoruby_builtin]
fn weakkeymap_getkey(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    map_of(globals, &self_val)?;
    let found = weakkeymap_find_position(vm, globals, self_val, arg0)?;
    Ok(match found {
        Some(i) => map_of(globals, &self_val)?.entries()[i].0,
        None => Value::nil(),
    })
}

/// WeakKeyMap#key?(key) -> bool
#[monoruby_builtin]
fn weakkeymap_key_p(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    map_of(globals, &self_val)?;
    let found = weakkeymap_find_position(vm, globals, self_val, arg0)?;
    Ok(Value::bool(found.is_some()))
}

/// WeakKeyMap#delete(key) { |key| } -> the value, the block's answer, or nil
#[monoruby_builtin]
fn weakkeymap_delete(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    key: Value,
) -> Result<Value> {
    let mut self_val = lfp.self_val();
    map_of(globals, &self_val)?;
    if let Some(i) = weakkeymap_find_position(vm, globals, self_val, key)? {
        return Ok(self_val.as_weakmap_inner_mut().remove_at(i));
    }
    // A miss runs the block on the key, if one was given.
    match lfp.block() {
        Some(bh) => {
            let data = vm.get_block_data(globals, bh)?;
            vm.invoke_block(globals, &data, &[key])
        }
        None => Ok(Value::nil()),
    }
}

/// WeakKeyMap#clear -> self
#[monoruby_builtin]
fn weakkeymap_clear(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let mut self_val = lfp.self_val();
    map_of(globals, &self_val)?;
    self_val.as_weakmap_inner_mut().clear();
    Ok(self_val)
}

/// WeakKeyMap#inspect -> String
///
/// CRuby shows the size and nothing else — the pairs are weak, so
/// rendering them would be a promise it cannot keep.
#[monoruby_builtin]
fn weakkeymap_inspect(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_val = lfp.self_val();
    map_of(globals, &self_val)?;
    let name = globals
        .store
        .get_class_name(self_val.real_class(&globals.store).id());
    Ok(Value::string_sprintf(format!(
        "#<{name}:0x{:016x} size={}>",
        self_val.id(),
        map_of(globals, &self_val)?.len()
    )))
}

/// `#<ClassName:0xaddr>` for an object, without dispatching.
///
/// A weak map's halves may be `BasicObject`s, which have no `#inspect`
/// — and calling one would run Ruby while rendering a map whose pairs
/// the collector may break. CRuby renders them the same way, with
/// `rb_any_to_s`.
fn plain_inspect(globals: &Globals, v: Value) -> String {
    match v.try_rvalue() {
        Some(_) => format!(
            "#<{}:0x{:016x}>",
            globals.store.get_class_name(v.real_class(&globals.store).id()),
            v.id()
        ),
        // An immediate has no address to show, so it renders itself.
        None => v.inspect(&globals.store),
    }
}

/// WeakMap#inspect -> String
///
/// CRuby shows the pairs: `#<ObjectSpace::WeakMap:0xaddr: k => v, …>`,
/// and just `#<ObjectSpace::WeakMap:0xaddr>` when there are none.
#[monoruby_builtin]
fn weakmap_inspect(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let pairs: Vec<(Value, Value)> = map_of(globals, &self_val)?.iter().collect();
    let name = globals
        .store
        .get_class_name(self_val.real_class(&globals.store).id());
    let head = format!("#<{name}:0x{:016x}", self_val.id());
    if pairs.is_empty() {
        return Ok(Value::string_sprintf(format!("{head}>")));
    }
    let body = pairs
        .iter()
        .map(|(k, v)| format!("{} => {}", plain_inspect(globals, *k), plain_inspect(globals, *v)))
        .collect::<Vec<_>>()
        .join(", ");
    Ok(Value::string_sprintf(format!("{head}: {body}>")))
}
