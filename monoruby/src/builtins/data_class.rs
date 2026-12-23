use super::struct_class::{
    eq, eql, get_members, hash, members, qualified_real_class_name, struct_members,
};
use super::*;

/// `Data` (Ruby 3.2+ value objects). The class itself is defined here in
/// Rust so that `Data.define` can produce *real* `Data` subclasses (CRuby:
/// `Measure.ancestors` includes `Data`, and `Data.instance_method(:initialize)`
/// can be bound to any defined-class instance). Storage reuses the Struct
/// slot machinery (`ObjTy::STRUCT` + `define_struct_class`), so member
/// readers JIT-compile to the same direct slot loads as Struct readers.
///
/// The split with `builtins/data.rb`:
/// * Rust (here): the class factory (`__define_class`), slot install +
///   freeze (`__data_init`), the common cases of `new` / `[]` / `with` /
///   `initialize` (`data_new`, `data_with`, `__data_fill`: the arguments
///   are exactly the members), and the identity-sensitive primitives
///   (`inspect`, `==`, `eql?`, `!=`, `hash`, `members`, `deconstruct`) —
///   these need slot access and the recursion guards — and `to_h` /
///   `deconstruct_keys`, shared with Struct as in CRuby.
/// * Ruby (`data.rb`): `define`'s member validation, the rest of
///   `new`/`[]` (positional→keyword coercion for a user `initialize`),
///   keyword validation and its messages (`initialize`), `with` through a
///   user `initialize`.
pub(super) fn init(globals: &mut Globals) {
    let klass = globals.define_class_under_obj("Data");
    let cid = klass.id();
    // Like Struct, `Data` itself is not allocatable; only classes produced
    // by `Data.define` get the slot allocator (via `define_struct_class`).
    globals.store[cid].clear_alloc_func();
    // CRuby: `rb_undef_method(CLASS_OF(rb_cData), "new")`. `Data.new` (and
    // `new` on a plain `class X < Data` subclass) is a NoMethodError, not
    // `Class#new` failing in the allocator; the classes `Data.define`
    // makes get a `new` of their own (`data_define_class`).
    // (`Class#new` is not defined yet: no ancestry check.)
    let meta = globals.store.get_metaclass(cid).id();
    globals.add_empty_method(meta, IdentId::NEW, Visibility::Undefined);
    globals.define_builtin(
        cid,
        builtin_sig("__define_class", DATA_DEFINE_CLASS_SIG).class_method(),
    );
    globals.define_builtin(cid, builtin_sig("__data_init", DATA_INIT_SIG));
    globals.define_builtin(cid, builtin_sig("__data_fill", DATA_FILL_SIG).private());
    globals.define_builtin(cid, builtin_sig("with", DATA_WITH_SIG));
    globals.define_builtin_func(cid, "inspect", data_inspect, 0);
    globals.define_builtin_func(cid, "==", eq, 1);
    globals.define_builtin_func(cid, "eql?", eql, 1);
    globals.define_builtin_func(cid, "hash", hash, 0);
    globals.define_builtin_func(cid, "members", members, 0);
    globals.define_builtin_func(cid, "deconstruct", deconstruct, 0);
    super::struct_class::define_to_h_and_deconstruct_keys(globals, cid);
    let init_copy_fid = globals.define_builtin(
        cid,
        builtin_sig("initialize_copy", INITIALIZE_COPY_SIG).private(),
    );
    globals.store.set_data_initialize_copy(init_copy_fid);
}

///
/// ### Data#initialize_copy
///
/// - initialize_copy(orig) -> self
///
/// Struct's, and the copy is frozen: `dup`, and `clone(freeze: false)`
/// too, answer a frozen Data.
#[monoruby_builtin]
fn initialize_copy(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    orig: Value,
) -> Result<Value> {
    let mut self_val = lfp.self_val();
    super::struct_class::struct_init_copy(globals, self_val, orig)?;
    self_val.set_frozen();
    Ok(self_val)
}

/// Whether `class_id` is a `Data` subclass — i.e. its instances are the
/// frozen value objects `Data.define` produces. `Marshal` needs this:
/// CRuby freezes a `Data` it loads, but not a `Struct`.
pub(crate) fn is_data_subclass(store: &Store, class_id: ClassId) -> bool {
    match data_class_id(store) {
        Some(data) => derives_from(store, class_id, data),
        None => false,
    }
}

/// The `ClassId` of `::Data`, looked up via the constant so no reserved
/// builtin id is needed.
fn data_class_id(store: &Store) -> Option<ClassId> {
    store
        .get_constant_noautoload(OBJECT_CLASS, IdentId::get_id("Data"))
        .and_then(|v| v.is_class_or_module())
        .map(|m| m.id())
}

/// Whether `class_id`'s superclass chain reaches `target`.
///
/// The walk follows the ancestor *objects*. Re-looking each step's id up
/// in `store` instead would spin forever on a chain that passes through
/// an iclass: an iclass reports the included module's id, and that
/// module's own entry leads back into the same chain — a `Struct`
/// subclass (`Struct` includes `Enumerable`) hung `Data#inspect` and
/// `Marshal.load` that way.
fn derives_from(store: &Store, class_id: ClassId, target: ClassId) -> bool {
    let mut module = store[class_id].get_module();
    loop {
        if !module.is_iclass() && module.id() == target {
            return true;
        }
        match module.superclass() {
            Some(s) => module = s,
            None => return false,
        }
    }
}

///
/// Data.__define_class(superclass, members) -> Class
///
/// The low-level factory behind `Data.define`: creates an anonymous
/// slot-storage class inheriting `superclass` (normally `Data` itself, or
/// the receiver when `define` is called on a plain `class X < Data`),
/// stores `/members`, installs the per-member slot readers (firing
/// `method_added` like `attr_reader` would), and defines the class-level
/// `members`. `new`/`[]`/validation are layered in Ruby (`data.rb`).
#[monoruby_builtin]
fn data_define_class(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    let superclass = arg0.as_class();
    let members_arg = arg1.as_array();
    let m = globals.store.define_struct_class(None, superclass);
    let class_id = m.id();
    let new_class = m.as_val();

    let members = ArrayInner::from_iter(members_arg.iter().cloned());
    let inline = members.len() <= crate::value::STRUCT_INLINE_SLOTS;
    globals
        .store
        .set_ivar(new_class, IdentId::_MEMBERS, Value::array(members))?;

    // Readers only — Data is immutable, so no writers are installed;
    // `__data_init` stores through the slots directly.
    for (i, arg) in members_arg.iter().enumerate() {
        let name = arg.expect_symbol_or_to_str(vm, globals)?;
        globals.define_struct_reader(class_id, name, i as u16, inline, Visibility::Public);
        vm.invoke_method_added(globals, class_id, name, None)?;
    }

    // Class-level `members` goes on the defined class's metaclass (NOT on
    // `Data`): a plain `class X < Data` subclass must not respond to it.
    globals.define_builtin_class_func(class_id, "members", struct_members, 0);
    // So do `new` / `[]` (CRuby's `rb_data_s_new` on the defined class).
    globals.define_builtin(
        class_id,
        builtin_sig("new", DATA_NEW_SIG)
            .class_method()
            .aliases(&["[]"]),
    );
    // CRuby's `setup_data`: the defined class has a singleton `inspect`
    // (`P.singleton_methods` lists it; it reads as `Module#inspect`), and
    // `define` is undefined on it, so `P.define` is a NoMethodError rather
    // than a subclass of `P`. A plain `class X < Data` keeps `define`.
    globals.define_builtin_class_func(class_id, "inspect", super::module::tos, 0);
    let meta = globals.store.get_metaclass(class_id).id();
    globals.undef_method_for_class(meta, IdentId::get_id("define"))?;

    Ok(new_class)
}

///
/// Data#__data_init(values) -> nil
///
/// Store `values` (already validated/ordered by the Ruby layer) into the
/// member slots and freeze the receiver. This is the tail of
/// `Data#initialize`, split out so slot access stays in Rust.
#[monoruby_builtin]
fn data_init(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let mut self_val = lfp.self_val();
    let values = arg0.as_array();
    for (i, v) in values.iter().enumerate() {
        self_val.set_struct_slot(i, *v);
    }
    self_val.set_frozen();
    Ok(Value::nil())
}

///
/// Whether instances of `class_id` are initialized by `Data#initialize`
/// itself: then `new` and `with` may fill the slots directly, as nothing
/// else could see the keywords it would have been handed.
///
fn base_initialize(store: &Store, class_id: ClassId) -> bool {
    match data_class_id(store) {
        Some(data) => store
            .check_method_for_class(class_id, IdentId::INITIALIZE)
            .is_some_and(|entry| entry.owner() == data),
        None => false,
    }
}

///
/// The member values of keywords `kw` in declaration order, when its keys
/// are exactly the `members` as Symbols: what `Data#initialize` accepts
/// with nothing to convert and no message to compose. `None` for anything
/// else (a missing, unknown or String key), which the Ruby side handles.
///
fn values_of_kw(members: &[Value], kw: Value) -> Option<Vec<Value>> {
    let h = kw.try_hash_ty()?;
    if h.len() != members.len() {
        return None;
    }
    let mut values = vec![None; members.len()];
    for (k, v) in h.iter() {
        let k = k.try_symbol()?;
        let i = members.iter().position(|m| m.try_symbol() == Some(k))?;
        values[i] = Some(v);
    }
    // Distinct keys of the right count, each a member: every slot is set.
    values.into_iter().collect()
}

/// A frozen instance of `class_id` holding `values`, or `None` when the
/// class has no allocator (the Ruby side then raises as CRuby does).
fn new_filled(globals: &mut Globals, class_id: ClassId, values: &[Value]) -> Option<Value> {
    let alloc = globals.store[class_id].alloc_func()?;
    let mut obj = alloc(class_id, globals);
    for (i, v) in values.iter().enumerate() {
        obj.set_struct_slot(i, *v);
    }
    obj.set_frozen();
    Some(obj)
}

///
/// D.new(*args, **kw) / D[*args, **kw] -> D
///
/// CRuby's `rb_data_s_new`. When `initialize` is `Data#initialize` and
/// the arguments are exactly the members, by position or by Symbol
/// keyword, the instance is made here. Everything else — a user
/// `initialize` (which gets the positionals as keywords), missing or
/// unknown members, String keys, both kinds of argument — goes through
/// `Data.__data_alloc_init` in `data.rb`.
#[monoruby_builtin]
fn data_new(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
    #[kw_rest] kw: Option<Value>,
) -> Result<Value> {
    // No keywords (or `**{}`) reads as nil, or an empty Hash.
    let kw = kw.filter(|kw| kw.try_hash_ty().is_some_and(|h| h.len() != 0));
    let klass = lfp.self_val().as_class();
    let class_id = klass.id();
    let members = get_members(&globals.store, klass)?;
    if !args.is_empty() {
        // Positionals and keywords do not mix: the keyword Hash counts
        // as one more positional.
        if kw.is_some() {
            return Err(MonorubyErr::wrong_number_of_arg(0, args.len() + 1));
        }
        if args.len() > members.len() {
            return Err(MonorubyErr::wrong_number_of_arg_range(
                args.len(),
                0..=members.len(),
            ));
        }
    }
    if base_initialize(&globals.store, class_id) {
        let values = match kw {
            None if args.len() == members.len() => Some(args.to_vec()),
            Some(kw) if args.is_empty() => values_of_kw(&members, kw),
            _ => None,
        };
        if let Some(values) = values
            && let Some(obj) = new_filled(globals, class_id, &values)
        {
            return Ok(obj);
        }
    }
    let kw = kw.unwrap_or_else(|| Value::hash_from_inner(HashmapInner::default()));
    let data = data_class_id(&globals.store).unwrap();
    vm.invoke_method_inner(
        globals,
        IdentId::get_id("__data_alloc_init"),
        globals.store[data].get_module().as_val(),
        &[klass.as_val(), args.as_val(), kw],
        lfp.block(),
        None,
    )
}

///
/// Data#with(**kw) -> Data
///
/// CRuby's `rb_data_with`: no keywords is `self`; otherwise a new
/// instance of the class with the given members replaced. Made here when
/// `initialize` is `Data#initialize` and every key is a member Symbol;
/// the rest goes through `Data#__data_with` in `data.rb`, which runs
/// `initialize` as CRuby does.
#[monoruby_builtin]
fn data_with(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[kw_rest] kw: Option<Value>,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let Some(kw) = kw.filter(|kw| kw.try_hash_ty().is_some_and(|h| h.len() != 0)) else {
        return Ok(self_val);
    };
    let class_id = self_val.real_class(&globals.store).id();
    if base_initialize(&globals.store, class_id)
        && let Some(slots) = self_val.try_struct()
    {
        let members = get_members(&globals.store, globals.store[class_id].get_module())?;
        let mut values: Vec<Value> = (0..members.len())
            .map(|i| slots.try_get(i).unwrap_or_default())
            .collect();
        let mut all_members = true;
        for (k, v) in kw.as_hash().iter() {
            match k
                .try_symbol()
                .and_then(|k| members.iter().position(|m| m.try_symbol() == Some(k)))
            {
                Some(i) => values[i] = v,
                None => {
                    all_members = false;
                    break;
                }
            }
        }
        if all_members && let Some(obj) = new_filled(globals, class_id, &values) {
            return Ok(obj);
        }
    }
    // `rb_struct_to_h` itself, as CRuby's `rb_data_with` calls it: a
    // `to_h` override does not count.
    let h = super::struct_class::to_h_noblock(vm, globals, self_val)?;
    vm.invoke_method_inner(
        globals,
        IdentId::get_id("__data_with"),
        self_val,
        &[h, kw],
        None,
        None,
    )
}

///
/// Data#__data_fill(kw) -> bool
///
/// `Data#initialize`'s common case: when the keywords are exactly the
/// members as Symbols, store them and freeze the receiver (true).
/// Otherwise nothing is touched (false) and the Ruby side validates.
#[monoruby_builtin]
fn data_fill(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    kw: Value,
) -> Result<Value> {
    let mut self_val = lfp.self_val();
    let class = globals.store[self_val.real_class(&globals.store).id()].get_module();
    let members = get_members(&globals.store, class)?;
    if self_val
        .try_struct()
        .is_none_or(|s| s.len() < members.len())
    {
        return Ok(Value::bool(false));
    }
    match values_of_kw(&members, kw) {
        Some(values) => {
            for (i, v) in values.into_iter().enumerate() {
                self_val.set_struct_slot(i, v);
            }
            self_val.set_frozen();
            Ok(Value::bool(true))
        }
        None => Ok(Value::bool(false)),
    }
}

///
/// Data#deconstruct -> Array
///
/// Member values in declaration order, read straight from the slots
/// (reader overrides do not affect it, matching CRuby).
#[monoruby_builtin]
fn deconstruct(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let mut v = Vec::new();
    if let Some(s) = self_val.try_struct() {
        for i in 0..s.len() {
            v.push(s.get(i));
        }
    }
    Ok(Value::array_from_vec(v))
}

///
/// Data#inspect / Data#to_s (aliased in data.rb)
///
/// `#<data Name amount=42, unit="km">`. The class label follows Struct's
/// rules (fully-qualified real path; dropped entirely when any path
/// segment is anonymous; a user-defined `#name` is never consulted).
/// Recursive structures render the repeated member as
/// `#<data Name:...>` — with `#<Class:0x...>` in place of `Name` for an
/// anonymous class — matching CRuby.
#[monoruby_builtin]
fn data_inspect(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let store = &globals.store;
    let open = match data_class_label(store, self_val.real_class(store).id()) {
        Some(name) => format!("#<data {name}"),
        None => "#<data".to_string(),
    };
    let recursive = recursive_struct_label(store, self_val);
    super::struct_class::inspect_members(vm, globals, self_val, open, recursive)
}

/// The label a self-referential `STRUCT`-typed value renders as:
/// `#<data D:...>` for a `Data` (with `#<Class:0x...>` in place of the
/// name when the class is anonymous), `#<struct S:...>` for a Struct.
pub(crate) fn recursive_struct_label(store: &Store, val: Value) -> String {
    match data_class_id(store) {
        Some(data_cid) if derives_from(store, val.class(), data_cid) => {
            let name = data_class_label(store, val.real_class(store).id()).unwrap_or_else(|| {
                format!(
                    "#<Class:0x{:016x}>",
                    store[val.class()].get_module().as_val().id()
                )
            });
            format!("#<data {name}:...>")
        }
        _ => super::struct_class::recursive_struct_label(store, val),
    }
}

/// Render a `STRUCT`-typed value — a `Data` value object or a plain
/// `Struct` instance — the way its `#inspect` does. This is what the
/// Rust-level inspect uses, so one nested inside another struct, a
/// Data, an Array or a Hash no longer falls back to `#<S:0x…>`.
pub(crate) fn render_struct_or_data(
    store: &Store,
    val: Value,
    set: &mut std::collections::HashSet<u64>,
) -> Option<String> {
    match data_class_id(store) {
        Some(data_cid) if derives_from(store, val.class(), data_cid) => {
            render_data(store, val, set).ok()
        }
        _ => super::struct_class::render_struct(store, val, set).ok(),
    }
}

/// The class label for `#<data ...>` rendering: the fully-qualified real
/// path, or `None` when the class (or any segment of its path) is
/// anonymous. Mirrors Struct#inspect's guard — `get_parents` cannot be
/// called on an anonymous class.
fn data_class_label(store: &Store, class_id: ClassId) -> Option<String> {
    if store[class_id].get_name().is_some() {
        qualified_real_class_name(store, class_id)
    } else {
        None
    }
}

pub(crate) fn render_data(
    store: &Store,
    val: Value,
    set: &mut std::collections::HashSet<u64>,
) -> Result<String> {
    let mut out = String::from("#<data");
    if let Some(name) = data_class_label(store, val.real_class(store).id()) {
        out.push(' ');
        out.push_str(&name);
    }
    let members = get_members(store, store[val.real_class(store).id()].get_module())?;
    let mut first = true;
    for (i, m) in members.iter().enumerate() {
        let name = m.try_symbol().unwrap();
        let slot = val.try_struct().and_then(|s| s.try_get(i));
        // A nested `Data` or `Struct` renders through the shared
        // Rust-level inspect, which knows both.
        let rendered = match slot {
            Some(v) => v.inspect_inner(store, set),
            None => "nil".to_string(),
        };
        out.push_str(if first { " " } else { ", " });
        first = false;
        out.push_str(&format!(
            "{}={rendered}",
            super::struct_class::member_label(store, name)
        ));
    }
    out.push('>');
    Ok(out)
}

#[cfg(test)]
mod tests {
    use crate::tests::*;

    #[test]
    fn data_is_real_data_subclass() {
        let prelude = r#"M = Data.define(:amount, :unit)"#;
        run_test_with_prelude(
            r#"[M.superclass, M.new(1, "m").is_a?(Data), Data.superclass]"#,
            prelude,
        );
        // A plain `class X < Data` subclass must not respond to `members`;
        // defined classes (and their subclasses) must.
        run_test_with_prelude(
            r#"
            sub = Class.new(Data)
            [sub.respond_to?(:members), M.respond_to?(:members), Class.new(M).members]
            "#,
            prelude,
        );
    }

    #[test]
    fn data_class_protocol() {
        // `Data.new` is undefined (#2539), so is `define` on a class
        // `Data.define` made (and on its subclasses), while a plain
        // `class X < Data` keeps `define`; the defined class has a
        // singleton `inspect`.
        run_test_with_prelude(
            r#"
            r = []
            r << (Data.new rescue $!.class)
            r << Data.respond_to?(:new)
            r << (Q.new rescue $!.class)
            r << (P.define(:y) rescue $!.message)
            r << (Class.new(P).define(:y) rescue $!.class)
            r << (Q.define(:z).superclass == Q)
            r << P.singleton_class.instance_methods(false).sort
            r << P.singleton_methods.sort
            r << P.method(:inspect).owner.inspect
            r << P.inspect
            r << Data.define(:a).inspect.sub(/0x\h+/, "")
            r << Data.singleton_class.instance_methods(false).grep_v(/\A__/).sort
            r
            "#,
            "P = Data.define(:x); class Q < Data; end",
        );
    }

    #[test]
    fn data_initialize_bind_call() {
        // The psych deserialization pattern: Data#initialize bound onto an
        // allocated instance of a defined class.
        run_test_with_prelude(
            r#"
            d1 = M.new(42, "km")
            d2 = M.allocate
            Data.instance_method(:initialize).bind_call(d2, **d1.to_h)
            [d2 == d1, d2.frozen?]
            "#,
            r#"M = Data.define(:amount, :unit)"#,
        );
    }

    #[test]
    fn data_recursive_inspect() {
        // Recursive member renders as `#<data Name:...>`; nested
        // (non-recursive) data renders in full.
        run_test_once(
            r#"
            M2 = Data.define(:amount, :unit)
            a = M2.allocate
            a.send(:initialize, amount: 42, unit: a)
            nested = M2.new(1, M2.new(2, "m"))
            [a.to_s, nested.inspect]
            "#,
        );
    }

    #[test]
    fn data_equality_and_hash_recursion() {
        let prelude = r#"M = Data.define(:amount, :unit)"#;
        run_test_with_prelude(
            r#"
            a = M.allocate
            a.send(:initialize, amount: 42, unit: a)
            b = M.allocate
            b.send(:initialize, amount: 42, unit: b)
            [a == b, a.eql?(b), a.hash == b.hash]
            "#,
            prelude,
        );
        run_test_with_prelude(
            r#"
            other = Data.define(:amount, :unit)
            [M.new(1, "m") == other.new(1, "m"), M.new(1, "m") != M.new(1, "m")]
            "#,
            prelude,
        );
    }

    #[test]
    fn data_deconstruct_and_members() {
        let prelude = r#"M = Data.define(:amount, :unit)"#;
        run_test_with_prelude(r#"M.new(1, "m").deconstruct"#, prelude);
        run_test_with_prelude(r#"[M.members, M.new(1, "m").members]"#, prelude);
        run_test_with_prelude(r#"M.new(1, "m").to_h { |k, v| [v, k] }"#, prelude);
    }

    #[test]
    fn data_define_errors() {
        run_test_error(r#"Data.define(:a, :a)"#);
        run_test_error(r#"Data.define(1)"#);
    }

    #[test]
    fn data_new_passes_block_to_initialize() {
        run_test_once(
            r#"
            k = Data.define(:amount) do
              def initialize(amount:, &block)
                super(amount: block ? block.call(amount) : amount)
              end
            end
            [k.new(1) { _1 * 2 }.amount, k.new(amount: 1) { _1 * 3 }.amount,
             k[1] { _1 * 4 }.amount, k[amount: 1] { _1 * 5 }.amount, k.new(7).amount]
            "#,
        );
    }

    #[test]
    fn data_new_fast_paths() {
        // `new` / `[]` / `with` made in Rust: exactly the members, by
        // position or by Symbol keyword in any order, inline (≤ 5) and
        // heap slots.
        run_test_with_prelude(
            r#"
            a = P.new(1, 2)
            b = P[y: 4, x: 3]
            e = E.new(1, 2, 3, 4, 5, 6)
            [a, b, P.new(x: 1, y: 2), a.with(y: 9), a.with, a.with.equal?(a),
             e.with(f: 0, a: 7), E[f: 6, e: 5, d: 4, c: 3, b: 2, a: 1] == e,
             a.with(x: 0).frozen?, R.new, R[], R.new.with, Sub.new(1, 2).with(x: 0).class].inspect
            "#,
            r#"
            P = Data.define(:x, :y)
            E = Data.define(:a, :b, :c, :d, :e, :f)
            R = Data.define
            class Sub < P; end
            "#,
        );
    }

    #[test]
    fn data_new_slow_paths() {
        // Everything the fast paths leave to `data.rb`: fewer positionals,
        // String keys, missing / unknown members, a user `initialize`
        // (also one added after the class was used), a block for it.
        run_test_once(
            r#"
            P = Data.define(:x, :y)
            Q = Data.define(:a, :b) do
              def initialize(a:, b: 10, &blk) = super(a: a, b: blk ? blk.call : b)
            end
            r = []
            r << P.new("x" => 1, "y" => 2) << P.new(1, 2).with("y" => 5)
            r << (P.new(1) rescue $!) << (P.new(1, 2, 3) rescue $!)
            r << (P.new(1, y: 2) rescue $!) << (R = Data.define; R.new(1) rescue $!)
            r << (P.new(x: 1) rescue $!) << (P.new(x: 1, y: 2, z: 3) rescue $!)
            r << (P.new(x: 1, y: 2, "z" => 3, 4 => 5) rescue $!)
            r << (P.new(1, 2).with(z: 1) rescue $!) << (P.new(1, 2).with(1) rescue $!)
            r << Q.new(a: 1) << Q.new(1) << Q.new(1, 2) << Q.new(1) { 7 } << Q[a: 1].with(b: 3)
            a = P.new(1, 2)
            r << (a.send(:initialize, x: 3, y: 4) rescue $!)
            o = P.allocate
            o.send(:initialize, x: 3, y: 4)
            r << o << o.frozen?
            30.times { P.new(1, 2); P.new(x: 1, y: 2); a.with(x: 3) }
            class P
              def initialize(x:, y: 0) = super(x: x * 10, y: y)
            end
            r << P.new(1, 2) << P.new(x: 1) << a.with(x: 5)
            h = {x: 1, y: 2}.compare_by_identity
            r << P.new(**h)
            r.map(&:inspect)
            "#,
        );
    }

    #[test]
    fn data_to_h_deconstruct_keys() {
        // `to_h` / `deconstruct_keys` (Rust, shared with Struct) read the
        // raw slots and the class's members: reader, `members` and
        // `deconstruct` overrides do not count. The block form converts
        // each pair as `Hash#to_h` does; `deconstruct_keys(nil)` passes its
        // own block on (CRuby's `rb_block_given_p`). Keys are names only:
        // `to_str` converts, and the String it gives is the key.
        run_test_once(
            r#"
            P = Data.define(:x, :y) do
              def x = 100
              def members = [:z]
              def deconstruct = [0, 0]
            end
            E = Data.define(:a, :b, :c, :d, :e, :f)
            R = Data.define
            class Sub < P; end
            class TS; def to_str = "y"; end
            a = P.new(1, 2)
            e = E.new(1, 2, 3, 4, 5, 6)
            r = []
            r << a.to_h << e.to_h << R.new.to_h << Sub.new(3, 4).to_h
            r << a.to_h { |k, v| [v, k] } << (a.to_h { 1 } rescue $!)
            r << (a.to_h { [1] } rescue $!) << e.to_h { |k, v| [k.to_s, v * 2] }
            r << a.deconstruct_keys(nil) << a.deconstruct_keys(nil) { |k, v| [v, k] }
            r << a.deconstruct_keys([:x]) << a.deconstruct_keys(["y", :x])
            r << a.deconstruct_keys([TS.new]) << a.deconstruct_keys([:z, :x])
            r << a.deconstruct_keys([:x, :y, :x]) << e.deconstruct_keys([:f, :a])
            r << R.new.deconstruct_keys([]) << (a.deconstruct_keys([0]) rescue $!)
            r << (a.deconstruct_keys(:x) rescue $!) << a.deconstruct_keys(["no_such_member_q"])
            Q = Data.define(:x, :y) do
              def initialize(x:, y:) = super(x: x * 10, y: y)
              def to_h = {x: 0, y: 0}
            end
            r << Q.new(1, 2).with(y: 3)
            k = +"y"
            h = a.deconstruct_keys([k])
            r << h.keys[0].frozen? << h.keys[0].equal?(k)
            case a
            in {x: Integer => x, y:} then r << [x, y]
            end
            30.times { a.to_h; e.to_h; a.deconstruct_keys([:x]) }
            r.map(&:inspect)
            "#,
        );
    }
}
