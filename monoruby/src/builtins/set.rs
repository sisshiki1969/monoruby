use super::*;

//
// Set class
//
// Internally, a Set is a Hash where keys are the set elements and values are `true`.
//

pub(super) fn init(globals: &mut Globals) {
    globals.define_builtin_class_under_obj("Set", SET_CLASS, ObjTy::HASH);
    globals.define_builtin(SET_CLASS, builtin_sig("[]", SET_INDEX_SIG).class_method());
    globals.define_builtin(SET_CLASS, builtin_sig("new", NEW_SIG).class_method());
    globals.store[SET_CLASS].set_alloc_func(set_alloc_func);
    // `initialize` is Ruby (builtins/set.rb); this is its first step,
    // the "once per object" mark that only native code can keep.
    globals.define_builtin(
        SET_CLASS,
        builtin("__initialize_once", initialize_once, 0).private(),
    );

    globals.define_builtin(SET_CLASS, builtin_sig("<<", ADD_SIG));
    globals.define_builtin(SET_CLASS, builtin_sig("add", ADD_SIG));
    globals.define_builtin(SET_CLASS, builtin_sig("add?", ADD_Q_SIG));
    // `include?` is the method; `member?` and `===` are its aliases
    // (`rb_define_alias(rb_cSet, "===", "include?")`), which is what
    // `Method#original_name` and `#inspect` report — builtins/set.rb
    // re-declares the alias groups of this table as true aliases.
    globals.define_builtin(
        SET_CLASS,
        builtin_sig("include?", TEQ_SIG).aliases(&["member?", "==="]),
    );
    globals.define_builtin(SET_CLASS, builtin("size", size, 0).aliases(&["length"]));
    globals.define_builtin_func(SET_CLASS, "empty?", empty_, 0);
    globals.define_builtin_func(SET_CLASS, "clear", clear, 0);
    globals.define_builtin(SET_CLASS, builtin_sig("delete", DELETE_SIG));
    globals.define_builtin(SET_CLASS, builtin_sig("delete?", DELETE_Q_SIG));
    // `each` is Ruby (builtins/set.rb), so that a call site can inline
    // both the method and its block; these are the parts it cannot express.
    super::hash::init_set_walk(globals);
    globals.define_builtin_func(SET_CLASS, "to_a", to_a, 0);
    // One FuncId, so that `Set#to_s` and `Set#inspect` compare equal as
    // Method objects.
    globals.define_builtin(
        SET_CLASS,
        builtin("inspect", set_inspect, 0).aliases(&["to_s"]),
    );
    // No `dup` / `clone` of its own, as in CRuby: `Kernel#dup` copies the
    // table (and its comparison mode), and runs this on an emptied copy
    // only for a subclass with hooks of its own.
    let init_copy_fid = globals.define_builtin(
        SET_CLASS,
        builtin_sig("initialize_copy", INITIALIZE_COPY_SIG).private(),
    );
    // It installs a copy of the other Set's table: the shallow copy.
    globals.store.add_replacing_initialize_copy(init_copy_fid);
    globals.define_builtin(SET_CLASS, builtin_sig("merge", MERGE_SIG));
    globals.define_builtin(SET_CLASS, builtin_sig("subtract", SUBTRACT_SIG));
    globals.define_builtin(SET_CLASS, builtin_sig("replace", REPLACE_SIG));
    globals.define_builtin(
        SET_CLASS,
        builtin_sig("&", INTERSECTION_SIG).aliases(&["intersection"]),
    );
    globals.define_builtin(
        SET_CLASS,
        builtin_sig("|", UNION__SIG).aliases(&["+", "union"]),
    );
    globals.define_builtin(
        SET_CLASS,
        builtin_sig("-", DIFFERENCE_SIG).aliases(&["difference"]),
    );
    globals.define_builtin(SET_CLASS, builtin_sig("^", SYMMETRIC_DIFFERENCE_SIG));
    globals.define_builtin(SET_CLASS, builtin_sig("==", EQ_SIG));
    globals.define_builtin(SET_CLASS, builtin_sig("eql?", EQ_SIG));
    globals.define_builtin(
        SET_CLASS,
        builtin_sig("subset?", SUBSET__SIG).aliases(&["<="]),
    );
    globals.define_builtin(
        SET_CLASS,
        builtin_sig("superset?", SUPERSET__SIG).aliases(&[">="]),
    );
    globals.define_builtin(SET_CLASS, builtin_sig("proper_subset?", PROPER_SUBSET__SIG));
    globals.define_builtin(
        SET_CLASS,
        builtin_sig("proper_superset?", PROPER_SUPERSET__SIG),
    );
    globals.define_builtin(SET_CLASS, builtin_sig("<", PROPER_SUBSET__SIG));
    globals.define_builtin(SET_CLASS, builtin_sig(">", PROPER_SUPERSET__SIG));
    globals.define_builtin(SET_CLASS, builtin_sig("<=>", SPACESHIP_SIG));
    globals.define_builtin(SET_CLASS, builtin_sig("disjoint?", DISJOINT__SIG));
    globals.define_builtin(SET_CLASS, builtin_sig("intersect?", INTERSECT__SIG));
    globals.define_builtin_func(SET_CLASS, "delete_if", delete_if, 0);
    globals.define_builtin_func(SET_CLASS, "keep_if", keep_if, 0);
    globals.define_builtin(
        SET_CLASS,
        builtin("select!", select_, 0).aliases(&["filter!"]),
    );
    globals.define_builtin_func(SET_CLASS, "reject!", reject_, 0);
    globals.define_builtin(
        SET_CLASS,
        builtin("collect!", collect_, 0).aliases(&["map!"]),
    );
    globals.define_builtin_func(SET_CLASS, "flatten", flatten, 0);
    globals.define_builtin_func(SET_CLASS, "flatten!", flatten_, 0);
    globals.define_builtin(SET_CLASS, builtin_sig("join", JOIN_SIG));
    globals.define_builtin_func(SET_CLASS, "classify", classify, 0);
    globals.define_builtin_func(SET_CLASS, "divide", divide, 0);
    globals.define_builtin_func(SET_CLASS, "reset", reset, 0);
    globals.define_builtin_func(SET_CLASS, "hash", set_hash, 0);
    globals.define_builtin_func(SET_CLASS, "compare_by_identity", compare_by_identity, 0);
    globals.define_builtin_func(SET_CLASS, "compare_by_identity?", compare_by_identity_q, 0);
}

///
/// ### Set#compare_by_identity
///
/// Makes the set compare its members by identity. A `Set` is backed by
/// a `Hash`, so this delegates to the hash's identity machinery.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/compare_by_identity.html]
#[monoruby_builtin]
fn compare_by_identity(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    lfp.expect_no_block()?;
    let self_val = lfp.self_val();
    let mut hash = self_val.as_hash();
    // As `Hash#compare_by_identity`: a Set that already compares by
    // identity is answered as it is, frozen or under a walk.
    if hash.is_compare_by_identity() {
        return Ok(self_val);
    }
    self_val.ensure_not_frozen(&globals.store)?;
    if hash.iter_active() {
        return Err(MonorubyErr::runtimeerr(
            "compare_by_identity during iteration",
        ));
    }
    hash.compare_by_identity(vm, globals)?;
    Ok(self_val)
}

///
/// ### Set#compare_by_identity?
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/compare_by_identity=3f.html]
#[monoruby_builtin]
fn compare_by_identity_q(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    lfp.expect_no_block()?;
    Ok(Value::bool(lfp.self_val().as_hash().is_compare_by_identity()))
}

/// Create a new empty Set (a Hash with class SET_CLASS).
fn new_empty_set() -> Value {
    Value::hash_with_class_and_default(SET_CLASS, Value::nil())
}

/// Create a new empty Set of `model`'s class that compares its members the
/// same way `model` does — what CRuby's `set_s_alloc(rb_obj_class(set))`
/// followed by `set_i_compare_by_identity` builds for every derived set
/// (`&`, `|`, `-`, `^`, `map!`, `flatten`, the subsets of `classify` /
/// `divide`), since 4.0.9 for the identity half.
///
/// The mode is set while the set is still empty, so every subsequent insert
/// already uses the right comparison — flipping it afterwards would rehash
/// (and merge) elements that were meant to stay distinct.
fn new_empty_set_like(model: Value, store: &Store) -> Result<Value> {
    let set = Value::hash_with_class_and_default(model.real_class(store).id(), Value::nil());
    if model.as_hash().is_compare_by_identity() {
        set.as_hash().set_compare_by_identity_empty(true)?;
    }
    Ok(set)
}

/// Create a Set like `model` ([`new_empty_set_like`]) from an iterator
/// of values.
fn set_from_iter_like(
    model: Value,
    iter: impl Iterator<Item = Value>,
    vm: &mut Executor,
    globals: &mut Globals,
) -> Result<Value> {
    let set = new_empty_set_like(model, &globals.store)?;
    // The new Set is held only here while each member's `#hash` / `#eql?`
    // run: root it, or a collection there frees it.
    vm.with_temp_scope(|vm| {
        vm.temp_push(set);
        let mut h = set.as_hash();
        for v in iter {
            h.aset(v, Value::bool(true), vm, globals)?;
        }
        Ok(set)
    })
}

/// Get the keys of a Set's internal hash as a Vec.
fn set_keys(val: Value) -> Vec<Value> {
    val.as_hashmap_inner().keys()
}

/// [`set_keys`] for a walk that runs Ruby (`#hash` / `#eql?`) between one
/// member and the next, which must not hold a live iterator over a table
/// that Ruby may change: each member is also pushed onto the temp stack,
/// since one that Ruby removes from `set` meanwhile is held by nothing
/// else. Call it inside `with_temp_scope`.
fn set_keys_rooted(vm: &mut Executor, set: Value) -> Vec<Value> {
    let keys = set_keys(set);
    for k in &keys {
        vm.temp_push(*k);
    }
    keys
}

/// Hand `set`'s members to `f` in order, the way CRuby's `set_iter` walks
/// its table: by position, under the iteration guard, each member read
/// from the live table as it is reached. A member added meanwhile raises,
/// and one deleted meanwhile is tombstoned in place and never reached.
/// A walk of a snapshot instead held the members only in a Rust `Vec`,
/// and one the block deleted was freed by a collection and then yielded.
fn set_walk(
    vm: &mut Executor,
    globals: &mut Globals,
    set: Value,
    mut f: impl FnMut(&mut Executor, &mut Globals, Value) -> Result<()>,
) -> Result<()> {
    // `hash` is a view of `set` itself, so each turn reads the live table.
    let hash = set.as_hash();
    let _iter_guard = hash.iter_guard();
    let mut i = 0;
    while i < hash.entry_count() {
        if let Some((k, _)) = hash.entry_at(i) {
            f(vm, globals, k)?;
        }
        i += 1;
    }
    Ok(())
}

/// Whether `f` answers `true` for a member of `set`, walked as
/// [`set_walk`] walks it up to the first such member (a walk whose `f`
/// always answers `false` reaches every member). Each member stays rooted
/// while `f` runs: Ruby code there may delete it from `set` while `f`
/// still uses it, and hashing an Array member, for one, runs its
/// elements' `#hash` with nothing else holding the Array.
fn set_any(
    vm: &mut Executor,
    globals: &mut Globals,
    set: Value,
    mut f: impl FnMut(&mut Executor, &mut Globals, Value) -> Result<bool>,
) -> Result<bool> {
    let hash = set.as_hash();
    let _iter_guard = hash.iter_guard();
    vm.with_temp_scope(|vm| {
        // One slot, kept for the walk, holds the member `f` is using. An
        // immediate (an Integer, a Symbol) is never collected and is not
        // stored: on the M1 that store, made on every turn of a walk over
        // Integers, cost Set#== about 40% more cycles.
        let slot = vm.temp_len();
        vm.temp_push(Value::nil());
        let mut i = 0;
        while i < hash.entry_count() {
            if let Some((k, _)) = hash.entry_at(i) {
                if !k.is_packed_value() {
                    vm.temp_set(slot, k);
                }
                if f(vm, globals, k)? {
                    return Ok(true);
                }
            }
            i += 1;
        }
        Ok(false)
    })
}

/// `delete_if` / `keep_if` / `reject!` / `select!`: delete, as they are
/// reached, the members for which the block answers `delete_when`.
/// Whether the set shrank, by these deletions or by the block's own.
fn set_delete_where(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    bh: BlockHandler,
    delete_when: bool,
) -> Result<bool> {
    self_val.ensure_not_frozen(&globals.store)?;
    let data = vm.get_block_data(globals, bh)?;
    let size = self_val.as_hash().len();
    // `set_any` keeps the member rooted until `remove` is done with it:
    // the block may have deleted it already, and `remove` hashes it again.
    set_any(vm, globals, self_val, |vm, globals, k| {
        if vm.invoke_block(globals, &data, &[k])?.as_bool() == delete_when {
            self_val.as_hash().remove(k, vm, globals)?;
        }
        Ok(false)
    })?;
    Ok(self_val.as_hash().len() != size)
}

/// Check if a value is a Set.
fn is_set(val: Value, store: &Store) -> bool {
    val.is_kind_of(store, SET_CLASS)
}

/// `set_i_add`: enter `val` into `set`, a Set that is being mutated in
/// place. While a walk of `set` is under way only a member it already
/// has may be "added", which changes nothing, and a new one raises in a
/// Set's own words. The store would raise too, but as the Hash the
/// members are kept in: "can't add a new key into hash during iteration".
/// Either way the member's `#hash` is sent once, as in CRuby.
fn set_add(set: Value, val: Value, vm: &mut Executor, globals: &mut Globals) -> Result<()> {
    let mut hash = set.as_hash();
    if hash.iter_active() {
        if !hash.inner().contains_key(val, vm, globals)? {
            return Err(new_item_during_iteration());
        }
        return Ok(());
    }
    hash.aset(val, Value::bool(true), vm, globals)
}

/// CRuby's `no_new_item`.
fn new_item_during_iteration() -> MonorubyErr {
    MonorubyErr::runtimeerr("can't add a new item into set during iteration")
}

/// What the methods that rebuild a Set in place (`replace`, `collect!`,
/// `flatten!`) raise while a walk of it is under way: CRuby's
/// `set_i_initialize_copy` / `set_i_replace`.
fn check_replace_during_iteration(set: Value) -> Result<()> {
    if set.as_hash().iter_active() {
        return Err(MonorubyErr::runtimeerr(
            "cannot replace set during iteration",
        ));
    }
    Ok(())
}

/// Convert an enumerable Value to a Vec of elements, each of which is
/// also pushed onto the temp stack: the callers run Ruby (`#hash` /
/// `#eql?`) between one element and the next, while the elements of a
/// `#to_a` answer, or ones that Ruby removes from `val` meanwhile, are
/// held by nothing else. Call it inside `with_temp_scope`.
fn enum_to_vec(vm: &mut Executor, globals: &mut Globals, val: Value) -> Result<Vec<Value>> {
    let elems: Vec<Value> = if is_set(val, &globals.store) {
        set_keys(val)
    } else if let Some(ary) = val.try_array_ty() {
        ary.iter().copied().collect()
    } else {
        // Check if it responds to each (is enumerable)
        let each_id = IdentId::EACH;
        if globals.check_method(val, each_id).is_none() {
            return Err(MonorubyErr::argumenterr(format!(
                "value must be enumerable"
            )));
        }
        let result = vm.invoke_method_inner(globals, IdentId::TO_A, val, &[], None, None)?;
        let ary = result.expect_array_ty(globals)?;
        ary.iter().copied().collect()
    };
    for v in &elems {
        vm.temp_push(*v);
    }
    Ok(elems)
}

///
/// ### Set.new
///
/// - new(enum = nil) -> Set
/// - new(enum) {|o| ... } -> Set
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/s/new.html]
///
/// Explicit class method so that `Set.new` goes through `Set.allocate`
/// (producing a Hash-backed instance) and then calls the Ruby-level
/// `initialize`. Without this override, the default `Class#new` inline
/// fast path allocates a plain Object instead of a Hash-backed Set.
///
/// Takes any number of arguments and hands them all to `initialize`: a
/// subclass may widen the constructor (chunky_png's `Palette < Set` has
/// `initialize(enum, decoding_map = nil)`), and it is `initialize`, not
/// this trampoline, that checks the arity.
#[monoruby_builtin]
fn new(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _pc: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let obj =
        vm.invoke_method_inner(globals, IdentId::ALLOCATE, lfp.self_val(), &[], None, None)?;
    let args: Vec<Value> = rest.iter().copied().collect();
    vm.invoke_method_inner(
        globals,
        IdentId::INITIALIZE,
        obj,
        &args,
        lfp.block(),
        None,
    )?;
    Ok(obj)
}

/// Allocator for `Set` and its subclasses. Set uses the same underlying hash
/// storage as `Hash`, so the allocator hands back an empty hash typed with
/// the given class id.
pub(crate) extern "C" fn set_alloc_func(class_id: ClassId, _: &mut Globals) -> Value {
    Value::hash_with_class_and_default(class_id, Value::nil())
}

///
/// ### Set#__initialize_once
///
/// - __initialize_once -> nil
///
/// The head of `set_i_initialize`: `Set#initialize` runs once per
/// object, and a second call raises (#2722). The mark is set before
/// anything else is looked at — the argument, even whether the Set is
/// frozen — so a call that goes on to fail has still used the object's
/// one `initialize` up. A Set that did not come from `Set.new` (`Set[]`,
/// `Set.allocate`, a dup, the answer of `|`, `Marshal.load`) has no
/// mark, and accepts the first explicit call.
#[monoruby_builtin]
fn initialize_once(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    if !lfp.self_val().as_hash().mark_set_initialized() {
        return Err(MonorubyErr::runtimeerr("cannot reinitialize set"));
    }
    Ok(Value::nil())
}

///
/// ### Set.[]
///
/// - Set[*ary] -> Set
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/s/=5b=5d.html]
#[monoruby_builtin]
fn set_index(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    // Of the receiver's class: `MySet[1, 2]` is a `MySet`.
    let set = Value::hash_with_class_and_default(lfp.self_val().as_class().id(), Value::nil());
    // The new Set is held only here while each member's `#hash` / `#eql?`
    // run: root it, or a collection there frees it.
    vm.with_temp_scope(|vm| {
        vm.temp_push(set);
        let mut h = set.as_hash();
        for v in args.iter().copied() {
            h.aset(v, Value::bool(true), vm, globals)?;
        }
        Ok(set)
    })
}

///
/// ### Set#<<
///
/// - add(o) -> self
/// - self << o -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/=3c=3c.html]
#[monoruby_builtin]
fn add(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    val: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    self_val.ensure_not_frozen(&globals.store)?;
    set_add(self_val, val, vm, globals)?;
    Ok(self_val)
}

///
/// ### Set#add?
///
/// - add?(o) -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/add=3f.html]
#[monoruby_builtin]
fn add_q(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    val: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    self_val.ensure_not_frozen(&globals.store)?;
    let mut hash = self_val.as_hash();
    if crate::value::rvalue::is_observed_key(val, globals)
        && !hash.is_compare_by_identity()
        && !hash.iter_active()
    {
        // A member whose `#hash` may be Ruby code is sent it once, as in
        // `set_i_add_p`: the probe that tells whether the member is new
        // is the one that stores it (#2723). A lookup and then a store,
        // as below, would send `#hash` twice for a new member.
        let new = hash.aset_observed_if_absent(val, Value::bool(true), vm, globals)?;
        return Ok(if new { self_val } else { Value::nil() });
    }
    // Under a walk the lookup is the only call there is; for any other
    // member neither the lookup nor the store calls anything.
    if hash.inner().contains_key(val, vm, globals)? {
        return Ok(Value::nil());
    }
    // A new member: [`set_add`] without its lookup, which was just made.
    if hash.iter_active() {
        return Err(new_item_during_iteration());
    }
    hash.aset(val, Value::bool(true), vm, globals)?;
    Ok(self_val)
}

///
/// ### Set#===
///
/// - include?(o) -> bool
/// - member?(o) -> bool
/// - self === o -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/=3d=3d=3d.html]
#[monoruby_builtin]
fn teq(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    val: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    // `Set#include?` hashes the element even when the Set is empty
    // (#2207).
    let result = self_val
        .as_hashmap_inner()
        .contains_key_hashing(val, vm, globals)?;
    Ok(Value::bool(result))
}

///
/// ### Set#size
///
/// - size -> Integer
/// - length -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/length.html]
#[monoruby_builtin]
fn size(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    Ok(Value::integer(self_val.as_hashmap_inner().len() as i64))
}

///
/// ### Set#empty?
///
/// - empty? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/empty=3f.html]
#[monoruby_builtin]
fn empty_(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    Ok(Value::bool(self_val.as_hashmap_inner().is_empty()))
}

///
/// ### Set#clear
///
/// - clear -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/clear.html]
#[monoruby_builtin]
fn clear(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    self_val.ensure_not_frozen(&globals.store)?;
    if self_val.as_hash().iter_active() {
        // A walk of this set is under way (`set_walk`): delete the members
        // where they stand, as CRuby's `set_i_clear` does then, which
        // leaves their positions to the walk as tombstones instead of
        // dropping the table under it. Deleting them by key would run
        // each one's `#hash`, and one that deleted the others would leave
        // them to a snapshot nothing roots, for a collection to free.
        self_val.as_hash().clear_during_iteration(vm, globals)?;
    } else {
        self_val.as_hash().clear()?;
    }
    Ok(self_val)
}

///
/// ### Set#delete
///
/// - delete(o) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/delete.html]
#[monoruby_builtin]
fn delete(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    val: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    self_val.ensure_not_frozen(&globals.store)?;
    self_val.as_hash().remove(val, vm, globals)?;
    Ok(self_val)
}

///
/// ### Set#delete?
///
/// - delete?(o) -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/delete.html]
#[monoruby_builtin]
fn delete_q(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    val: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    self_val.ensure_not_frozen(&globals.store)?;
    let removed = self_val.as_hash().remove(val, vm, globals)?;
    if removed.is_some() {
        Ok(self_val)
    } else {
        Ok(Value::nil())
    }
}

///
/// ### Set#to_a
///
/// - to_a -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/to_a.html]
#[monoruby_builtin]
fn to_a(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let keys = set_keys(lfp.self_val());
    Ok(Value::array_from_vec(keys))
}

///
/// ### Set#inspect
///
/// - inspect -> String
/// - to_s -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/inspect.html]
///
/// CRuby's `set_inspect`: every element through `rb_inspect` — its own
/// `#inspect`, dispatched — under `rb_exec_recursive`, so a set reached
/// again from one of its own elements is `Set[...]`. A direct subclass
/// of Set never gets here: `Set::SubclassCompatible#inspect`, which
/// `Set.inherited` mixes into it, answers in the older `#<MySet: {…}>`
/// shape.
///
/// Registered as an alias pair so the two method names share a single
/// `FuncId` and compare equal as `Method` objects.
#[monoruby_builtin]
fn set_inspect(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    use crate::builtins::encoding::{InspectBuf, inspect_resenc, rb_inspect_in};
    let self_val = lfp.self_val();
    let class = self_val.real_class(&globals.store).id();
    let name = globals.store.get_class_name(class);
    // `Set[...]`-style for every class that reaches here: a direct
    // subclass of Set has `Set::SubclassCompatible#inspect` in front
    // of this (the old `#<Name: {...}>` form), so only Set itself and
    // `Set::CoreSet` and its descendants get here (#2044).
    let (open, close) = (format!("{name}["), "]");
    // The class name may be anything; only the punctuation is ASCII.
    let start = |store: &Store| -> Result<InspectBuf> {
        let mut buf = InspectBuf::new("");
        buf.append_str(store, &open)?;
        Ok(buf)
    };
    let mut recursive = start(&globals.store)?;
    recursive.cat("...");
    recursive.cat(close);
    let recursive = recursive.into_value();
    // The elements are the ones the set held when `inspect` began,
    // whatever an `#inspect` along the way removes — so they are rooted
    // here rather than through the set.
    let keys = set_keys(self_val);
    vm.with_temp_scope(|vm| {
        for k in &keys {
            vm.temp_push(*k);
        }
        crate::value::exec_recursive(
            self_val.id(),
            || {
                let resenc = inspect_resenc(globals);
                let mut buf = start(&globals.store)?;
                for (i, k) in keys.iter().enumerate() {
                    if i > 0 {
                        buf.cat(", ");
                    }
                    let s = rb_inspect_in(vm, globals, *k, resenc)?;
                    buf.append(&globals.store, s.as_rstring_inner())?;
                }
                buf.cat(close);
                Ok(buf.into_value())
            },
            recursive,
        )
    })
}

///
/// ### Set#initialize_copy
///
/// - initialize_copy(other) -> self
///
/// Make `self` a copy of the Set *other*: its elements and its comparison
/// mode. What `dup` and `clone` run on the copy (CRuby's
/// `set_i_initialize_copy`).
#[monoruby_builtin]
fn initialize_copy(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    if self_val.id() == other.id() {
        return Ok(self_val);
    }
    // As in CRuby, before `other` is looked at. The copied table carries
    // no iteration count, so the walk under way would release its guard
    // on a table that never took it.
    check_replace_during_iteration(self_val)?;
    if !is_set(other, &globals.store) {
        return Err(MonorubyErr::wrong_argument_type(
            &globals.store,
            other,
            "set",
        ));
    }
    // The table as it is — members and the `compare_by_identity` mode —
    // with no rehashing.
    let inner = other.as_hash().inner().clone_inner();
    self_val.as_hash_mut(&globals.store)?.replace_inner(inner);
    Ok(self_val)
}

///
/// ### Set#merge
///
/// - merge(*enums) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/merge.html]
#[monoruby_builtin]
fn merge(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    let self_val = lfp.self_val();
    self_val.ensure_not_frozen(&globals.store)?;
    // `set_i_merge` refuses outright while a walk is under way: before
    // an argument is looked at, and whether or not it would add anything.
    if self_val.as_hash().iter_active() {
        return Err(MonorubyErr::runtimeerr(
            "cannot add to set during iteration",
        ));
    }
    for arg in args.iter().copied() {
        vm.with_temp_scope(|vm| {
            let elems = enum_to_vec(vm, globals, arg)?;
            for elem in elems {
                // An element's `#hash` may have started a walk.
                set_add(self_val, elem, vm, globals)?;
            }
            Ok(())
        })?;
    }
    Ok(self_val)
}

///
/// ### Set#subtract
///
/// - subtract(enum) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/subtract.html]
#[monoruby_builtin]
fn subtract(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    self_val.ensure_not_frozen(&globals.store)?;
    vm.with_temp_scope(|vm| {
        let elems = enum_to_vec(vm, globals, arg0)?;
        for elem in elems {
            self_val.as_hash().remove(elem, vm, globals)?;
        }
        Ok(self_val)
    })
}

///
/// ### Set#replace
///
/// - replace(enum) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/replace.html]
#[monoruby_builtin]
fn replace(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    self_val.ensure_not_frozen(&globals.store)?;
    // A Set replaced with itself stands as it is, even under a walk
    // (`set_i_initialize_copy` answers before its iteration check).
    if self_val.id() == arg.id() {
        return Ok(self_val);
    }
    // Before the argument is looked at, as in CRuby.
    check_replace_during_iteration(self_val)?;
    // Replacing with a Set adopts *its* comparison mode, in both directions
    // — CRuby implements this as `rb_hash_replace`, which copies the source
    // hash wholesale. Any other Enumerable leaves `self`'s mode alone.
    let ident = if is_set(arg, &globals.store) {
        Some(arg.as_hash().is_compare_by_identity())
    } else {
        None
    };
    vm.with_temp_scope(|vm| {
        let elems = enum_to_vec(vm, globals, arg)?;
        self_val.as_hash().clear()?;
        if let Some(ident) = ident {
            self_val.as_hash().set_compare_by_identity_empty(ident)?;
        }
        for elem in elems {
            set_add(self_val, elem, vm, globals)?;
        }
        Ok(self_val)
    })
}

///
/// ### Set#&
///
/// - self & enum -> Set
/// - intersection(enum) -> Set
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/=26.html]
#[monoruby_builtin]
fn intersection(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    // `other` and `result` are fresh Sets held only here while members'
    // `#hash` / `#eql?` run: they sit on the temp stack, with the members
    // walked, or a collection there frees them.
    vm.with_temp_scope(|vm| {
        let other_elems = enum_to_vec(vm, globals, arg0)?;
        // Build a temp hash for the other side. It compares like `self` does, so
        // the membership tests below follow `self`'s rule — CRuby probes the
        // enum's elements against `self`'s own hash.
        let other = new_empty_set_like(self_val, &globals.store)?;
        vm.temp_push(other);
        for elem in other_elems {
            other.as_hash().aset(elem, Value::bool(true), vm, globals)?;
        }
        let other_inner = other.as_hashmap_inner();
        // Since 4.0.9 the result compares like `self` too (CRuby 4.0.6 built a
        // plain Set here, the one derived set that dropped the flag).
        let result = new_empty_set_like(self_val, &globals.store)?;
        vm.temp_push(result);
        for k in set_keys_rooted(vm, self_val) {
            if other_inner.contains_key(k, vm, globals)? {
                result.as_hash().aset(k, Value::bool(true), vm, globals)?;
            }
        }
        Ok(result)
    })
}

///
/// ### Set#|
///
/// - self | enum -> Set
/// - self + enum -> Set
/// - union(enum) -> Set
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/=7c.html]
#[monoruby_builtin]
fn union_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    // `result` is a fresh Set held only here while members' `#hash` /
    // `#eql?` run: it sits on the temp stack, with the members to add, or
    // a collection there frees it.
    vm.with_temp_scope(|vm| {
        let self_keys = set_keys_rooted(vm, lfp.self_val());
        let other_elems = enum_to_vec(vm, globals, arg0)?;
        // CRuby builds `|` by duplicating `self` and merging the enum into it, so
        // the result keeps `self`'s comparison mode (and the merge follows it).
        let result = new_empty_set_like(lfp.self_val(), &globals.store)?;
        vm.temp_push(result);
        for k in self_keys {
            result
                .as_hash().aset(k, Value::bool(true), vm, globals)?;
        }
        for k in other_elems {
            result
                .as_hash().aset(k, Value::bool(true), vm, globals)?;
        }
        Ok(result)
    })
}

///
/// ### Set#-
///
/// - self - enum -> Set
/// - difference(enum) -> Set
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/=2d.html]
#[monoruby_builtin]
fn difference(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    // `other` and `result` are rooted as in `intersection`.
    vm.with_temp_scope(|vm| {
        let other_elems = enum_to_vec(vm, globals, arg0)?;
        // CRuby builds `-` by duplicating `self` and deleting the enum's elements
        // from it: the result keeps `self`'s comparison mode, and so do the
        // deletions (hence the `_like` temp probed below).
        let other = new_empty_set_like(self_val, &globals.store)?;
        vm.temp_push(other);
        for elem in other_elems {
            other.as_hash().aset(elem, Value::bool(true), vm, globals)?;
        }
        let other_inner = other.as_hashmap_inner();
        let result = new_empty_set_like(self_val, &globals.store)?;
        vm.temp_push(result);
        for k in set_keys_rooted(vm, self_val) {
            if !other_inner.contains_key(k, vm, globals)? {
                result.as_hash().aset(k, Value::bool(true), vm, globals)?;
            }
        }
        Ok(result)
    })
}

///
/// ### Set#^
///
/// - self ^ enum -> Set
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/=5e.html]
#[monoruby_builtin]
fn symmetric_difference(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let self_inner = self_val.as_hashmap_inner();
    // `other` and `result` are rooted as in `intersection`.
    vm.with_temp_scope(|vm| {
        let other_elems = enum_to_vec(vm, globals, arg0)?;
        // Both halves of the symmetric difference are probed with `self`'s
        // comparison mode, and the result keeps it (as CRuby's `^` does).
        let other = new_empty_set_like(self_val, &globals.store)?;
        vm.temp_push(other);
        for elem in other_elems {
            other.as_hash().aset(elem, Value::bool(true), vm, globals)?;
        }
        let other_inner = other.as_hashmap_inner();
        let result = new_empty_set_like(self_val, &globals.store)?;
        vm.temp_push(result);
        for k in set_keys_rooted(vm, self_val) {
            if !other_inner.contains_key(k, vm, globals)? {
                result.as_hash().aset(k, Value::bool(true), vm, globals)?;
            }
        }
        // `other` is this method's own, which no Ruby code can reach.
        for (k, _) in other_inner.iter() {
            if !self_inner.contains_key(k, vm, globals)? {
                result.as_hash().aset(k, Value::bool(true), vm, globals)?;
            }
        }
        Ok(result)
    })
}

///
/// ### Set#==
///
/// - self == set -> bool
/// - eql?(set) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/=3d=3d.html]
#[monoruby_builtin]
fn eq(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    // A Set equals itself without a membership probe per element, which is
    // where `Set#==` starts in CRuby too.
    if lfp.self_val().id() == other.id() {
        return Ok(Value::bool(true));
    }
    if !is_set(other, &globals.store) {
        return Ok(Value::bool(false));
    }
    let self_val = lfp.self_val();
    // A set comparing by identity is never equal to one that does not.
    if self_val.as_hash().is_compare_by_identity() != other.as_hash().is_compare_by_identity() {
        return Ok(Value::bool(false));
    }
    let self_inner = self_val.as_hashmap_inner();
    let other_inner = other.as_hashmap_inner();
    if self_inner.len() != other_inner.len() {
        return Ok(Value::bool(false));
    }
    crate::value::exec_recursive_paired(
        self_val.id(),
        other.id(),
        || {
            // Walked by position (`set_any`): a live table iterator would go on
            // to read a member that a `#hash` here deleted, which nothing holds
            // once it is gone, so a collection frees it first.
            let missing = set_any(vm, globals, self_val, |vm, globals, k| {
                Ok(!other_inner.contains_key(k, vm, globals)?)
            })?;
            Ok(Value::bool(!missing))
        },
        Value::bool(true),
    )
}

///
/// ### Set#subset?
///
/// - subset?(set) -> bool
/// - self <= set -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/=3c=3d.html]
#[monoruby_builtin]
fn subset_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let self_inner = self_val.as_hashmap_inner();
    if !is_set(other, &globals.store) {
        return Err(MonorubyErr::argumenterr("value must be a set"));
    }
    let other_inner = other.as_hashmap_inner();
    if self_inner.len() > other_inner.len() {
        return Ok(Value::bool(false));
    }
    // Walked by position, as in `eq`.
    let missing = set_any(vm, globals, self_val, |vm, globals, k| {
        Ok(!other_inner.contains_key(k, vm, globals)?)
    })?;
    Ok(Value::bool(!missing))
}

///
/// ### Set#superset?
///
/// - superset?(set) -> bool
/// - self >= set -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/=3e=3d.html]
#[monoruby_builtin]
fn superset_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let self_inner = self_val.as_hashmap_inner();
    if !is_set(other, &globals.store) {
        return Err(MonorubyErr::argumenterr("value must be a set"));
    }
    let other_inner = other.as_hashmap_inner();
    if self_inner.len() < other_inner.len() {
        return Ok(Value::bool(false));
    }
    // Walked by position, as in `eq`.
    let missing = set_any(vm, globals, other, |vm, globals, k| {
        Ok(!self_inner.contains_key(k, vm, globals)?)
    })?;
    Ok(Value::bool(!missing))
}

///
/// ### Set#proper_subset?
///
/// - proper_subset?(set) -> bool
/// - self < set -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/proper_subset=3f.html]
#[monoruby_builtin]
fn proper_subset_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let self_inner = self_val.as_hashmap_inner();
    if !is_set(other, &globals.store) {
        return Err(MonorubyErr::argumenterr("value must be a set"));
    }
    let other_inner = other.as_hashmap_inner();
    if self_inner.len() >= other_inner.len() {
        return Ok(Value::bool(false));
    }
    // Walked by position, as in `eq`.
    let missing = set_any(vm, globals, self_val, |vm, globals, k| {
        Ok(!other_inner.contains_key(k, vm, globals)?)
    })?;
    Ok(Value::bool(!missing))
}

///
/// ### Set#proper_superset?
///
/// - proper_superset?(set) -> bool
/// - self > set -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/proper_superset=3f.html]
#[monoruby_builtin]
fn proper_superset_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let self_inner = self_val.as_hashmap_inner();
    if !is_set(other, &globals.store) {
        return Err(MonorubyErr::argumenterr("value must be a set"));
    }
    let other_inner = other.as_hashmap_inner();
    if self_inner.len() <= other_inner.len() {
        return Ok(Value::bool(false));
    }
    // Walked by position, as in `eq`.
    let missing = set_any(vm, globals, other, |vm, globals, k| {
        Ok(!self_inner.contains_key(k, vm, globals)?)
    })?;
    Ok(Value::bool(!missing))
}

///
/// ### Set#<=>
///
/// - self <=> set -> -1 | 0 | 1 | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/=3c=3d=3e.html]
#[monoruby_builtin]
fn spaceship(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    if !is_set(other, &globals.store) {
        return Ok(Value::nil());
    }
    let self_val = lfp.self_val();
    let self_inner = self_val.as_hashmap_inner();
    let other_inner = other.as_hashmap_inner();

    // Both sets are walked by position, as in `eq`.
    let self_sub_other = !set_any(vm, globals, self_val, |vm, globals, k| {
        Ok(!other_inner.contains_key(k, vm, globals)?)
    })?;
    let other_sub_self = !set_any(vm, globals, other, |vm, globals, k| {
        Ok(!self_inner.contains_key(k, vm, globals)?)
    })?;

    if self_sub_other && other_sub_self {
        Ok(Value::integer(0))
    } else if self_sub_other {
        Ok(Value::integer(-1))
    } else if other_sub_self {
        Ok(Value::integer(1))
    } else {
        Ok(Value::nil())
    }
}

///
/// ### Set#disjoint?
///
/// - disjoint?(enum) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/disjoint=3f.html]
#[monoruby_builtin]
fn disjoint_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();

    if is_set(other, &globals.store) {
        Ok(Value::bool(!sets_intersect(vm, globals, self_val, other)?))
    } else {
        vm.with_temp_scope(|vm| {
            let elems = match enum_to_vec(vm, globals, other) {
                Ok(v) => v,
                Err(_) => return Err(MonorubyErr::argumenterr("value must be enumerable")),
            };
            let self_inner = self_val.as_hashmap_inner();
            for elem in elems {
                // Hashed even when the Set is empty (#2207).
                if self_inner.contains_key_hashing(elem, vm, globals)? {
                    return Ok(Value::bool(false));
                }
            }
            Ok(Value::bool(true))
        })
    }
}

///
/// ### Set#intersect?
///
/// - intersect?(enum) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/intersect=3f.html]
#[monoruby_builtin]
fn intersect_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();

    if is_set(other, &globals.store) {
        Ok(Value::bool(sets_intersect(vm, globals, self_val, other)?))
    } else {
        vm.with_temp_scope(|vm| {
            let elems = match enum_to_vec(vm, globals, other) {
                Ok(v) => v,
                Err(_) => return Err(MonorubyErr::argumenterr("value must be enumerable")),
            };
            let self_inner = self_val.as_hashmap_inner();
            for elem in elems {
                // Hashed even when the Set is empty (#2207).
                if self_inner.contains_key_hashing(elem, vm, globals)? {
                    return Ok(Value::bool(true));
                }
            }
            Ok(Value::bool(false))
        })
    }
}

/// `disjoint?` / `intersect?` with a Set: whether `set` and `other` share
/// a member. The smaller one is walked by position, as in `eq`, and each
/// of its members looked up in the other.
fn sets_intersect(
    vm: &mut Executor,
    globals: &mut Globals,
    set: Value,
    other: Value,
) -> Result<bool> {
    let (walked, probed) = if set.as_hashmap_inner().len() <= other.as_hashmap_inner().len() {
        (set, other)
    } else {
        (other, set)
    };
    let probed_inner = probed.as_hashmap_inner();
    set_any(vm, globals, walked, |vm, globals, k| {
        probed_inner.contains_key(k, vm, globals)
    })
}

/// The Enumerator a block-less Set iterator answers: as long as the set
/// is at the time it is asked (CRuby's `set_enum_size`, #2708).
fn sized_enumerator(
    vm: &mut Executor,
    self_val: Value,
    method: &str,
    pc: BytecodePtr,
) -> Result<Value> {
    vm.generate_enumerator_inner(
        ENUMERATOR_CLASS,
        IdentId::get_id(method),
        self_val,
        vec![],
        None,
        pc,
        EnumSize::Method(IdentId::get_id("size")),
    )
}

///
/// ### Set#delete_if
///
/// - delete_if {|o| ... } -> self
/// - delete_if -> Enumerator
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/delete_if.html]
#[monoruby_builtin]
fn delete_if(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let bh = match lfp.block() {
        None => {
            return sized_enumerator(vm, lfp.self_val(), "delete_if", pc);
        }
        Some(block) => block,
    };
    set_delete_where(vm, globals, lfp.self_val(), bh, true)?;
    Ok(lfp.self_val())
}

///
/// ### Set#keep_if
///
/// - keep_if {|o| ... } -> self
/// - keep_if -> Enumerator
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/keep_if.html]
#[monoruby_builtin]
fn keep_if(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let bh = match lfp.block() {
        None => {
            return sized_enumerator(vm, lfp.self_val(), "keep_if", pc);
        }
        Some(block) => block,
    };
    set_delete_where(vm, globals, lfp.self_val(), bh, false)?;
    Ok(lfp.self_val())
}

///
/// ### Set#select!
///
/// - select! {|o| ... } -> self | nil
/// - filter! {|o| ... } -> self | nil
/// - select! -> Enumerator
/// - filter! -> Enumerator
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/select=21.html]
#[monoruby_builtin]
fn select_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let bh = match lfp.block() {
        None => {
            return sized_enumerator(vm, lfp.self_val(), "select!", pc);
        }
        Some(block) => block,
    };
    if set_delete_where(vm, globals, lfp.self_val(), bh, false)? {
        Ok(lfp.self_val())
    } else {
        Ok(Value::nil())
    }
}

///
/// ### Set#reject!
///
/// - reject! {|o| ... } -> self | nil
/// - reject! -> Enumerator
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/reject=21.html]
#[monoruby_builtin]
fn reject_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let bh = match lfp.block() {
        None => {
            return sized_enumerator(vm, lfp.self_val(), "reject!", pc);
        }
        Some(block) => block,
    };
    if set_delete_where(vm, globals, lfp.self_val(), bh, true)? {
        Ok(lfp.self_val())
    } else {
        Ok(Value::nil())
    }
}

///
/// ### Set#collect!
///
/// - collect! {|o| ... } -> self
/// - map! {|o| ... } -> self
/// - collect! -> Enumerator
/// - map! -> Enumerator
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/collect=21.html]
#[monoruby_builtin]
fn collect_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let bh = match lfp.block() {
        None => {
            return sized_enumerator(vm, lfp.self_val(), "collect!", pc);
        }
        Some(block) => block,
    };
    lfp.self_val().ensure_not_frozen(&globals.store)?;
    let data = vm.get_block_data(globals, bh)?;
    vm.with_temp_scope(|vm| {
        // Block return values are freshly allocated; stash them in a GC-rooted
        // Array on the temp_stack so they survive both the collection loop
        // and the subsequent insert loop (which calls Ruby-level .hash/.eql?).
        vm.temp_array_new(Some(lfp.self_val().as_hash().len()));
        let new_elems_idx = vm.temp_len() - 1;
        // Walked, not snapshotted: see `set_walk`.
        set_walk(vm, globals, lfp.self_val(), |vm, globals, val| {
            let mapped = vm.invoke_block(globals, &data, &[val])?;
            vm.temp_at(new_elems_idx).as_array().push(mapped);
            Ok(())
        })?;
        let self_val = lfp.self_val();
        // A walk that encloses this call. The block has run for every
        // member by now, as in CRuby, whose `set_i_collect` ends in
        // `set_i_initialize_copy`.
        check_replace_during_iteration(self_val)?;
        // CRuby rebuilds `self` from a freshly allocated Set of the same
        // class — and, since 4.0.9, the same comparison mode — so the mapped
        // elements are compared the way `self` compares and the flag stays.
        self_val.as_hash().clear()?;
        let n = vm.temp_at(new_elems_idx).as_array().len();
        for i in 0..n {
            let elem = vm.temp_at(new_elems_idx).as_array()[i];
            set_add(self_val, elem, vm, globals)?;
        }
        Ok(self_val)
    })
}

///
/// ### Set#flatten
///
/// - flatten -> Set
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/flatten.html]
#[monoruby_builtin]
fn flatten(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    // Of `self`'s class and (since 4.0.9) comparison mode.
    let mut result = new_empty_set_like(self_val, &globals.store)?;
    let mut seen = std::collections::HashSet::new();
    seen.insert(self_val.id());
    // `result` is held only here while members' `#hash` / `#eql?` run:
    // root it, or a collection there frees it.
    vm.with_temp_scope(|vm| {
        vm.temp_push(result);
        flatten_set_into(&mut result, self_val, vm, globals, &mut seen)?;
        Ok(result)
    })
}

fn flatten_set_into(
    result: &mut Value,
    set: Value,
    vm: &mut Executor,
    globals: &mut Globals,
    seen: &mut std::collections::HashSet<u64>,
) -> Result<()> {
    // Walked by position (`set_any`), as CRuby's `set_flatten_merge`
    // walks it: from a snapshot, the members a `#hash` deleted would be
    // held by the snapshot alone, and a collection would free them before
    // their turn. A nested set stays rooted while it is flattened.
    set_any(vm, globals, set, |vm, globals, val| {
        if is_set(val, &globals.store) {
            if !seen.insert(val.id()) {
                return Err(MonorubyErr::argumenterr(
                    "tried to flatten recursive Set".to_string(),
                ));
            }
            flatten_set_into(result, val, vm, globals, seen)?;
            seen.remove(&val.id());
        } else {
            result
                .as_hash().aset(val, Value::bool(true), vm, globals)?;
        }
        Ok(false)
    })?;
    Ok(())
}

///
/// ### Set#flatten!
///
/// - flatten! -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/flatten=21.html]
#[monoruby_builtin]
fn flatten_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let keys = set_keys(self_val);
    let has_nested = keys.iter().any(|v| is_set(*v, &globals.store));
    if !has_nested {
        return Ok(Value::nil());
    }
    self_val.ensure_not_frozen(&globals.store)?;
    let mut result = new_empty_set_like(self_val, &globals.store)?;
    let mut seen = std::collections::HashSet::new();
    seen.insert(self_val.id());
    // `result` is held only here while members' `#hash` / `#eql?` run,
    // both while it is built and while `self` is refilled from it: root
    // it, or a collection there frees it.
    vm.with_temp_scope(|vm| {
        vm.temp_push(result);
        flatten_set_into(&mut result, self_val, vm, globals, &mut seen)?;
        // `replace(self, flatten(self))`: the flattened set compares like
        // `self` (since 4.0.9), so the flag survives the swap.
        let self_val = lfp.self_val();
        check_replace_during_iteration(self_val)?;
        self_val.as_hash().clear()?;
        let new_keys = set_keys(result);
        for k in new_keys {
            set_add(self_val, k, vm, globals)?;
        }
        Ok(self_val)
    })
}

///
/// ### Set#join
///
/// - join(sep = "") -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/join.html]
#[monoruby_builtin]
fn join(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let sep = if let Some(s) = arg0 {
        if s.is_nil() {
            String::new()
        } else {
            s.coerce_to_string(vm, globals)?
        }
    } else {
        String::new()
    };
    // The members are the ones the set held when `join` began, as CRuby
    // joins `to_a`, and they are rooted with it: one that a `#to_s`
    // deletes is held by nothing else, and a collection frees it before
    // its turn.
    vm.with_temp_scope(|vm| {
        let keys = set_keys_rooted(vm, lfp.self_val());
        let mut result = String::new();
        for (i, k) in keys.iter().enumerate() {
            if i > 0 {
                result.push_str(&sep);
            }
            let s_val = vm.invoke_method_inner(globals, IdentId::TO_S, *k, &[], None, None)?;
            if let Some(s) = s_val.is_str() {
                result.push_str(s);
            } else {
                result.push_str(&s_val.to_s(&globals.store));
            }
        }
        Ok(Value::string(result))
    })
}

///
/// ### Set#classify
///
/// - classify {|o| ... } -> Hash
/// - classify -> Enumerator
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/classify.html]
#[monoruby_builtin]
fn classify(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let bh = match lfp.block() {
        None => {
            return sized_enumerator(vm, lfp.self_val(), "classify", pc);
        }
        Some(block) => block,
    };
    let data = vm.get_block_data(globals, bh)?;
    // Result is a Hash mapping classification → Set
    let result_hash = Value::hash_from_inner(Default::default());
    // `result_hash`, the per-iteration block result, and any freshly-built
    // subset must stay reachable across the GC that `invoke_block` /
    // `new_empty_set` / `insert` can trigger (e.g. under gc-stress). They live
    // only in Rust locals, so without rooting them on the temp stack the
    // unrooted `result_hash` becomes a use-after-free — it manifested as a
    // `RValue::ty()` unwrap-on-`None` panic (a swept, dead RVALUE).
    vm.with_temp_scope(|vm| {
        vm.temp_push(result_hash);
        // Walked, not snapshotted: see `set_walk`. The block may delete the
        // member it is given, so the member is rooted with its
        // classification until it is added to a subset below.
        set_walk(vm, globals, lfp.self_val(), |vm, globals, k| {
            let classification = vm.invoke_block(globals, &data, &[k])?;
            let depth = vm.temp_len();
            vm.temp_push(classification);
            vm.temp_push(k);
            let existing = result_hash.as_hashmap_inner().get(classification, vm, globals)?;
            if let Some(set) = existing {
                set.as_hash().aset(k, Value::bool(true), vm, globals)?;
            } else {
                // Each subset is of `self`'s class and (since 4.0.9)
                // comparison mode.
                let new_set = new_empty_set_like(lfp.self_val(), &globals.store)?;
                vm.temp_push(new_set);
                new_set.as_hash().aset(k, Value::bool(true), vm, globals)?;
                result_hash.as_hash().aset(classification, new_set, vm, globals)?;
            }
            vm.temp_clear(depth);
            Ok(())
        })?;
        Ok(result_hash)
    })
}

///
/// ### Set#divide
///
/// - divide {|o| ... } -> Set
/// - divide {|o1, o2| ... } -> Set
/// - divide -> Enumerator
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/divide.html]
#[monoruby_builtin]
fn divide(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let bh = match lfp.block() {
        None => {
            return sized_enumerator(vm, lfp.self_val(), "divide", pc);
        }
        Some(block) => block,
    };
    let data = vm.get_block_data(globals, bh)?;

    // Check block arity to determine mode.
    //
    // When `divide` is driven through its own no-block Enumerator
    // (`set.divide` then `.each { |a, b| ... }`), the block it receives
    // is the internal enumerator yielder proc, not the user's block, so
    // its declared arity is meaningless here. `Enumerator#each` records
    // the real user-block arity on `Globals`; use that instead.
    let arity = if data.func_id() == Some(crate::globals::YIELDER_FUNCID) {
        globals.current_enum_block_arity().unwrap_or(1)
    } else if let Some(fid) = data.func_id() {
        globals[fid].arity()
    } else {
        1
    };
    if arity == 2 {
        // Arity-2 mode: group elements by strongly-connected components
        // of the directed graph with edge i->j iff block(keys[i], keys[j])
        // returns truthy. Block is called for every ordered pair (i, j)
        // where i != j.
        // The pairs are taken from a snapshot of the members, which is
        // rooted: the block may delete members from the set, leaving
        // `keys` their only holder.
        vm.with_temp_scope(|vm| {
            let keys = set_keys_rooted(vm, lfp.self_val());
            let n = keys.len();
            let mut adj: Vec<Vec<usize>> = vec![Vec::new(); n];
            for i in 0..n {
                for j in 0..n {
                    if i == j {
                        continue;
                    }
                    let result = vm.invoke_block(globals, &data, &[keys[i], keys[j]])?;
                    if result.as_bool() {
                        adj[i].push(j);
                    }
                }
            }
            // Tarjan's SCC
            let mut index_counter: usize = 0;
            let mut stack: Vec<usize> = Vec::new();
            let mut on_stack: Vec<bool> = vec![false; n];
            let mut idx: Vec<Option<usize>> = vec![None; n];
            let mut low: Vec<usize> = vec![0; n];
            let mut sccs: Vec<Vec<usize>> = Vec::new();
            // Iterative Tarjan to avoid stack overflow on large sets.
            enum Step {
                Enter(usize),
                Resume(usize, usize),
            }
            for start in 0..n {
                if idx[start].is_some() {
                    continue;
                }
                let mut work: Vec<Step> = vec![Step::Enter(start)];
                while let Some(step) = work.pop() {
                    match step {
                        Step::Enter(v) => {
                            idx[v] = Some(index_counter);
                            low[v] = index_counter;
                            index_counter += 1;
                            stack.push(v);
                            on_stack[v] = true;
                            work.push(Step::Resume(v, 0));
                        }
                        Step::Resume(v, i) => {
                            if i < adj[v].len() {
                                let w = adj[v][i];
                                work.push(Step::Resume(v, i + 1));
                                if idx[w].is_none() {
                                    work.push(Step::Enter(w));
                                } else if on_stack[w] {
                                    if let Some(wi) = idx[w] {
                                        if wi < low[v] {
                                            low[v] = wi;
                                        }
                                    }
                                }
                            } else {
                                // Propagate low from children that have returned.
                                for &w in &adj[v] {
                                    if on_stack[w] && low[w] < low[v] {
                                        low[v] = low[w];
                                    }
                                }
                                if Some(low[v]) == idx[v] {
                                    let mut comp = Vec::new();
                                    while let Some(w) = stack.pop() {
                                        on_stack[w] = false;
                                        comp.push(w);
                                        if w == v {
                                            break;
                                        }
                                    }
                                    sccs.push(comp);
                                }
                            }
                        }
                    }
                }
            }
            let result_set = new_empty_set();
            // Root `result_set` and each freshly-built `subset` across the GC that
            // `set_from_iter` / `insert` can trigger (see `classify`).
            vm.with_temp_scope(|vm| {
                vm.temp_push(result_set);
                for comp in sccs {
                    let elems: Vec<Value> = comp.into_iter().map(|i| keys[i]).collect();
                    let subset = set_from_iter_like(lfp.self_val(), elems.into_iter(), vm, globals)?;
                    let depth = vm.temp_len();
                    vm.temp_push(subset);
                    result_set.as_hash().aset(subset, Value::bool(true), vm, globals)?;
                    vm.temp_clear(depth);
                }
                Ok(result_set)
            })
        })
    } else {
        // Arity-1 mode: classify and return set of sets
        let mut groups: std::collections::HashMap<u64, Vec<Value>> = std::collections::HashMap::new();
        let mut group_order: Vec<u64> = Vec::new();
        // The whole grouping runs inside one temp scope: each
        // classification value is kept rooted so its identity (`id()`,
        // the group key) can't be recycled by a GC for a later,
        // different classification — under per-safepoint stress a freed
        // result's address is reused almost immediately.
        vm.with_temp_scope(|vm| {
            // Walked, not snapshotted (see `set_walk`); a member is rooted
            // as it is grouped, since the block may delete it from the set
            // later, leaving `groups` its only holder.
            set_walk(vm, globals, lfp.self_val(), |vm, globals, k| {
                let classification = vm.invoke_block(globals, &data, &[k])?;
                vm.temp_push(classification);
                vm.temp_push(k);
                let key = classification.id() as u64;
                if !groups.contains_key(&key) {
                    group_order.push(key);
                }
                groups.entry(key).or_default().push(k);
                Ok(())
            })?;
            let result_set = new_empty_set();
            // Root `result_set` and each freshly-built `subset` across the GC
            // that `set_from_iter` / `insert` can trigger (see `classify`).
            vm.temp_push(result_set);
            for key in group_order {
                if let Some(elems) = groups.remove(&key) {
                    let subset = set_from_iter_like(lfp.self_val(), elems.into_iter(), vm, globals)?;
                    let depth = vm.temp_len();
                    vm.temp_push(subset);
                    result_set.as_hash().aset(subset, Value::bool(true), vm, globals)?;
                    vm.temp_clear(depth);
                }
            }
            Ok(result_set)
        })
    }
}

///
/// ### Set#reset
///
/// - reset -> self
///
/// The members are entered again into a table of their own, which
/// replaces the receiver's once every member has been hashed: a member
/// mutated after it was added is found again under its current `#hash`,
/// members that have become `eql?` collapse into the first of them, and a
/// `#hash` that raises leaves the receiver as it was (CRuby's
/// `set_i_reset`; `Hash#rehash` is the same operation on a Hash).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/reset.html]
#[monoruby_builtin]
fn reset(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let hash = self_val.as_hash();
    // As in CRuby, frozenness is reported before the walk under way.
    self_val.ensure_not_frozen(&globals.store)?;
    if hash.iter_active() {
        return Err(MonorubyErr::runtimeerr("reset during iteration"));
    }
    // A copy for its comparison mode.
    let mut inner = hash.inner().clone_inner();
    inner.as_mut().clear()?;
    let tmp = Value::hash_from_inner(inner);
    vm.with_temp_scope(|vm| {
        vm.temp_push(tmp);
        hash.walk(vm, globals, |vm, globals, _, k, v| {
            // A member `eql?` to one already entered is dropped: the
            // store keeps the key it has.
            tmp.as_hash().insert(k, v, vm, globals)?;
            Ok(false)
        })?;
        self_val
            .as_hash_mut(&globals.store)?
            .replace_inner(tmp.as_hash().inner().clone_inner());
        Ok(self_val)
    })
}

///
/// ### Set#hash
///
/// - hash -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Set/i/hash.html]
#[monoruby_builtin]
fn set_hash(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    use crate::RubyHash;
    use std::hash::Hasher;
    // Hash every element through `Value::ruby_hash`, which is content-based
    // (e.g. strings hash by bytes, not by object identity). Combine with
    // XOR so the result is order-independent — two Sets with the same
    // members always hash equal regardless of insertion order.
    //
    // The per-process seeded hasher keeps element digests consistent
    // within a process while randomizing them across processes
    // (CVE-2011-4815).
    // Constant mixed in to distinguish an empty Set from other empty
    // aggregates that XOR-combine to 0.
    let mut combined: u64 = 0x5e7_5e7_5e7_5e7;
    // Walked by position (`set_any`), as CRuby's `set_i_hash` walks it:
    // from a snapshot, the members a `#hash` deleted would be held by the
    // snapshot alone, and a collection would free them before their turn.
    set_any(vm, globals, lfp.self_val(), |vm, globals, k| {
        let mut hasher = crate::value::seeded_hasher();
        k.ruby_hash(&mut hasher, vm, globals)?;
        combined ^= hasher.finish();
        Ok(false)
    })?;
    Ok(Value::from_hash_digest(combined))
}

#[cfg(test)]
mod tests;
