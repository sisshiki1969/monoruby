use super::*;
#[cfg(target_arch = "aarch64")]
use jitgen::{AbstractState, JitContext};

//
// Hash class
//

/// CRuby's `RHASH_AR_TABLE_MAX_SIZE`: up to this many pairs a Hash is an
/// "ar table", a linear array of pairs, and past it an st table. The
/// boundary is observable where the two tables answer differently —
/// `rb_hash_assoc` looks a key up by its hash only in an st table — and
/// monoruby's own inline / boxed boundary is not the same one (it is
/// about what the *keys* are), so the pair count stands in for it.
const AR_TABLE_MAX_SIZE: usize = 8;

pub(super) fn init(globals: &mut Globals) {
    globals.define_builtin_class_under_obj("Hash", HASH_CLASS, ObjTy::HASH);
    // `Hash.new(ifnone = nil, capacity: nil)` / `Hash.new { … }`. The
    // Ruby 3.4+ `capacity:` keyword is accepted (and ignored — monoruby's
    // Hash has no pre-sizing); `kw_rest = false` makes any *other* keyword
    // an ArgumentError. Positional args stay a `rest` so they are
    // forwarded verbatim to `#initialize` — a `Hash` subclass may override
    // `initialize` to take any arity, and the plain-`Hash` arity check
    // (0..1) lives there. (The previous `Effect::CAPTURE` flag was never
    // consumed anywhere, so dropping it changes no behavior.)
    // No class-level `new` here: `Hash.new` resolves to the generic
    // `Class#new` (builtins/class.rb) — allocate via `hash_alloc_func`,
    // then dispatch `#initialize`. Routing through the one true dispatch
    // path keeps subclass-overridden `initialize` (positional *and*
    // keyword arguments) working.
    globals.store[HASH_CLASS].set_alloc_func(hash_alloc_func);
    globals.define_builtin(
        HASH_CLASS,
        builtin_sig("[]", HASH_BRACKET_SIG).class_method(),
    );
    globals.define_builtin(
        HASH_CLASS,
        builtin_sig("try_convert", TRY_CONVERT_SIG).class_method(),
    );
    globals.define_builtin(
        HASH_CLASS,
        builtin_sig("ruby2_keywords_hash", RUBY2_KEYWORDS_HASH_SIG).class_method(),
    );
    globals.define_builtin(
        HASH_CLASS,
        builtin_sig("ruby2_keywords_hash?", RUBY2_KEYWORDS_HASH_P_SIG).class_method(),
    );

    // `capacity:` (kw slot `try_arg(1)`) is a pure allocation hint: it is
    // converted as CRuby converts it, and otherwise ignored.
    globals.define_builtin(
        HASH_CLASS,
        builtin_sig("initialize", INITIALIZE_SIG).private(),
    );
    globals.define_builtin(
        HASH_CLASS,
        builtin_sig("default", DEFAULT_SIG).inline(inline_gen2!(hash_default_value)),
    );
    globals.define_builtin(
        HASH_CLASS,
        builtin("default_proc", default_proc, 0).inline(inline_gen2!(hash_default_proc)),
    );
    globals.define_builtin(
        HASH_CLASS,
        builtin_sig("default_proc=", DEFAULT_PROC_ASSIGN_SIG),
    );
    globals.define_builtin(
        HASH_CLASS,
        builtin_sig("default=", DEFAULT_ASSIGN_SIG).inline(inline_gen2!(hash_default_assign)),
    );
    let fid = globals.define_builtin(HASH_CLASS, builtin_sig("==", EQ_SIG));
    globals.store.set_walker(Walker::HashEq, fid);
    globals.define_builtin(HASH_CLASS, builtin_sig("eql?", EQL_SIG));
    let hash_hash = globals.define_builtin_func(HASH_CLASS, "hash", hash, 0);
    globals.store.set_hash_hash_fid(hash_hash);
    globals.define_builtin(HASH_CLASS, builtin_sig("<", LT_SIG));
    globals.define_builtin(HASH_CLASS, builtin_sig("<=", LE_SIG));
    globals.define_builtin(HASH_CLASS, builtin_sig(">", GT_SIG));
    globals.define_builtin(HASH_CLASS, builtin_sig(">=", GE_SIG));
    let aref_fid = globals.define_builtin(
        HASH_CLASS,
        builtin_sig("[]", INDEX_SIG).inline(inline_gen2!(hash_index)),
    );
    // Positional entry access, used by Ruby-level iteration written as a
    // `while` loop over indices instead of an `each` block. Internal: the
    // index is a position in the hash's own entry order, which is not part of
    // the public Ruby interface.
    globals.define_builtin(
        HASH_CLASS,
        builtin_sig("__key_at", KEY_AT_SIG).inline(inline_gen2!(hash_key_at)),
    );
    globals.define_builtin(
        HASH_CLASS,
        builtin_sig("__value_at", VALUE_AT_SIG).inline(inline_gen2!(hash_value_at)),
    );
    // The raw entry-vector length (tombstones included) and the per-position
    // liveness test — with `__key_at`/`__value_at`, the parts of the
    // Ruby-level position-indexed traversal (`Hash#each`, builtins/hash.rb)
    // that Ruby cannot express. A delete during iteration tombstones the
    // entry in place (positions must stay stable under the walk), so the
    // walk bounds itself with `__entry_count` and skips dead positions via
    // `__live_at`.
    globals.define_builtin(
        HASH_CLASS,
        builtin("__entry_count", entry_count, 0).inline(inline_gen2!(hash_entry_count)),
    );
    globals.define_builtin(
        HASH_CLASS,
        builtin_sig("__live_at", LIVE_AT_SIG).inline(inline_gen2!(hash_live_at)),
    );
    // Where such a walk starts: the entries before it are all dead
    // (left by `shift` / `delete` of the first pair).
    globals.define_builtin_func(HASH_CLASS, "__walk_head", walk_head, 0);
    // The bound of such a walk at its end, once the entry count has moved
    // under it (a pair `tally` appended): rare, so not inlined.
    globals.define_builtin(HASH_CLASS, builtin_sig("__walk_bound", WALK_BOUND_SIG));
    // Internals of the Ruby-level `Hash#each` (builtins/hash.rb). `each`
    // lives in Ruby so that a `h.each { .. }` call site can inline both the
    // method and the block; these three are the parts that cannot.
    // The block-shape question `Hash#map` (builtins/hash.rb) asks about its
    // own block, answered without capturing it into a Proc.
    globals.define_builtin(
        HASH_CLASS,
        builtin("__block_splits_pair?", block_splits_pair, 0)
            .inline(inline_gen2!(hash_block_splits_pair)),
    );
    // How the methods Hash has in place of Enumerable's (`find`, `min_by`,
    // `flat_map`) are to hand a pair to their block.
    globals.define_builtin_func(HASH_CLASS, "__pair_block", pair_block, 0);
    // Whether the ones that walk the entries for `each` may.
    globals.define_builtin(
        HASH_CLASS,
        builtin("__each_basic?", each_basic, 0)
            .private()
            .inline(inline_gen2!(hash_each_basic)),
    );
    // A fresh, empty Hash pre-sized for n entries — the result-hash
    // allocation for the Ruby-side bulk builders (to_h / transform_*),
    // skipping the inline→boxed→indexed growth ladder.
    globals.define_builtin(
        HASH_CLASS,
        builtin_sig("__new_hash_with_capacity", NEW_HASH_WITH_CAPACITY_SIG),
    );
    // `Hash#transform_keys!` (builtins/hash.rb) builds its result in a fresh
    // hash and adopts that table here, copying no entry.
    globals.define_builtin(HASH_CLASS, builtin_sig("__take_table", TAKE_TABLE_SIG));
    // A subclass override of __dup_table must not make select modify
    // its receiver. Route both operations through a private module.
    let table = globals
        .store
        .define_module_with_identid(IdentId::get_id("Table"), HASH_CLASS)
        .id();
    globals.define_builtin(table, builtin_sig("__copy", COPY_TABLE_SIG).class_method());
    globals.define_builtin(
        table,
        builtin_sig("__retain", RETAIN_TABLE_SIG).class_method(),
    );
    // The table copy + positional value store behind `Hash#transform_values(!)`
    // (builtins/hash.rb): the keys never change, so the result is a dup of the
    // table whose value slots are overwritten in place — no per-pair digest,
    // probe, or insert.
    globals.define_builtin_func(HASH_CLASS, "__dup_table", dup_table, 0);
    // The one-probe `map.key?(k) ? map[k] : k` behind the block-less
    // `Hash#transform_keys(map)` walk. Inlined like `Hash#[]` (a direct
    // call skipping the method frame), so the mapping step is a single
    // probe with no builtin dispatch.
    globals.define_builtin(
        HASH_CLASS,
        builtin_sig("__get_or_key", GET_OR_KEY_SIG).inline(inline_gen2!(hash_get_or_key)),
    );
    globals.define_builtin(HASH_CLASS, builtin_sig("__set_value_at", SET_VALUE_AT_SIG));
    globals.define_builtin(
        HASH_CLASS,
        builtin("__iter_begin", iter_begin, 0).inline(inline_gen2!(hash_iter_begin_gen)),
    );
    globals.define_builtin(
        HASH_CLASS,
        builtin_sig("__iter_end", ITER_END_SIG).inline(inline_gen2!(hash_iter_end_gen)),
    );
    let aset_fid = globals.define_builtin(
        HASH_CLASS,
        builtin_sig("[]=", INDEX_ASSIGN_SIG).inline(inline_gen2!(hash_index_assign)),
    );
    globals.define_builtin_func(HASH_CLASS, "clear", clear, 0);
    globals.define_builtin(HASH_CLASS, builtin_sig("replace", REPLACE_SIG));
    // A method of its own, as in CRuby (`rb_hash_replace`), and private
    // as every `initialize_copy` is: what fills the copy `dup` / `clone`
    // hand to a subclass's hooks (`kernel::blank_before_copy_hooks`).
    let init_copy_fid = globals.define_builtin(
        HASH_CLASS,
        builtin_sig("initialize_copy", REPLACE_SIG).private(),
    );
    globals.store.add_replacing_initialize_copy(init_copy_fid);
    globals.define_builtin_func(HASH_CLASS, "compare_by_identity", compare_by_identity, 0);
    globals.define_builtin_func(HASH_CLASS, "rehash", rehash, 0);
    let delete_fid = globals.define_builtin(HASH_CLASS, builtin_sig("delete", DELETE_SIG));
    // collect/map: implemented in Ruby (builtins/hash.rb) for arity adaptation and subclass support
    globals.define_builtin(HASH_CLASS, builtin("each", each, 0).aliases(&["each_pair"]));
    // each_key / each_value: implemented in Ruby (builtins/hash.rb) on the
    // live positional walk, so a hot call site can inline both the method
    // and the block (same reasoning as `each`).
    globals.define_builtin(
        HASH_CLASS,
        builtin("select!", select_, 0).aliases(&["filter!"]),
    );
    globals.define_builtin(
        HASH_CLASS,
        builtin("empty?", empty_, 0).inline(inline_gen2!(hash_empty)),
    );
    globals.define_builtin(HASH_CLASS, builtin_sig("fetch", FETCH_SIG));
    let include_fid = globals.define_builtin(
        HASH_CLASS,
        builtin_sig("include?", INCLUDE_SIG)
            .aliases(&["has_key?", "key?", "member?"])
            .inline(inline_gen2!(hash_include_gen)),
    );
    let fid = globals.define_builtin_func(HASH_CLASS, "inspect", inspect, 0);
    globals.store.set_walker(Walker::HashInspect, fid);
    globals.define_builtin_alias(HASH_CLASS, "to_s", "inspect");
    globals.define_builtin(HASH_CLASS, builtin_sig("assoc", ASSOC_SIG));
    globals.define_builtin(HASH_CLASS, builtin_sig("rassoc", RASSOC_SIG));
    globals.define_builtin_func(HASH_CLASS, "invert", invert, 0);
    globals.define_builtin_func(HASH_CLASS, "keys", keys, 0);
    globals.define_builtin(HASH_CLASS, builtin_sig("merge", MERGE_SIG));
    globals.define_builtin(
        HASH_CLASS,
        builtin_sig("merge!", MERGE__SIG).aliases(&["update"]),
    );
    globals.define_builtin(HASH_CLASS, builtin_sig("__merge_kwd", MERGE_KWD_SIG));
    let size_fid = globals.define_builtin(
        HASH_CLASS,
        builtin("size", size, 0)
            .aliases(&["length"])
            .inline(inline_gen2!(hash_size)),
    );
    globals.define_builtin_func(HASH_CLASS, "delete_if", delete_if, 0);
    globals.define_builtin_func(HASH_CLASS, "reject", reject, 0);
    globals.define_builtin_func(HASH_CLASS, "shift", shift, 0);
    globals.define_builtin_func(HASH_CLASS, "reject!", reject_, 0);
    globals.define_builtin_func(HASH_CLASS, "sort", sort, 0);
    globals.define_builtin(HASH_CLASS, builtin_sig("store", INDEX_ASSIGN_SIG));
    globals.define_builtin(HASH_CLASS, builtin_sig("key", KEY_SIG));
    globals.define_builtin(
        HASH_CLASS,
        builtin_sig("has_value?", HAS_VALUE_SIG).aliases(&["value?"]),
    );
    globals.define_builtin_func(HASH_CLASS, "keep_if", keep_if, 0);
    globals.define_builtin_func(HASH_CLASS, "values", values, 0);
    globals.define_builtin_func(HASH_CLASS, "dup", dup, 0);
    globals.define_builtin(HASH_CLASS, builtin_sig("clone", CLONE_SIG));
    let identity_fid = globals.define_builtin(
        HASH_CLASS,
        builtin("compare_by_identity?", compare_by_identity_, 0)
            .inline(inline_gen2!(hash_compare_by_identity)),
    );
    globals.define_builtin(HASH_CLASS, builtin_sig("values_at", VALUES_AT_SIG));
    let to_a_fid = globals.define_builtin_func(HASH_CLASS, "to_a", to_a, 0);
    // The block-less `Hash#to_h` (builtins/hash.rb).
    globals.define_builtin(HASH_CLASS, builtin("__plain_hash", plain_hash, 0).private());
    globals.define_builtin(HASH_CLASS, builtin_sig("slice", SLICE_SIG));
    globals.define_builtin(HASH_CLASS, builtin_sig("except", EXCEPT_SIG));
    globals.define_builtin(HASH_CLASS, builtin_sig("fetch_values", FETCH_VALUES_SIG));
    globals.define_builtin_func(HASH_CLASS, "compact", compact, 0);
    globals.define_builtin_func(HASH_CLASS, "compact!", compact_, 0);
    globals.define_builtin(
        HASH_CLASS,
        builtin("__modify_check", modify_check, 0).private(),
    );
    globals.add_internal_names(
        HASH_CLASS,
        &[
            ("__size", size_fid),
            ("__aset", aset_fid),
            ("__delete", delete_fid),
            ("__compare_by_identity?", identity_fid),
            ("__to_a", to_a_fid),
        ],
    );
    // Public: `Hash#to_proc`'s lambda and `transform_keys` ask another
    // Hash, or this one from a block whose `self` may be another object.
    for (name, fid) in [("__aref", aref_fid), ("__key?", include_fid)] {
        globals.add_method(HASH_CLASS, IdentId::get_id(name), fid, Visibility::Public);
    }

    // ENV is a plain Object (extended with Enumerable in
    // builtins/env.rb) that keeps no state: its methods read and write
    // the process environment itself (`crate::environ`).
    let env = Value::object(OBJECT_CLASS);
    globals.set_constant_by_str(OBJECT_CLASS, "ENV", env);
    // CRuby's ENV is a T_DATA with no `_dump_data`: Marshal refuses it
    // (#2013). The hidden variable is how `marshal.rs` knows it.
    globals
        .store
        .set_ivar(env, IdentId::get_id("/__env"), Value::bool(true))
        .unwrap();
    globals.define_builtin_singleton(env, builtin("size", env_size, 0));
    globals.define_builtin_singleton(env, builtin("length", env_size, 0));
    globals.define_builtin_singleton(env, builtin("empty?", env_empty, 0));
    globals.define_builtin_singleton(env, builtin_sig("fetch", ENV_FETCH_SIG));
    globals.define_builtin_singleton(env, builtin_sig("[]", ENV_INDEX_SIG));
    globals.define_builtin_singleton(env, builtin_sig("[]=", ENV_INDEX_ASSIGN_SIG));
    globals.define_builtin_singleton(env, builtin_sig("store", ENV_INDEX_ASSIGN_SIG));
    globals.define_builtin_singleton(env, builtin_sig("delete", ENV_DELETE_SIG));
    globals.define_builtin_singleton(env, builtin("to_hash", env_to_hash, 0));
    globals.define_builtin_singleton(env, builtin("to_h", env_to_h, 0));
    globals.define_builtin_singleton(env, builtin("to_s", env_to_s, 0));
    globals.define_builtin_singleton(env, builtin("rehash", env_rehash, 0));
    globals.define_builtin_singleton(env, builtin_sig("assoc", ENV_ASSOC_SIG));
    globals.define_builtin_singleton(env, builtin_sig("rassoc", ENV_RASSOC_SIG));
    globals.define_builtin_singleton(env, builtin_sig("key", ENV_KEY_SIG));
    for name in ["has_key?", "include?", "key?", "member?"] {
        globals.define_builtin_singleton(env, builtin_sig(name, ENV_HAS_KEY_SIG));
    }
    for name in ["has_value?", "value?"] {
        globals.define_builtin_singleton(env, builtin_sig(name, ENV_HAS_VALUE_SIG));
    }
    globals.define_builtin_singleton(env, builtin_sig("merge!", ENV_MERGE_BANG_SIG));
    globals.define_builtin_singleton(env, builtin_sig("update", ENV_MERGE_BANG_SIG));
    globals.define_builtin_singleton(env, builtin_sig("replace", ENV_REPLACE_SIG));
    // The destructive methods. Each removal is an `unsetenv`, so the
    // variable also leaves the environment a child process inherits.
    globals.define_builtin_singleton(env, builtin("clear", env_clear, 0));
    globals.define_builtin_singleton(env, builtin("shift", env_shift, 0));
    globals.define_builtin_singleton(env, builtin("delete_if", env_delete_if, 0));
    globals.define_builtin_singleton(env, builtin("reject!", env_reject_bang, 0));
    globals.define_builtin_singleton(env, builtin("keep_if", env_keep_if, 0));
    globals.define_builtin_singleton(
        env,
        builtin("select!", env_select_bang, 0).aliases(&["filter!"]),
    );
    // The readers. They all hand out fresh frozen copies, transcoded to
    // `Encoding.default_internal` when one is set (the environment's own
    // bytes are taken to be in the locale encoding).
    globals.define_builtin_singleton(
        env,
        builtin("each_pair", env_each_pair, 0).aliases(&["each"]),
    );
    globals.define_builtin_singleton(env, builtin("each_key", env_each_key, 0));
    globals.define_builtin_singleton(env, builtin("each_value", env_each_value, 0));
    globals.define_builtin_singleton(env, builtin("keys", env_keys, 0));
    globals.define_builtin_singleton(env, builtin("values", env_values, 0));
    globals.define_builtin_singleton(env, builtin("to_a", env_to_a, 0));
    globals.define_builtin_singleton(env, builtin("invert", env_invert, 0));
    globals.define_builtin_singleton(env, builtin("select", env_select, 0).aliases(&["filter"]));
    globals.define_builtin_singleton(env, builtin("reject", env_reject, 0));
    globals.define_builtin_singleton(env, builtin_sig("values_at", ENV_VALUES_AT_SIG));
    globals.define_builtin_singleton(env, builtin_sig("slice", ENV_SLICE_SIG));
}

///
/// ### Hash#initialize
///
/// - initialize(ifnone = nil) -> self
/// - initialize {|hash, key| ... } -> self
///
/// Private hook called by `Hash.new`. Mirrors the previous Ruby
/// implementation in `builtins/hash.rb`:
///   - frozen receivers raise `FrozenError` before any mutation;
///   - giving both a positional `ifnone` *and* a block is
///     `ArgumentError("wrong number of arguments (given 1, expected 0)")`;
///   - with a block, the block becomes the hash's `default_proc`;
///   - with no block, the hash's default value is set to the
///     argument (or `nil` if none was given — explicitly resetting
///     any prior default).
/// Returns `self`.
#[monoruby_builtin]
fn initialize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
    arg0: Option<Value>,
    #[kw] capacity: Option<Value>,
) -> Result<Value> {
    let mut hash = lfp.self_val().as_hash_mut(&globals.store)?;
    // `capacity:` sizes nothing here, but `rb_hash_init` reads whatever
    // is given with NUM2LONG, nil included.
    if let Some(capa) = capacity {
        capa.num2long(vm, globals)?;
    }
    if let Some(bh) = lfp.block() {
        if arg0.is_some() {
            return Err(MonorubyErr::argumenterr(
                "wrong number of arguments (given 1, expected 0)",
            ));
        }
        hash.set_defalut_proc(vm.generate_proc(globals, bh, pc)?, vm, globals)?;
    } else {
        hash.set_defalut_value(arg0.unwrap_or_default(), vm, globals)?;
    }
    Ok(lfp.self_val())
}

/// Allocator for `Hash` and its subclasses.
pub(crate) extern "C" fn hash_alloc_func(class_id: ClassId, _: &mut Globals) -> Value {
    Value::hash_with_class_and_default(class_id, Value::nil())
}

/// Build an Enumerator whose `size` returns the receiver hash's current size.
fn hash_to_sized_enum(
    vm: &mut Executor,
    globals: &Globals,
    method: IdentId,
    self_val: Value,
    pc: BytecodePtr,
) -> Result<Value> {
    // The Enumerator records the name the *call site* used, so
    // `{a: 1}.filter!` reads `…:filter!` rather than `…:select!` (CRuby's
    // `rb_frame_this_func()`); `method` is the definition name, and the
    // fallback wherever the call site cannot be trusted to name it.
    let method = super::kernel::invoked_name(vm, globals, self_val, method);
    let size = Value::integer(self_val.as_hash().len() as i64);
    vm.generate_enumerator_with_size(method, self_val, vec![], pc, Some(size))
}

///
/// ### Hash.[]
///
/// - Hash[] -> {}
/// - Hash[key, value, ...] -> {key => value, ...}
/// - Hash[hash] -> new_hash (copy)
/// - Hash[object] -> attempts conversion
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/s/=5b=5d.html]
#[monoruby_builtin]
fn hash_bracket(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    let len = args.len();
    // The result is built in a Hash on the temp stack, not in a bare
    // `HashmapInner`: `aset` stores the frozen copy of an unfrozen String
    // key, which nothing else references, and the next key's `hash` /
    // `eql?` or the next element's `to_ary` may run a collection.
    vm.with_temp_scope(|vm| {
        let mut result = Value::hash_from_inner(HashmapInner::default());
        vm.temp_push(result);
        match len {
            0 => {}
            1 => {
                let arg = args[0];
                if arg.try_hash_ty().is_some() {
                    // Single hash argument: return a fresh hash with copied entries
                    // (do NOT carry over default value/proc or compare_by_identity).
                    result = copy_pairs(result, arg.as_hash(), vm, globals)?;
                } else if let Some(ary) = arg.try_array_ty() {
                    // Single array argument: try to convert [[k,v], ...] to hash
                    hash_from_array_pairs(result.as_hash(), ary, vm, globals)?;
                } else {
                    // Try to_hash first. What `to_hash` / `to_ary` answers is
                    // referenced from nowhere else, so it goes on the temp
                    // stack while its entries are copied.
                    let to_hash_id = IdentId::get_id("to_hash");
                    if let Some(coerced) =
                        crate::coerce::check_funcall(vm, globals, arg, to_hash_id)?
                        && coerced.try_hash_ty().is_some()
                    {
                        vm.temp_push(coerced);
                        result = copy_pairs(result, coerced.as_hash(), vm, globals)?;
                    } else if let Some(coerced) =
                        crate::coerce::check_funcall(vm, globals, arg, IdentId::TO_ARY)?
                        && let Some(ary) = coerced.try_array_ty()
                    {
                        vm.temp_push(coerced);
                        hash_from_array_pairs(result.as_hash(), ary, vm, globals)?;
                    } else {
                        return Err(MonorubyErr::argumenterr(
                            "odd number of arguments for Hash".to_string(),
                        ));
                    }
                }
            }
            _ => {
                if len % 2 != 0 {
                    return Err(MonorubyErr::argumenterr(
                        "odd number of arguments for Hash".to_string(),
                    ));
                }
                let mut map = result.as_hash();
                for i in (0..len).step_by(2) {
                    map.aset(args[i], args[i + 1], vm, globals)?;
                }
            }
        }
        // Tag the result with the calling class so `MyHash[...]` returns a
        // `MyHash`. Do NOT call `#initialize` on the subclass (matches CRuby).
        if class_id != HASH_CLASS {
            result.change_class_fresh(class_id);
        }
        Ok(result)
    })
}

/// `Hash[hash]`: the Hash that takes the place of the empty *dst* as a
/// copy of *src*'s pairs, without its default or its compare_by_identity
/// mode. CRuby's `rb_hash_s_create` copies the table as it stands
/// (`hash_copy`), so no key is hashed again and no Ruby code runs; only a
/// Hash that compares by identity is stored pair by pair, since the copy
/// keys on `hash` / `eql?`. Both Hashes must be rooted.
fn copy_pairs(dst: Value, src: Hashmap, vm: &mut Executor, globals: &mut Globals) -> Result<Value> {
    if src.is_empty() {
        return Ok(dst);
    }
    if src.is_compare_by_identity() {
        aset_pairs(dst.as_hash(), src, vm, globals)?;
        return Ok(dst);
    }
    let mut inner = src.inner().clone_inner();
    // `clone_inner` copies the default (`Hash#dup` semantics); drop it.
    inner
        .as_mut()
        .set_defalut_value(Value::nil(), vm, globals)?;
    Ok(Value::hash_from_inner(inner))
}

/// Store every pair of `src` into `dst` with `aset`, in order. Both must
/// be rooted. `src` is walked as CRuby's `rb_hash_foreach` walks it
/// (`Hashmap::walk`): the keys' `hash` / `eql?` may change it meanwhile.
fn aset_pairs(
    mut dst: Hashmap,
    src: Hashmap,
    vm: &mut Executor,
    globals: &mut Globals,
) -> Result<()> {
    src.walk(vm, globals, |vm, globals, _, k, v| {
        dst.aset(k, v, vm, globals)?;
        Ok(false)
    })?;
    Ok(())
}

/// Store the elements of `ary` (expected to be [k,v] pairs) into `map`.
///
/// `[k, v]` pairs become entries; `[k]` becomes `k => nil` (matching CRuby).
/// Anything else raises `ArgumentError` with the index of the offending element.
/// `map` and `ary` must be rooted: the elements' `to_ary` and the keys'
/// `hash` / `eql?` run Ruby.
fn hash_from_array_pairs(
    mut map: Hashmap,
    ary: Array,
    vm: &mut Executor,
    globals: &mut Globals,
) -> Result<()> {
    // By index, with the length read again each time (as CRuby's
    // `rb_hash_s_create` walks it): a `to_ary` may change the Array.
    vm.with_temp_scope(|vm| {
        // Two slots, kept for the walk, hold the pair being stored.
        let slot = vm.temp_len();
        vm.temp_push(Value::nil());
        vm.temp_push(Value::nil());
        let mut idx = 0;
        while idx < ary.len() {
            let elem = ary[idx];
            let Some(pair) = elem.check_array_type(vm, globals)? else {
                // CRuby formats `nil`/`true`/`false` literally and uses
                // class name for everything else.
                let label = if elem.is_nil() {
                    "nil".to_string()
                } else if elem.id() == crate::value::TRUE_VALUE {
                    "true".to_string()
                } else if elem.id() == crate::value::FALSE_VALUE {
                    "false".to_string()
                } else {
                    elem.get_real_class_name(globals)
                };
                return Err(MonorubyErr::argumenterr(format!(
                    "wrong element type {} at {} (expected array)",
                    label, idx
                ))
                .quoting_cstr(globals, elem));
            };
            let (k, v) = match pair.len() {
                1 => (pair[0], Value::nil()),
                2 => (pair[0], pair[1]),
                n => {
                    return Err(MonorubyErr::argumenterr(format!(
                        "invalid number of elements ({} for 1..2)",
                        n
                    )));
                }
            };
            // The key and the value wait on the temp stack while `aset`
            // runs the key's `hash` / `eql?`: the pair may be one that
            // `to_ary` made, referenced from nowhere else, or that Ruby
            // code may empty, and a collection would then free what is
            // about to be stored.
            vm.temp_set(slot, k);
            vm.temp_set(slot + 1, v);
            map.aset(k, v, vm, globals)?;
            idx += 1;
        }
        Ok(())
    })
}

///
/// ### Hash.try_convert
///
/// - try_convert(obj) -> Hash | nil
///
/// Tries to convert obj into a Hash, using to_hash method.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/s/try_convert.html]
///
/// ### Hash.ruby2_keywords_hash
/// - ruby2_keywords_hash(hash) -> Hash
///
/// Returns a duplicate of `hash` carrying the ruby2_keywords flag
/// (a `*rest` splat whose final element carries the flag turns it
/// back into keywords at dispatch).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/s/ruby2_keywords_hash.html]
#[monoruby_builtin]
fn ruby2_keywords_hash(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    h: Value,
) -> Result<Value> {
    if h.try_hash_ty().is_none() {
        return Err(MonorubyErr::typeerr(format!(
            "no implicit conversion of {} into Hash",
            h.builtin_class_name(&globals.store)
        ))
        .quoting(&globals.store, h));
    }
    // A full dup: preserves the receiver's class (Hash subclass) and
    // instance variables, exactly like the generic Object#dup path.
    let dup = h.dup();
    dup.try_hash_ty().unwrap().set_ruby2_keywords_flag();
    Ok(dup)
}

///
/// ### Hash.ruby2_keywords_hash?
/// - ruby2_keywords_hash?(hash) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/s/ruby2_keywords_hash=3f.html]
#[monoruby_builtin]
fn ruby2_keywords_hash_p(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    h: Value,
) -> Result<Value> {
    if h.try_hash_ty().is_none() {
        return Err(MonorubyErr::typeerr(format!(
            "no implicit conversion of {} into Hash",
            h.builtin_class_name(&globals.store)
        ))
        .quoting(&globals.store, h));
    }
    Ok(Value::bool(h.as_hashmap_inner().ruby2_keywords_flag()))
}

#[monoruby_builtin]
fn try_convert(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    Ok(match arg0.check_hash_type(vm, globals)? {
        Some(h) => h.as_val(),
        None => Value::nil(),
    })
}

///
/// ### Hash#default
///
/// - default -> object | nil
/// - default(key) -> object | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/default.html]
#[monoruby_builtin]
fn default(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let hash = lfp.self_val().as_hash();
    match arg0 {
        Some(key) => builtin_default_for(vm, globals, lfp.self_val(), key),
        None => {
            let default = hash.defalut_value().unwrap_or_default();
            Ok(default)
        }
    }
}

///
/// ### Hash#default_proc
///
/// - default_proc -> Proc | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/default_proc.html]
#[monoruby_builtin]
fn default_proc(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let hash = lfp.self_val().as_hash();
    Ok(hash.defalut_proc().map(Proc::as_val).unwrap_or_default())
}

///
/// ### Hash#default_proc=
///
/// - default_proc=(proc_or_nil)
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/default_proc=3d.html]
#[monoruby_builtin]
fn default_proc_assign(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    lfp.self_val().ensure_not_frozen(&globals.store)?;
    if arg.is_nil() {
        let mut hash = lfp.self_val().as_hash();
        hash.set_defalut_value(Value::nil(), vm, globals)?;
        return Ok(Value::nil());
    }
    // Coerce via :to_proc when arg is not already a Proc, mirroring CRuby.
    let proc_val = if arg.is_proc().is_some() {
        arg
    } else {
        let to_proc_id = IdentId::TO_PROC;
        let coerced =
            vm.invoke_method_if_exists(globals, to_proc_id, arg, &[], None, None)?;
        match coerced {
            Some(v) if v.is_proc().is_some() => v,
            _ => {
                return Err(MonorubyErr::typeerr(format!(
                    "wrong default_proc type {} (expected Proc)",
                    arg.get_real_class_name(globals)
                ))
                .quoting(globals, arg));
            }
        }
    };
    let proc = proc_val.is_proc().unwrap();
    // For lambdas, the arity must be exactly 2 (matches CRuby's hash.c).
    let func_id = proc.func_id();
    let is_lambda = !globals[func_id].is_block_style();
    if is_lambda {
        let arity = globals[func_id].arity();
        if arity != 2 {
            return Err(MonorubyErr::typeerr(format!(
                "default_proc takes two arguments (2 for {arity})"
            )));
        }
    }
    let mut hash = lfp.self_val().as_hash();
    hash.set_defalut_proc(proc, vm, globals)?;
    Ok(proc_val)
}

///
/// ### Hash#default=
///
/// - default=(value)
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/default=3d.html]
#[monoruby_builtin]
fn default_assign(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    default: Value,
) -> Result<Value> {
    lfp.self_val().ensure_not_frozen(&globals.store)?;
    lfp.self_val()
        .as_hash()
        .set_defalut_value(default, vm, globals)?;
    Ok(default)
}

///
/// ### Hash#length
///
/// - length -> Integer
/// - size -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/length.html]
#[monoruby_builtin]
fn size(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let len = lfp.self_val().as_hash().len();
    Ok(Value::integer(len as i64))
}

///
/// ### Hash#==
///
/// - self == other -> bool
/// - self === other -> bool
/// - self.eql?(other) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/length.html]
#[monoruby_builtin]
fn eq(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    rhs_v: Value,
) -> Result<Value> {
    if rhs_v.try_hash_ty().is_none() {
        return Ok(Value::bool(false));
    }
    Ok(Value::bool(eq_hashes(vm, globals, lfp.self_val(), rhs_v)?))
}

/// `lhs == rhs` for two Hashes: `rb_hash_equal` past its type check.
///
/// Called for the receiver of `Hash#==` and, through
/// [`Executor::eq_element`], for every Hash nested in it (or in an
/// Array) whose `==` is this one ([`Walker`]): a level of nesting is one
/// frame of this function, kept small for that (the walk is compiled into
/// it rather than called). The two Hashes are the caller's to keep
/// alive.
pub(crate) fn eq_hashes(
    vm: &mut Executor,
    globals: &mut Globals,
    lhs_v: Value,
    rhs_v: Value,
) -> Result<bool> {
    // A Hash equals itself, whatever it holds — `rb_hash_equal` answers
    // that before looking at a single entry, and it is not only a
    // shortcut: `h = { x: Float::NAN }; h == h` is true in CRuby, and was
    // false here.
    if lhs_v.id() == rhs_v.id() {
        return Ok(true);
    }
    let (lhs, rhs) = (lhs_v.as_hash(), rhs_v.as_hash());
    if lhs.len() != rhs.len() {
        return Ok(false);
    }
    // Two *non-empty* hashes that differ only in `compare_by_identity` are
    // not equal (their key-equality semantics differ). Two empty hashes
    // are equal regardless of the flag, matching CRuby.
    if lhs.len() != 0 && lhs.is_compare_by_identity() != rhs.is_compare_by_identity() {
        return Ok(false);
    }
    let pair = (lhs_v.id(), rhs_v.id());
    if !crate::value::enter_paired(pair) {
        return Ok(true);
    }
    // Walked as `rb_hash_foreach(hash1, eql_i)` walks it: the keys'
    // `hash` / `eql?` and the values' `==` may change the receiver.
    let differ = lhs.walk(vm, globals, |vm, globals, _, k, lhs_value| {
        // `rb_equal` per value, identity included: that is what makes
        // `{ x: Float::NAN } == { x: Float::NAN }` true, since both
        // hold the same NaN.
        Ok(match rhs.get_deep(k, vm, globals)? {
            Some(rhs_value) => {
                lhs_value.id() != rhs_value.id() && !vm.eq_element(globals, lhs_value, rhs_value)?
            }
            None => true,
        })
    });
    crate::value::leave_paired(pair);
    Ok(!differ?)
}

///
/// ### Hash#eql?
///
/// - eql?(other) -> bool
///
/// Like `==`, but compares values via `#eql?` rather than `#==`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/eql=3f.html]
#[monoruby_builtin]
fn eql(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    rhs_v: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    // Identity first, as in `==` above.
    if self_val.id() == rhs_v.id() {
        return Ok(Value::bool(true));
    }
    let lhs = self_val.as_hash();
    let rhs = if let Some(rhs) = rhs_v.try_hash_ty() {
        rhs
    } else {
        return Ok(Value::bool(false));
    };
    if lhs.len() != rhs.len() {
        return Ok(Value::bool(false));
    }
    // Two *non-empty* hashes that differ only in `compare_by_identity` are
    // not equal (their key-equality semantics differ). Two empty hashes
    // are equal regardless of the flag, matching CRuby.
    if lhs.len() != 0 && lhs.is_compare_by_identity() != rhs.is_compare_by_identity() {
        return Ok(Value::bool(false));
    }
    let eql_id = IdentId::EQL_;
    crate::value::exec_recursive_paired(self_val.id(), rhs_v.id(), || {
        // Walked, as in `==` above.
        let differ = lhs.walk(vm, globals, |vm, globals, _, k, lhs_value| {
            let Some(rhs_value) = rhs.get(k, vm, globals)? else {
                return Ok(true);
            };
            // `rb_eql` checks identity before dispatching, so a value that
            // is not `eql?` to itself (a NaN) still matches itself.
            if lhs_value.id() == rhs_value.id() {
                return Ok(false);
            }
            let result = vm.invoke_method_inner(
                globals,
                eql_id,
                lhs_value,
                &[rhs_value],
                None,
                None,
            )?;
            Ok(!result.as_bool())
        })?;
        Ok(Value::bool(!differ))
    }, Value::bool(true))
}

///
/// ### Hash#hash
///
/// - hash -> Integer
///
/// Returns an order-independent hash code derived from each key/value
/// pair. Self-referential hashes use a per-thread recursion guard so the
/// recursive node contributes a stable sentinel rather than recursing.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/hash.html]
#[monoruby_builtin]
fn hash(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::integer(hash_hash_value(
        vm,
        globals,
        lfp.self_val(),
    )?))
}

/// `rb_hash_hash`: what `Hash#hash` answers, and the hash value a Hash
/// files a Hash key under ([`Value::hash_value`]) while that method is
/// the builtin one.
pub(crate) fn hash_hash_value(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
) -> Result<i64> {
    // No guard of its own: `rb_hash_hash` has none, and the
    // outer-recursion collapse (CRuby's `rb_exec_recursive_outer`) is
    // around each key and value it hashes (`Value::hash_value`), so a
    // cycle at any depth collapses the outermost of those to the
    // sentinel and `h.hash == {x: h}.hash` when h[:x] = h.
    let h = self_val.as_hash();
    // Use a non-commutative pair mix so that swapping values between
    // keys yields different hashes (otherwise `{a:2,b:7}` and
    // `{a:7,b:2}` would collide). Per-pair hashes are summed (rather
    // than XOR'd) so identical values across pairs don't cancel.
    // Size is folded in to distinguish hashes of different cardinality.
    const KEY_MIX: i64 = 0x100000001b3u64 as i64;
    const VAL_MIX: i64 = 0xc6bc279692b5c323u64 as i64;
    const KEY_OFFSET: i64 = 0x9e3779b97f4a7c15u64 as i64;
    let mut acc: i64 = (h.len() as i64).wrapping_mul(0x9ddfea08eb382d69u64 as i64);
    // Walked as `rb_hash_foreach(hash, hash_i)` walks it: a key's or a
    // value's `hash` may change the receiver.
    h.walk(vm, globals, |vm, globals, _, k, v| {
        let kh = k.hash_value(vm, globals)?;
        let vh = v.hash_value(vm, globals)?;
        let kpart = kh.wrapping_add(KEY_OFFSET).wrapping_mul(KEY_MIX);
        let vpart = vh.wrapping_mul(VAL_MIX).rotate_left(13);
        acc = acc.wrapping_add(kpart ^ vpart);
        Ok(false)
    })?;
    // Fold into Fixnum range.
    Ok(acc >> 1)
}

/// Check if all key-value pairs in `sub` exist in `sup`.
fn hash_subset(
    sub: Hashmap,
    sup: Hashmap,
    vm: &mut Executor,
    globals: &mut Globals,
) -> Result<bool> {
    // One of the two may be what the operand's `to_hash` answered, which
    // nothing else references: keep both on the temp stack, or a
    // collection in a key's `hash` / `eql?` or a value's `==` frees the
    // Hash being walked.
    vm.with_temp_scope(|vm| {
        vm.temp_push(sub.as_val());
        vm.temp_push(sup.as_val());
        // Walked as `rb_hash_foreach(hash, hash_le_i)` walks it: the key's
        // `hash` / `eql?` may take the pair out of `sub`, and `sub_value`
        // is compared after.
        let differ = sub.walk(vm, globals, |vm, globals, _, k, sub_value| {
            Ok(match sup.get(k, vm, globals)? {
                Some(sup_value) => !vm.eq_values_bool(globals, sub_value, sup_value)?,
                None => true,
            })
        })?;
        Ok(!differ)
    })
}

///
/// ### Hash#<
///
/// - self < other -> bool
///
/// Returns true if self is a proper subset of other.
///
#[monoruby_builtin]
fn lt(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let lhs = lfp.self_val().as_hash();
    let rhs_val = arg0.coerce_to_hash(vm, globals)?;
    let rhs = rhs_val;
    let result = lhs.len() < rhs.len() && hash_subset(lhs, rhs, vm, globals)?;
    Ok(Value::bool(result))
}

///
/// ### Hash#<=
///
/// - self <= other -> bool
///
/// Returns true if self is a subset of other.
///
#[monoruby_builtin]
fn le(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let lhs = lfp.self_val().as_hash();
    let rhs_val = arg0.coerce_to_hash(vm, globals)?;
    let rhs = rhs_val;
    let result = lhs.len() <= rhs.len() && hash_subset(lhs, rhs, vm, globals)?;
    Ok(Value::bool(result))
}

///
/// ### Hash#>
///
/// - self > other -> bool
///
/// Returns true if self is a proper superset of other.
///
#[monoruby_builtin]
fn gt(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let lhs = lfp.self_val().as_hash();
    let rhs_val = arg0.coerce_to_hash(vm, globals)?;
    let rhs = rhs_val;
    let result = lhs.len() > rhs.len() && hash_subset(rhs, lhs, vm, globals)?;
    Ok(Value::bool(result))
}

///
/// ### Hash#>=
///
/// - self >= other -> bool
///
/// Returns true if self is a superset of other.
///
#[monoruby_builtin]
fn ge(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let lhs = lfp.self_val().as_hash();
    let rhs_val = arg0.coerce_to_hash(vm, globals)?;
    let rhs = rhs_val;
    let result = lhs.len() >= rhs.len() && hash_subset(rhs, lhs, vm, globals)?;
    Ok(Value::bool(result))
}

///
/// ### Hash#[]=
///
/// - self[key] = value
/// - store(key, value) -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/=5b=5d=3d.html]
#[monoruby_builtin]
fn index_assign(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    key: Value,
    val: Value,
) -> Result<Value> {
    // CRuby: when storing into a Hash with a fresh String key, the key
    // is dup'd and frozen so later mutation of the caller's String can't
    // corrupt the hash — only when the key is new: an existing key is
    // kept, and nothing is copied (`Hashmap::aset`). Frozen strings are
    // stored as-is. A compare_by_identity hash keys on object identity,
    // so it stores the caller's String as-is (no copy, no freeze).
    lfp.self_val()
        .as_hash_mut(&globals.store)?
        .aset(key, val, vm, globals)?;
    Ok(val)
}

///
/// ### Hash#[]
///
/// - self[key] -> object | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/=5b=5d.html]
#[monoruby_builtin]
fn index(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    hash_aref(vm, globals, lfp.self_val(), arg0)
}

/// `Hash#[]` on the Hash *hash*, as CRuby's `rb_hash_aref`: the stored
/// value, or on a miss the `default` *method* (`rb_funcall id_default`),
/// so that a Hash subclass overriding `#default` is honoured — unless
/// `default` is still the builtin (`rb_method_basic_definition_p`), whose
/// answer is read here without a dispatch.
pub(crate) fn hash_aref(
    vm: &mut Executor,
    globals: &mut Globals,
    hash: Value,
    key: Value,
) -> Result<Value> {
    if let Some(v) = Hashmap::new(hash).get(key, vm, globals)? {
        return Ok(v);
    }
    if hash_default_is_builtin(&globals.store, hash.class()) {
        builtin_default_for(vm, globals, hash, key)
    } else {
        vm.invoke_method_inner(globals, IdentId::DEFAULT, hash, &[key], None, None)
    }
}

/// The builtin `Hash#default(key)`: the default proc's answer for
/// (*hash*, *key*), or the default value.
fn builtin_default_for(
    vm: &mut Executor,
    globals: &mut Globals,
    hash: Value,
    key: Value,
) -> Result<Value> {
    let h = hash.as_hash();
    if let Some(default_proc) = h.defalut_proc() {
        vm.invoke_proc(globals, &default_proc, &[hash, key])
    } else {
        Ok(h.defalut_value().unwrap_or_default())
    }
}

/// Whether `default` on a Hash of class `class_id` (a subclass or a
/// singleton class included) is still the builtin `Hash#default` — the
/// stored default value, or the default proc — rather than a user
/// redefinition: CRuby's `rb_method_basic_definition_p(CLASS_OF(hash),
/// id_default)`, the test `rb_hash_aref` makes on a miss before it
/// reads the default itself instead of dispatching.
pub(crate) fn hash_default_is_builtin(store: &Store, class_id: ClassId) -> bool {
    match store
        .check_method_for_class(class_id, IdentId::DEFAULT)
        .and_then(|entry| entry.func_id())
    {
        Some(fid) => matches!(
            store[fid].kind,
            FuncKind::Builtin { abs_address }
                if abs_address == default as BuiltinFn as *const u8 as u64
        ),
        None => false,
    }
}

/// `Hash#default=` with the frozen check already deopt-guarded by JIT code:
/// runs the promotion / box-allocation cases the inline fast path cannot,
/// then answers the assigned value (what `Hash#default=` returns).
extern "C" fn hash_default_assign_extern(
    vm: &mut Executor,
    globals: &mut Globals,
    recv: Value,
    val: Value,
) -> Option<Value> {
    match recv.as_hash().set_defalut_value(val, vm, globals) {
        Ok(()) => Some(val),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

///
/// Inline `Hash#default=` as machine code.
///
/// The common shapes store in place: a boxed hash that already carries a
/// default box gets its discriminant/payload overwritten (replacing a
/// default proc exactly as `Hash#default=` does), and a nil assignment
/// with no default box is a no-op. First-time non-nil defaults (box
/// allocation, possibly inline→boxed promotion) go through the runtime
/// call. The in-place store bypasses the builtin's frozen check, so a
/// frozen receiver deopts to the interpreter to raise `FrozenError`.
///
fn hash_default_assign(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 1 {
        return false;
    }
    let CallSiteInfo {
        dst, args, recv, ..
    } = *callsite;
    state.load(ir, recv, GP::Rdi);
    let deopt = ir.new_deopt(state);
    ir.guard_frozen(deopt);
    state.load(ir, args, GP::Rsi);
    let using_fpr = state.get_using_fpr(ir);
    ir.fpr_save(using_fpr);
    ir.inline(move |r#gen, _, _, _| {
        r#gen.emit_hash_default_assign(hash_default_assign_extern as *const () as u64)
    });
    ir.fpr_restore(using_fpr);
    let error = ir.new_error(state);
    ir.handle_error(error);
    state.def_rax2acc(ir, dst);
    true
}

///
/// Inline `Hash#[]` as a direct call to `hashindex_pure`, skipping the Ruby method
/// frame.
///
/// Only a receiver whose class is exactly `Hash` inlines. `Hash#[]` consults
/// the `#default` *method* on a miss (CRuby's `rb_funcall(id_default)`), which
/// a subclass — or a singleton — may override; `hashindex_pure` reads the stored
/// default directly, so for those receivers the generic path must stay in
/// charge. A redefinition of `Hash#default` itself is covered by the class
/// version guard emitted ahead of the inliner.
///
/// The helper behind the call (and behind the probe's slow path) is the
/// pure one, [`hashindex_pure`]: a helper called from JIT code has no
/// frame, so it must not run Ruby (see [`inline_helper_call`]), and a
/// key's `#hash` / `#eql?` or the Hash's default proc may be Ruby code.
/// Where it declines, the JIT code deopts and the interpreter calls the
/// builtin in a frame of its own; a site that keeps declining is stamped
/// (`RecompileReason::ImpureHelper`) and takes the ordinary call from its
/// recompile on (#2156).
///
fn hash_index(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    idx_class: Option<CachedClass>,
) -> bool {
    let Some(recv_class) = recv_class else {
        // The call site could not prove the receiver's class (a multi-class
        // dispatch arm / the class-set guard); this generator needs it.
        return false;
    };
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    if callsite.pos_num != 1 {
        return false;
    }
    if !recv_class.is(HASH_CLASS) || state.pc().impure_helper() {
        return false;
    }
    let helper = hashindex_pure as *const () as u64;
    state.load(ir, callsite.args, GP::Rcx);
    state.load(ir, callsite.recv, GP::Rdx);
    // A compile-time key (`LinkMode::C`: a frozen String literal, a folded
    // String constant, an immediate literal) carries an identity promise
    // stronger than any class guard, so its digest is computed *now* — by
    // the same leaves the runtime probe would call, under the same
    // per-process seed — and baked into the probe as an immediate. The
    // key-class guard and the key-polymorphism question disappear with
    // the runtime hashing: whatever other keys this site has seen, *this*
    // compile indexes with exactly this key.
    if let Some(layout) = hash_entries_layout()
        && let Some(v) = state.concrete_value(callsite.args)
    {
        use crate::codegen::jitgen::asmir::ProbeDigest;
        let const_probe = if v.is_packed_value() && v.id() != FLOAT_ZERO {
            // Identity (`key_eq: None`) is exact for every packed key but
            // `0.0`, which a heap `-0.0` key answers for too.
            Some((ProbeDigest::Const(packed_digest_c(v.id())), None))
        } else if v.is_plain_rstring_inner().is_some() {
            Some((
                ProbeDigest::Const(string_digest_c(v.id())),
                Some(string_key_eq_c as *const () as u64),
            ))
        } else {
            None
        };
        if let Some((digest, key_eq)) = const_probe {
            let using_fpr = state.get_using_fpr(ir);
            ir.fpr_save(using_fpr);
            ir.hash_probe(layout, helper, digest, key_eq);
            ir.fpr_restore(using_fpr);
            ctx.pure_helper_exit(state, ir);
            state.def_rax2acc(ir, callsite.dst);
            return true;
        }
    }
    // The probe in line, when the key is a Symbol, `nil`, `true` or `false`
    // (an immediate's digest is its bits through the mixer —
    // `Value::packed_hash_value`; a fixnum's is too since #2204, and could
    // join them), or a String of class `String` itself (a subclass's `eql?` is
    // dispatched — see `string_key_eq`). The key's class comes from this
    // site's inline cache, so it is guarded; the receiver's shape is checked
    // inside the probe, and a shape it does not handle is answered by the
    // builtin call, not by an exit.
    //
    // The inline cache holds the *last* key class. A site the VM has seen
    // index a Hash with more than one key class (Rails' `tag_options`
    // reads its options Hash with a Symbol and then with a String) takes
    // the builtin call, which keys on nothing: the probe's guard would miss
    // on every other call. The PMC is what says so — the POLY byte alone
    // does not, since it is stamped for a receiver-class change as well,
    // and a receiver-polymorphic site's Hash arm may still be
    // key-monomorphic.
    let key_polymorphic = {
        let pmc = &callsite.pmc;
        let mut seen: Option<Option<CachedClass>> = None;
        pmc.overflow() != 0
            || pmc
                .entries()
                .iter()
                .filter(|e| e.recv.is(HASH_CLASS))
                .any(|e| match seen {
                    None => {
                        seen = Some(e.arg);
                        false
                    }
                    Some(first) => first != e.arg,
                })
    };
    let probe = idx_class.filter(|_| !key_polymorphic).and_then(|kc| {
        use crate::codegen::jitgen::asmir::ProbeDigest;
        match kc.id() {
            SYMBOL_CLASS | NIL_CLASS | TRUE_CLASS | FALSE_CLASS => Some((
                kc,
                ProbeDigest::Call(packed_digest_c as *const () as u64),
                None,
            )),
            // String keys go through the site-local last-key memo: the
            // run-time-variable-but-frozen key (an attribute name, an
            // interned column) is the shape where the full byte hash per
            // lookup actually hurts.
            STRING_CLASS => Some((
                kc,
                ProbeDigest::CallMemoized(string_digest_c as *const () as u64),
                Some(string_key_eq_c as *const () as u64),
            )),
            _ => None,
        }
    });
    if let (Some(layout), Some((kc, digest, key_eq))) = (hash_entries_layout(), probe) {
        // A key-monomorphic site's guard must not deopt forever once the
        // program does start feeding it a second key class: its miss is a
        // counter-gated recompile, after which the PMC shows the variance
        // and the site takes the builtin call above.
        let deopt = ctx.arg_miss_deopt(state, ir);
        state.guard_class(ir, callsite.args, GP::Rcx, kc, deopt);
        let using_fpr = state.get_using_fpr(ir);
        ir.fpr_save(using_fpr);
        ir.hash_probe(layout, helper, digest, key_eq);
        ir.fpr_restore(using_fpr);
        ctx.pure_helper_exit(state, ir);
        state.def_rax2acc(ir, callsite.dst);
        return true;
    }
    let using_fpr = state.get_using_fpr(ir);
    ir.fpr_save(using_fpr);
    ir.inline(move |r#gen, _, _, _| r#gen.emit_call_2args(helper));
    ir.fpr_restore(using_fpr);
    ctx.pure_helper_exit(state, ir);
    state.def_rax2acc(ir, callsite.dst);
    true
}

///
/// Inline `Hash#__get_or_key` as a direct call to `hashgetorkey_pure`,
/// skipping the Ruby method frame — the same shape (and emitter) as
/// `Hash#[]`, pure helper and deopt included.
///
fn hash_get_or_key(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let Some(recv_class) = recv_class else {
        // The call site could not prove the receiver's class (a multi-class
        // dispatch arm / the class-set guard); this generator needs it.
        return false;
    };
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 1 || state.pc().impure_helper() {
        return false;
    }
    if !recv_class.is(HASH_CLASS) {
        return false;
    }
    state.load(ir, callsite.args, GP::Rcx);
    state.load(ir, callsite.recv, GP::Rdx);
    let using_fpr = state.get_using_fpr(ir);
    ir.fpr_save(using_fpr);
    ir.inline(|r#gen, _, _, _| r#gen.emit_call_2args(hashgetorkey_pure as *const () as u64));
    ir.fpr_restore(using_fpr);
    ctx.pure_helper_exit(state, ir);
    state.def_rax2acc(ir, callsite.dst);
    true
}

///
/// A builtin with at most one argument, compiled as a direct call to a
/// runtime helper `f(vm, globals, recv, arg)` of the [`hashindex_pure`] ABI,
/// skipping the Ruby method frame (the builtin's native wrapper and its
/// frame). `may_fail` puts the error exit behind the call: the helper
/// returns 0 with the error set.
///
/// The helper must not run Ruby code. Without a frame of its own, the
/// code after the call keeps every assumption compiled before it (class
/// and constant versions, ivar types, class proofs), and a basic-operator
/// redefinition made in the middle of it cannot convert the caller (chain
/// deopt finds no return address to rewrite). A builtin that may dispatch
/// to Ruby takes a pure helper and a deopt instead (`hash_include_gen`).
///
pub(super) fn inline_helper_call(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    store: &Store,
    callid: CallSiteId,
    pos_num: usize,
    f: u64,
    may_fail: bool,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != pos_num {
        return false;
    }
    debug_assert!(pos_num <= 1);
    if pos_num == 1 {
        state.load(ir, callsite.args, GP::Rcx);
    }
    state.load(ir, callsite.recv, GP::Rdx);
    let using_fpr = state.get_using_fpr(ir);
    ir.fpr_save(using_fpr);
    ir.inline(move |r#gen, _, _, _| r#gen.emit_call_2args(f));
    ir.fpr_restore(using_fpr);
    if may_fail {
        let error = ir.new_error(state);
        ir.handle_error(error);
    }
    state.def_rax2acc(ir, callsite.dst);
    true
}

/// `Hash#include?` / `key?` / `has_key?` / `member?` as a direct call to
/// [`hashinclude_pure`].
///
/// A helper called from JIT code must not run Ruby (see
/// [`inline_helper_call`]), and a key's `#hash` / `#eql?` may be Ruby
/// code. So the helper answers only the keys it can look up without
/// dispatching and declines the rest: the JIT code deopts, and the
/// interpreter calls the builtin in a frame of its own. A site that keeps
/// declining is stamped (`RecompileReason::ImpureHelper`) and takes the
/// ordinary call from its recompile on.
fn hash_include_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 1 || state.pc().impure_helper() {
        return false;
    }
    state.load(ir, callsite.args, GP::Rcx);
    state.load(ir, callsite.recv, GP::Rdx);
    let using_fpr = state.get_using_fpr(ir);
    ir.fpr_save(using_fpr);
    ir.inline(|r#gen, _, _, _| r#gen.emit_call_2args(hashinclude_pure as *const () as u64));
    ir.fpr_restore(using_fpr);
    ctx.pure_helper_exit(state, ir);
    state.def_rax2acc(ir, callsite.dst);
    true
}

fn hash_iter_begin_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    inline_helper_call(
        state,
        ir,
        store,
        callid,
        0,
        hash_iter_begin_c as *const () as u64,
        false,
    )
}

fn hash_iter_end_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    inline_helper_call(
        state,
        ir,
        store,
        callid,
        1,
        hash_iter_end_c as *const () as u64,
        false,
    )
}

/// [`include`] for the JIT, in the [`hashindex_pure`] ABI: the answer wherever
/// finding it runs no Ruby code, and 0 — with no error set — where it
/// would. As for [`hashindex_pure`], that is a packed key, a String of
/// class `String` itself, or any key of an identity-keyed Hash: those are
/// digested and compared without dispatching `#hash` / `#eql?` (see
/// `HashRef::get`).
extern "C" fn hashinclude_pure(
    vm: &mut Executor,
    globals: &mut Globals,
    base: Value,
    key: Value,
) -> Option<Value> {
    let h = base.as_hash();
    if !(key.is_packed_value()
        || key.is_plain_rstring_inner().is_some()
        || h.is_compare_by_identity())
    {
        return None;
    }
    // `contains_key` cannot fail for such a key; should it, decline and
    // let the interpreter raise it in a frame.
    h.contains_key(key, vm, globals).ok().map(Value::bool)
}

/// [`iter_begin`] for the JIT, in the [`hashindex_pure`] ABI.
extern "C" fn hash_iter_begin_c(
    _: &mut Executor,
    _: &mut Globals,
    base: Value,
    _: Value,
) -> Option<Value> {
    Some(Value::bool(base.as_hash().iter_incr()))
}

/// [`iter_end`] for the JIT, in the [`hashindex_pure`] ABI.
extern "C" fn hash_iter_end_c(
    _: &mut Executor,
    _: &mut Globals,
    base: Value,
    recorded: Value,
) -> Option<Value> {
    base.as_hash().iter_decr(recorded.as_bool());
    Some(Value::nil())
}

///
/// Inline `Hash#[]=` as a direct call to `hashindex_assign_pure`, skipping the Ruby
/// method frame.
///
/// Unlike `Hash#[]` this needs no `Hash`-class restriction: the builtin
/// dispatches nothing a subclass could override — a subclass that overrides
/// `#[]=` itself resolves to its own method, never here.
///
fn hash_index_assign(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 2 || state.pc().impure_helper() {
        return false;
    }
    let CallSiteInfo {
        recv, args, dst, ..
    } = *callsite;
    // The pure helper, as for `Hash#[]` (`hash_index`): the store runs a
    // new key's `#hash` / `#eql?`.
    let helper = hashindex_assign_pure as *const () as u64;
    state.load(ir, args, GP::Rsi);
    state.load(ir, args + 1usize, GP::Rdx);
    state.load(ir, recv, GP::Rdi);
    let using_fpr = state.get_using_fpr(ir);
    ir.fpr_save(using_fpr);
    ir.inline(move |r#gen, _, _, _| r#gen.emit_hash_index_assign(helper));
    ir.fpr_restore(using_fpr);
    ctx.pure_helper_exit(state, ir);
    state.def_rax2acc(ir, dst);
    true
}

///
/// ### Hash#__block_splits_pair? (internal)
///
/// Whether the *caller's* block must receive a `[key, value]` pair split in
/// two rather than whole — CRuby's `rb_block_pair_yield_optimizable`, reduced
/// to the one case where the two differ in meaning: a lambda binds strictly,
/// so one that requires at least two positional arguments cannot take the
/// pair whole, while one that does not (`->(a, *b)`, a Symbol proc) must. A
/// proc auto-splats the pair across its own parameters, which makes the split
/// unobservable there — see `Hash#map` (builtins/hash.rb).
///
/// The block is read where `Kernel#block_given?` reads it, off the caller's
/// yield home, so `map` needs no `&blk` parameter. That matters beyond the
/// Proc allocation a capture costs: reading a block parameter compiles to a
/// `BlockArg` bytecode, which bars the whole method from JIT specialization
/// (`Iseq::has_block_arg`) and moves its frame to the heap — exactly what
/// writing `each` and `map` in Ruby was meant to buy back.
///
#[monoruby_builtin]
fn block_splits_pair(
    vm: &mut Executor,
    globals: &mut Globals,
    _lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let Some(caller) = vm.cfp().prev() else {
        return Ok(Value::bool(false));
    };
    let Some(bh) = caller.lfp().yield_home().block() else {
        return Ok(Value::bool(false));
    };
    let split = lambda_block_arity(vm, globals, bh)?.is_some_and(|ar| ar >= 2 || ar <= -3)
        // A block of the core that stands for a block which requires
        // two values, as the one of an outer `map` does
        // (`h.map.map(&->(k, v) { })`): it hands on what it is given, to
        // a block that refuses the pair. `find`'s stand-in requires
        // none, and takes the pair (#2836).
        || super::kernel::caller_stand_in_min_args(vm, globals).is_some_and(|min| min > 1);
    Ok(Value::bool(split))
}

/// `Proc#arity` of the block *bh* when calling it binds its parameters the
/// way a lambda's are bound (strictly), `None` for a block that binds them
/// as a block does.
///
/// The handler is not always a Proc — monoruby carries most block shapes
/// unmaterialized — so each is asked in its own terms, and none of them is
/// converted here.
pub(super) fn lambda_block_arity(
    vm: &mut Executor,
    globals: &mut Globals,
    bh: BlockHandler,
) -> Result<Option<i64>> {
    let lambda_arity = |globals: &Globals, fid: FuncId| {
        (!globals[fid].is_block_style()).then(|| globals[fid].arity() as i64)
    };
    let arity = if let Some(proc) = bh.try_proc() {
        // A materialized Proc answers as `Proc#lambda?` / `#arity` do, curry
        // and `Method#to_proc` indirections included.
        super::proc::proc_is_lambda(globals, &proc)
            .then(|| super::proc::proc_arity_value(globals, &proc))
    } else if let Some((fid, _)) = bh.try_proxy() {
        // Still a proxy: a literal block, or a lambda literal written straight
        // at the call site. It names its func, where block-style is exactly
        // the not-a-lambda flag.
        lambda_arity(globals, fid)
    } else if let Some(m) = bh.get().is_method() {
        // `&method(:m)`: `Method#to_proc` is applied lazily at the yield and
        // produces a lambda reporting the *method's* arity (`Proc#arity`).
        Some(if m.method_missing_name().is_some() {
            -1
        } else {
            globals[m.func_id()].arity() as i64
        })
    } else {
        // `&:sym` — a lambda of arity -2 — or an object whose `#to_proc`
        // must run to say. Resolve it the way the yield will; that
        // resolution already happens on every yield to such a handler.
        match vm.get_block_data(globals, bh)?.func_id() {
            Some(fid) => lambda_arity(globals, fid),
            None => None,
        }
    };
    Ok(arity)
}

/// The block of the method frame being compiled, when the JIT can name it
/// statically: `Some(Some(fid))` for a literal block (or a lambda literal)
/// written at the call site that entered the method, `Some(None)` when no
/// block was passed, `None` when only the runtime knows (an unspecialized
/// frame, or an `&blk` argument).
fn literal_block(jitctx: &JitContext) -> Option<Option<FuncId>> {
    jitctx
        .resolve_given_block()
        .map(|b| b.map(|info| info.block_fid))
}

/// Fold an inline-generated block-shape predicate to the constant *b*.
fn def_bool(state: &mut AbstractState, store: &Store, callid: CallSiteId, b: bool) {
    if let Some(dst) = store[callid].dst {
        state.def_C(dst, Immediate::bool(b));
    }
}

/// `Hash#__block_splits_pair?` at a call site whose block the JIT knows:
/// the answer depends on nothing but that block's func (the proxy arm of
/// [`block_splits_pair`]), so it is a compile-time constant and `Hash#map`'s
/// choice of loop folds away with it.
fn hash_block_splits_pair(
    state: &mut AbstractState,
    _: &mut AsmIr,
    jitctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    if !store[callid].is_simple() {
        return false;
    }
    let Some(block) = literal_block(jitctx) else {
        return false;
    };
    // A stand-in's answer is its own method's block's, which is the
    // call's to find.
    if block.is_some_and(|fid| super::kernel::stand_in_kind(store, fid).is_some()) {
        return false;
    }
    let b = block.is_some_and(|fid| {
        let info = &store[fid];
        !info.is_block_style() && {
            let ar = info.arity();
            ar >= 2 || ar <= -3
        }
    });
    def_bool(state, store, callid, b);
    true
}

///
/// ### Hash#__pair_block (internal)
///
/// How a method Hash has of its own in place of Enumerable's is to hand
/// each `[key, value]` to the *caller's* block, as one small Integer:
///
/// - `1`: the block takes a lone pair apart over its parameters itself
///   (`{ |k, v| }`, `{ |k, (a, b)| }`, a `proc` of that shape:
///   `FuncInfo::single_arg_expand`). Yielding key and value as two values
///   binds exactly what yielding the pair binds, so the walk need not build
///   a pair per entry.
/// - `2`: the block is a lambda written in Ruby, which `Hash#find` has to
///   call as `rb_yield_force_blockarg` does (`Kernel#__lambda_args`).
/// - `3`: any other block — one parameter, a lone rest, a Symbol, a
///   Method — which is given the pair.
/// - `4`: a block of the core that stands in for a C block of CRuby's
///   which `Hash#each` hands key and value as two values
///   (`kernel::yields_pair_as_values`: `h.find.find(&->(k, v) { })`).
///   `Hash#find` does the same (CRuby's `find_i_fast`); the other
///   callers give it the pair, as they give `3`.
/// - `0`: `each` is not `Hash#each` any more (a subclass's or a
///   singleton's, which may yield anything): the caller leaves the walk to
///   Enumerable's method.
///
#[monoruby_builtin]
fn pair_block(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    if !globals.store.hash_each_is_basic(lfp.self_val().class()) {
        return Ok(Value::integer(0));
    }
    let kind = (|| {
        let bh = vm.cfp().prev()?.lfp().yield_home().block()?;
        let fid = match bh.try_proxy() {
            Some((fid, _)) => fid,
            None => bh.try_proc()?.func_id(),
        };
        let info = &globals.store[fid];
        info.is_iseq()?;
        if !info.is_block_style() {
            Some(2)
        } else if info.single_arg_expand() {
            Some(1)
        } else {
            None
        }
    })();
    if kind.is_none() && super::kernel::caller_yields_pair_as_values(vm, globals) {
        return Ok(Value::integer(4));
    }
    Ok(Value::integer(kind.unwrap_or(3)))
}

///
/// ### Hash#__each_basic? (internal)
///
/// Whether `each` on this Hash is still the builtin one: what the methods
/// of builtins/hash.rb that are Enumerable's in CRuby ask before they stand
/// in for it.
#[monoruby_builtin]
fn each_basic(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(Value::bool(
        globals.store.hash_each_is_basic(lfp.self_val().class()),
    ))
}

/// `__each_basic?` in compiled code.
fn hash_each_basic(
    state: &mut AbstractState,
    _: &mut AsmIr,
    ctx: &JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    super::range::each_known(state, ctx, store, callid, recv_class, |found| {
        store.is_builtin_hash_each(found)
    })
}

/// ### Hash#__key_at (internal)
///
/// The key of the `index`-th entry in insertion order, or `nil` when out of
/// range. See `entry_at`.
#[monoruby_builtin]
fn key_at(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let idx = arg0.coerce_to_i64(globals)?;
    Ok(entry_component(lfp.self_val(), idx, true))
}

/// ### Hash#__value_at (internal)
#[monoruby_builtin]
fn value_at(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let idx = arg0.coerce_to_i64(globals)?;
    Ok(entry_component(lfp.self_val(), idx, false))
}

///
/// ### Hash#__entry_count (internal)
///
/// The raw entry-vector length, tombstones included — the exclusive bound
/// for a position-indexed walk. Equals `size` whenever no delete happened
/// during a live traversal.
///
#[monoruby_builtin]
fn entry_count(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let n = lfp.self_val().as_hash().entry_count();
    Ok(Value::integer(n as i64))
}

///
/// ### Hash#__walk_bound (internal)
///
/// - __walk_bound(bound) -> Integer
///
/// The new exclusive bound of a position-indexed walk that began with
/// `bound` entries and has reached it, asked when `__entry_count` no
/// longer equals it: a pair
/// was appended under the walk, which only `tally(hash)` does (#2271).
/// `bound` itself for a small Hash (CRuby's `ar_table`, whose walk does
/// not reach the new pair), the current count for a large or an
/// identity-keyed one (`st_table`); a RuntimeError once a small one has
/// outgrown its size. See `HashRef::walk_bound`.
///
#[monoruby_builtin]
fn walk_bound(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let bound = arg0.coerce_to_i64(globals)?.max(0) as usize;
    let n = lfp.self_val().as_hash().walk_bound(bound)?;
    Ok(Value::integer(n as i64))
}

///
/// ### Hash#__live_at (internal)
///
/// `true` iff the `index`-th entry position exists and is not a tombstone
/// (an entry deleted while a traversal was live). See `__entry_count`.
///
#[monoruby_builtin]
fn live_at(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let idx = arg0.coerce_to_i64(globals)?;
    let live = idx >= 0 && lfp.self_val().as_hash().live_at(idx as usize);
    Ok(Value::bool(live))
}

///
/// ### Hash#to_a
///
/// - to_a -> [[key, value], ...]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/to_a.html]
#[monoruby_builtin]
fn to_a(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let hash = lfp.self_val().as_hash();
    Ok(Value::array_from_iter(
        hash.iter().map(|(k, v)| Value::array2(k, v)),
    ))
}

///
/// ### Hash#__iter_begin (internal)
///
/// Take an iteration reference, so that adding a new key while `each` is
/// running raises the way CRuby does. Returns whether the reference was
/// actually recorded — the inline representation saturates its two depth
/// bits — and that answer must be handed back to `__iter_end`.
///
#[monoruby_builtin]
fn new_hash_with_capacity(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let n = arg0.coerce_to_int_i64(vm, globals)?.max(0) as usize;
    Ok(Value::hash_with_capacity(n))
}

///
/// ### Hash#__take_table (internal)
///
/// - __take_table(hash) -> bool
///
/// Move *hash*'s table into the receiver, leaving *hash* empty; the
/// receiver keeps its default. `false` (nothing moved) while either is
/// being iterated.
#[monoruby_builtin]
fn take_table(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let mut h = lfp.self_val().as_hash_mut(&globals.store)?;
    let Some(src) = arg0.try_hash_ty() else {
        return Err(MonorubyErr::no_implicit_conversion(
            &globals.store,
            arg0,
            HASH_CLASS,
        ));
    };
    Ok(Value::bool(h.take_table(src, vm, globals)?))
}

///
/// ### Hash#__get_or_key (internal)
///
/// `self.key?(k) ? self[k] : k` in a single probe — the mapping step of
/// `Hash#transform_keys(map)`, CRuby's `rb_hash_lookup2(map, k, k)`.
/// Falling back to the key itself needs no sentinel, and — unlike
/// `Hash#[]` — the receiver's default value/proc is never consulted.
///
#[monoruby_builtin]
fn get_or_key(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    k: Value,
) -> Result<Value> {
    Ok(lfp.self_val().as_hash().get(k, vm, globals)?.unwrap_or(k))
}

///
/// ### Hash#__dup_table (internal)
///
/// The table copy behind `Hash#transform_values` and `Hash#select`.
/// The entries and compare_by_identity mode are duplicated, but — matching CRuby's
/// `hash_dup_with_compare_by_id` — the default value/proc is not, and the
/// copy is a plain `Hash` regardless of the receiver's class. Callers
/// operate on the copy by position, so no key is ever re-hashed.
///
#[monoruby_builtin]
fn dup_table(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    table_copy(vm, globals, lfp.self_val())
}

/// `hash_dup_with_compare_by_id`: a plain Hash with the pairs and the
/// comparison mode of *val*, and no default.
fn table_copy(vm: &mut Executor, globals: &mut Globals, val: Value) -> Result<Value> {
    let mut inner = val.as_hashmap_inner().clone_inner();
    // clone_inner copies the default (`Hash#dup` semantics); drop it.
    inner
        .as_mut()
        .set_defalut_value(Value::nil(), vm, globals)?;
    Ok(Value::hash_from_inner(inner))
}

#[monoruby_builtin]
fn copy_table(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    src: Value,
) -> Result<Value> {
    if src.try_hash_ty().is_none() {
        return Err(MonorubyErr::typeerr("expected a Hash"));
    }
    table_copy(vm, globals, src)
}

#[monoruby_builtin]
fn retain_table(
    _: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    value: Value,
    flags: Value,
) -> Result<Value> {
    let mut h = value
        .try_hash_ty()
        .ok_or_else(|| MonorubyErr::typeerr("expected a Hash"))?;
    let keep = flags
        .try_array_ty()
        .ok_or_else(|| MonorubyErr::typeerr("expected an Array"))?;
    value.ensure_not_frozen(&globals.store)?;
    h.check_iter()?;
    h.retain_positions(&keep);
    Ok(value)
}

///
/// ### Hash#__set_value_at (internal)
///
/// Overwrite the value of the `index`-th entry in place — the positional
/// store behind `Hash#transform_values(!)`. The key set is untouched, so
/// no digest or probe runs; out-of-range and tombstoned positions are
/// ignored (a delete during the walk tombstones in place). Returns the
/// stored value.
///
#[monoruby_builtin]
fn set_value_at(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    v: Value,
) -> Result<Value> {
    let idx = arg0.coerce_to_i64(globals)?;
    if idx >= 0 {
        lfp.self_val().as_hash().set_value_at(idx as usize, v);
    }
    Ok(v)
}

#[monoruby_builtin]
fn iter_begin(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(lfp.self_val().as_hash().iter_incr()))
}

///
/// ### Hash#__walk_head (internal)
///
/// The first position a positional walk needs to look at.
///
#[monoruby_builtin]
fn walk_head(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(Value::integer(lfp.self_val().as_hash().walk_head() as i64))
}

///
/// ### Hash#__iter_end (internal)
///
/// Release the reference taken by `__iter_begin`, whose result must be
/// passed back here. Called from an `ensure`, so a block that raises or
/// breaks still balances the count.
///
#[monoruby_builtin]
fn iter_end(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    lfp.self_val().as_hash().iter_decr(arg0.as_bool());
    Ok(Value::nil())
}

/// Shared by the builtin and the inlined C-ABI helper: a negative or
/// out-of-range index is `nil` rather than an error, so a Ruby `while` loop
/// can bound itself with `size` and never pay an error edge.
fn entry_component(recv: Value, idx: i64, want_key: bool) -> Value {
    if idx < 0 {
        return Value::nil();
    }
    match recv.as_hash().entry_at(idx as usize) {
        Some((k, v)) => {
            if want_key {
                k
            } else {
                v
            }
        }
        None => Value::nil(),
    }
}

///
/// Shared shape of the three zero-argument accessor inliners.
///
/// A block is rejected for all three: `compare_by_identity?` raises on one,
/// and for the other two a block is so unusual that keeping the generic path
/// is not worth a separate rule. `Hash#default` also takes an optional key —
/// that form invokes the default proc, so only the zero-argument call inlines.
///
fn hash_accessor_callsite(store: &Store, callid: CallSiteId) -> Option<&CallSiteInfo> {
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 0 || callsite.block_fid.is_some() {
        return None;
    }
    Some(callsite)
}

///
/// Inline `Hash#compare_by_identity?` as machine code.
///
fn hash_compare_by_identity(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let Some(callsite) = hash_accessor_callsite(store, callid) else {
        return false;
    };
    let (recv, dst) = (callsite.recv, callsite.dst);
    state.load(ir, recv, GP::Rdi);
    ir.hash_compare_by_identity(GP::Rax, GP::Rdi);
    state.def_rax2acc(ir, dst);
    true
}

///
/// Inline `Hash#default` (the zero-argument form) as machine code.
///
fn hash_default_value(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    hash_default_inline(state, ir, store, callid, false)
}

///
/// Inline `Hash#default_proc` as machine code.
///
fn hash_default_proc(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    hash_default_inline(state, ir, store, callid, true)
}

fn hash_default_inline(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    store: &Store,
    callid: CallSiteId,
    want_proc: bool,
) -> bool {
    let Some(callsite) = hash_accessor_callsite(store, callid) else {
        return false;
    };
    let (recv, dst) = (callsite.recv, callsite.dst);
    state.load(ir, recv, GP::Rdi);
    ir.hash_default(GP::Rax, GP::Rdi, want_proc);
    state.def_rax2acc(ir, dst);
    true
}

///
/// Inline `Hash#size` as machine code.
///
fn hash_size(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    // Without a recognised entry layout the boxed length is unreachable from
    // generated code, so the generic path stays in charge.
    let Some(layout) = hash_entries_layout() else {
        return false;
    };
    let dst = callsite.dst;
    state.load(ir, callsite.recv, GP::Rdi);
    ir.hash_len_fixnum(GP::Rax, GP::Rdi, layout, true);
    state.def_reg2acc_fixnum(ir, GP::Rax, dst);
    true
}

///
/// Inline `Hash#empty?` as machine code: `Hash#size` compared with 0.
///
fn hash_empty(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    let Some(layout) = hash_entries_layout() else {
        return false;
    };
    let dst = callsite.dst;
    state.load(ir, callsite.recv, GP::Rdi);
    ir.hash_len_fixnum(GP::Rax, GP::Rdi, layout, true);
    ir.fixnum_zero_to_bool(GP::Rax);
    state.def_rax2acc(ir, dst);
    true
}

///
/// Inline `Hash#__entry_count` as machine code: the raw entry-vector length,
/// tombstones included — the exclusive bound for a position-indexed walk.
/// Identical to `Hash#size` except that the tombstone count is not
/// subtracted.
///
fn hash_entry_count(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() {
        return false;
    }
    let Some(layout) = hash_entries_layout() else {
        return false;
    };
    let dst = callsite.dst;
    state.load(ir, callsite.recv, GP::Rdi);
    ir.hash_len_fixnum(GP::Rax, GP::Rdi, layout, false);
    state.def_reg2acc_fixnum(ir, GP::Rax, dst);
    true
}

///
/// Inline `Hash#__live_at` as machine code: Ruby `true` iff the position is
/// in range and the entry is not a tombstone. Total by construction, like
/// `__key_at` — no call, no error edge.
///
fn hash_live_at(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    idx_class: Option<CachedClass>,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 1 || idx_class != Some(CachedClass::INTEGER) {
        return false;
    }
    let Some(layout) = hash_entries_layout() else {
        return false;
    };
    state.load_fixnum(ir, callsite.args, GP::Rcx);
    state.load(ir, callsite.recv, GP::Rdx);
    ir.hash_live_at(layout);
    state.def_rax2acc(ir, callsite.dst);
    true
}

///
/// Inline `Hash#__key_at` / `#__value_at` as machine code: the receiver's
/// representation is decoded, bounds-checked and indexed in line. No call, no
/// error edge — a negative or out-of-range index answers `nil` exactly as the
/// builtin does, which is what lets the Ruby-level `while` loops these exist
/// for bound themselves with `size` alone.
///
fn hash_entry_at_inline(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    store: &Store,
    callid: CallSiteId,
    idx_class: Option<CachedClass>,
    want_key: bool,
) -> bool {
    let callsite = &store[callid];
    if !callsite.is_simple() || callsite.pos_num != 1 || idx_class != Some(CachedClass::INTEGER) {
        return false;
    }
    let Some(layout) = hash_entries_layout() else {
        return false;
    };
    // `load_fixnum` guards the tag, so a Bignum index deopts rather than being
    // untagged into a nonsense position.
    state.load_fixnum(ir, callsite.args, GP::Rcx);
    state.load(ir, callsite.recv, GP::Rdx);
    ir.hash_entry_at(want_key, layout);
    state.def_rax2acc(ir, callsite.dst);
    true
}

fn hash_key_at(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    idx_class: Option<CachedClass>,
) -> bool {
    hash_entry_at_inline(state, ir, store, callid, idx_class, true)
}

fn hash_value_at(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    idx_class: Option<CachedClass>,
) -> bool {
    hash_entry_at_inline(state, ir, store, callid, idx_class, false)
}

///
/// `Hash#[]` for the JIT: the answer wherever finding it runs no Ruby
/// code, and 0 — with no error set — where it would.
///
/// The lookup itself runs none for a packed key, a String of class
/// `String` itself, or any key of an identity-keyed Hash: those are
/// digested and compared without dispatching `#hash` / `#eql?` (see
/// `HashRef::get`). A miss runs none unless the Hash has a default proc
/// (the `#default` *method* is not consulted: the inliner admits only
/// receivers of class `Hash` itself, whose `#default` is the builtin
/// under the class-version guard). Everything else declines, and the JIT
/// code deopts so that the interpreter performs the lookup in a frame.
///
extern "C" fn hashindex_pure(
    vm: &mut Executor,
    globals: &mut Globals,
    base: Value,
    key: Value,
) -> Option<Value> {
    let h = base.as_hash();
    if !(key.is_packed_value()
        || key.is_plain_rstring_inner().is_some()
        || h.is_compare_by_identity())
    {
        return None;
    }
    // `get` cannot fail for such a key; should it, decline and let the
    // interpreter raise it in a frame.
    match h.get(key, vm, globals) {
        Ok(Some(v)) => Some(v),
        Ok(None) if h.defalut_proc().is_none() => {
            Some(h.defalut_value().unwrap_or_default())
        }
        _ => None,
    }
}

/// `Hash#__get_or_key` for the JIT: same ABI as [`hashindex_pure`], so
/// the inliner reuses `emit_call_2args` with this address. One probe, the
/// key itself on a miss, the default never consulted; the keys
/// [`hashindex_pure`] declines are declined here too.
extern "C" fn hashgetorkey_pure(
    vm: &mut Executor,
    globals: &mut Globals,
    base: Value,
    key: Value,
) -> Option<Value> {
    let h = base.as_hash();
    if !(key.is_packed_value()
        || key.is_plain_rstring_inner().is_some()
        || h.is_compare_by_identity())
    {
        return None;
    }
    h.get(key, vm, globals).ok().map(|v| v.unwrap_or(key))
}

///
/// `Hash#[]=` for the JIT, for the shapes its inline fast path leaves
/// alone (insertion, which may promote the representation, and the boxed
/// map): the store wherever it runs no Ruby code, and 0 — with no error
/// set and the Hash untouched — where it would run some or would raise.
/// Mirrors the `index_assign` builtin, including the fresh-String-key
/// dup/freeze, and answers the assigned value.
///
/// The probe runs none for the keys [`hashindex_pure`] admits (and
/// neither does promoting an inline Hash, whose stored keys are all of
/// that kind). The raising cases — a frozen receiver, a new key during
/// an iteration — are declined rather than raised, since both are
/// detected before anything is stored: the interpreter then performs
/// the store again in a frame, and raises from there.
///
extern "C" fn hashindex_assign_pure(
    vm: &mut Executor,
    globals: &mut Globals,
    base: Value,
    key: Value,
    val: Value,
) -> Option<Value> {
    if !(key.is_packed_value()
        || key.is_plain_rstring_inner().is_some()
        || base.as_hash().is_compare_by_identity())
    {
        return None;
    }
    let mut h = base.as_hash_mut(&globals.store).ok()?;
    h.aset(key, val, vm, globals).ok()?;
    Some(val)
}

///
/// ### Hash#clear
///
/// - clear -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/clear.html]
#[monoruby_builtin]
fn clear(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let mut h = lfp.self_val().as_hash_mut(&globals.store)?;
    if h.iter_active() {
        // A walk of this Hash is under way (`Hashmap::walk`, or `each`):
        // delete the pairs where they stand, as CRuby's `rb_hash_clear`
        // does then (`rb_hash_foreach(hash, clear_i, 0)`), which leaves
        // their positions to the walk as tombstones instead of dropping
        // the table under it.
        h.clear_during_iteration(vm, globals)?;
    } else {
        h.clear()?;
    }
    Ok(lfp.self_val())
}

///
/// ### Hash#replace
///
/// - replace(other) -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/replace.html]
#[monoruby_builtin]
fn replace(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let mut self_ = lfp.self_val().as_hash_mut(&globals.store)?;
    if arg0.id() == lfp.self_val().id() {
        return Ok(lfp.self_val());
    }
    // The table is swapped whole, which a walk of it could not survive
    // (unlike `clear`, which empties it in place then).
    if self_.iter_active() {
        return Err(MonorubyErr::runtimeerr(
            "can't replace hash during iteration",
        ));
    }
    let arg = arg0.coerce_to_hash(vm, globals)?;
    self_.replace_inner(arg.inner().clone_inner());

    Ok(lfp.self_val())
}

///
/// ### Hash#rehash
///
/// - rehash -> self
///
/// The pairs are entered again into a table of their own, which replaces
/// the receiver's once every key has been hashed — so a `#hash` that
/// raises leaves the receiver as it was, as in CRuby.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/rehash.html]
#[monoruby_builtin]
fn rehash(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let hash = self_val.as_hash();
    if hash.iter_active() {
        return Err(MonorubyErr::runtimeerr("rehash during iteration"));
    }
    self_val.ensure_not_frozen(&globals.store)?;
    // A copy for its default, default proc and comparison mode.
    let mut inner = hash.inner().clone_inner();
    inner.as_mut().clear()?;
    let tmp = Value::hash_from_inner(inner);
    vm.with_temp_scope(|vm| {
        vm.temp_push(tmp);
        hash.walk(vm, globals, |vm, globals, _, k, v| {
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
/// ### Hash#keys
///
/// - keys -> [object]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/keys.html]
#[monoruby_builtin]
fn keys(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let keys = lfp.self_val().as_hash().keys();
    Ok(Value::array_from_vec(keys))
}

///
/// ### Hash#values
///
/// - values -> [object]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/values.html]
#[monoruby_builtin]
fn values(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let keys = lfp.self_val().as_hash().values();
    Ok(Value::array_from_vec(keys))
}

///
/// ### Hash#dup
///
/// - dup -> Hash
///
/// `Kernel#dup` with a fast path for the plain Hash, which is most of
/// them: one with no instance variables whose class has the default copy
/// hooks. Any other is `kernel::dup_generic`'s.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/clone.html]
#[monoruby_builtin]
fn dup(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    match plain_copy_class(globals, self_val, self_val.rvalue().class()) {
        Some(class_id) => Ok(plain_copy(globals, self_val, class_id)),
        None => kernel::dup_generic(vm, globals, self_val),
    }
}

///
/// ### Hash#clone
///
/// - clone(freeze: nil) -> Hash
///
/// `Kernel#clone` with the same fast path as [`dup`]: no `freeze:`, a
/// plain Hash, and a class that is the real one (a singleton class is
/// copied for the clone, and the class standing in for one after an
/// `extend` is kept). Any other is `kernel::clone_generic`'s.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Object/i/clone.html]
#[monoruby_builtin]
fn clone(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[kw(freeze)] freeze: Option<Value>,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let class_id = self_val.rvalue().class();
    // A singleton class, or the class an `extend` gave the receiver,
    // goes with a clone: Kernel's business.
    if freeze.is_none() && plain_copy_class(globals, self_val, class_id) == Some(class_id) {
        let mut copy = plain_copy(globals, self_val, class_id);
        if self_val.is_frozen() {
            copy.set_frozen();
        }
        return Ok(copy);
    }
    kernel::clone_generic(vm, globals, self_val, freeze)
}

/// The real class of the Hash *val* when a copy of it is its pairs and
/// nothing else: it has no instance variables, and `initialize_copy`,
/// `initialize_dup` and `initialize_clone` of its class are the default
/// ones, which do nothing to a copy of the same class.
fn plain_copy_class(globals: &Globals, val: Value, class_id: ClassId) -> Option<ClassId> {
    if val.rvalue().has_var_table() {
        return None;
    }
    let class_id = match class_id {
        HASH_CLASS => HASH_CLASS,
        _ => val.real_class(&globals.store).id(),
    };
    globals
        .store
        .uses_default_copy_hooks(class_id, Globals::class_version())
        .then_some(class_id)
}

/// An unfrozen Hash of *class_id* with the pairs, the default, the
/// `compare_by_identity` state and the finalizers of *val*.
fn plain_copy(globals: &mut Globals, val: Value, class_id: ClassId) -> Value {
    let inner = val.as_hashmap_inner().clone_inner();
    let mut copy = Value::hash_from_inner(inner);
    if class_id != HASH_CLASS {
        copy.change_class_fresh(class_id);
    }
    globals.finalizers.copy(val, copy);
    copy
}

///
/// ### Hash#delete
///
/// - delete(key) -> object | nil
/// - delete(key) {|key| ... } -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/delete.html]
#[monoruby_builtin]
fn delete(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    key: Value,
) -> Result<Value> {
    let mut h = lfp.self_val().as_hash_mut(&globals.store)?;
    let removed_value = h.remove(key, vm, globals)?;
    if removed_value.is_none()
        && let Some(bh) = lfp.block()
    {
        return vm.invoke_block_once(globals, bh, &[key]);
    }

    Ok(removed_value.unwrap_or_default())
}

///
///
/// ### Hash#each
///
/// - each {|key, value| ... } -> self
/// - each_pair {|key, value| ... } -> self
/// - each -> Enumerator
/// - each_pair -> Enumerator
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/each.html]
#[monoruby_builtin]
fn each(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let bh = match lfp.block() {
        None => {
            let id = IdentId::EACH;
            return hash_to_sized_enum(vm, globals, id, lfp.self_val(), pc);
        }
        Some(block) => block,
    };
    let hash = lfp.self_val().as_hash();
    let data = vm.get_block_data(globals, bh)?;
    let _iter_guard = hash.iter_guard();
    // Snapshot the stored (key, value) pairs before yielding so the traversal
    // tolerates deletion during iteration (CRuby allows `h.each { h.delete(k) }`
    // / `h.shift`). Yielding the snapshotted pairs directly — rather than
    // re-looking-up each key — is essential: a key's `#hash` may legitimately
    // differ from its stored slot (e.g. `Hash#rehash`, mutable keys), and a
    // re-lookup would then miss it. Adding a *new* key still raises via the
    // iteration guard on `insert`.
    let pairs: Vec<(Value, Value)> = hash.iter().collect();
    for (k, v) in pairs {
        vm.invoke_block(globals, &data, &[Value::array2(k, v)])?;
    }
    Ok(lfp.self_val())
}

///
/// ### Hash#select!
///
/// select! -> Enumerator
/// select! {|key, value| ... } -> self | nil
/// filter! -> Enumerator
/// filter! {|key, value| ... } -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/select=21.html]
#[monoruby_builtin]
fn select_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let bh = match lfp.block() {
        None => {
            let id = IdentId::get_id("select!");
            return hash_to_sized_enum(vm, globals, id, lfp.self_val(), pc);
        }
        Some(block) => block,
    };
    let changed = hash_delete_where(vm, globals, lfp.self_val(), bh, false)?;
    Ok(if changed {
        lfp.self_val()
    } else {
        Value::nil()
    })
}

/// `delete_if` / `keep_if` / `reject!` / `select!`: delete, as they are
/// reached, the pairs for which the block answers `delete_when`. Whether
/// the Hash shrank, by these deletions or by the block's own.
///
/// As `rb_hash_foreach(hash, delete_if_i / keep_if_i, hash)`: the walk is
/// `Hashmap::walk`, and each deletion is made when its pair is reached
/// (the block sees the Hash without the pairs deleted so far, and a
/// `break` or an exception keeps them deleted), by position, after the
/// `rb_hash_modify` check the block may have made fail by freezing the
/// receiver.
#[inline(always)]
fn hash_delete_where(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    bh: BlockHandler,
    delete_when: bool,
) -> Result<bool> {
    self_val.ensure_not_frozen(&globals.store)?;
    let data = vm.get_block_data(globals, bh)?;
    let hash = self_val.as_hash();
    let size = hash.len();
    hash.walk(vm, globals, |vm, globals, i, k, v| {
        if vm.invoke_block(globals, &data, &[k, v])?.as_bool() == delete_when {
            self_val.ensure_not_frozen(&globals.store)?;
            self_val.as_hash().delete_at(i, vm, globals)?;
        }
        Ok(false)
    })?;
    Ok(hash.len() != size)
}

///
/// ### Hash#empty?
///
/// - empty? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/empty=3f.html]
#[monoruby_builtin]
fn empty_(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    lfp.expect_no_block()?;
    let self_ = lfp.self_val();
    let b = self_.as_hashmap_inner().is_empty();
    Ok(Value::bool(b))
}

///
/// ### Hash#has_key?
///
/// - has_key?(key) -> bool
/// - include?(key) -> bool
/// - key?(key) -> bool
/// - member?(key) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/has_key=3f.html]
#[monoruby_builtin]
fn include(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let b = lfp
        .self_val()
        .as_hash()
        .contains_key(arg0, vm, globals)?;
    Ok(Value::bool(b))
}

///
/// ### Hash#inspect
///
/// - to_s -> String
/// - inspect -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/inspect.html]
#[monoruby_builtin]
fn inspect(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    inspect_hash(vm, globals, lfp.self_val())
}

/// `rb_hash_inspect`.
///
/// Called for the receiver of `Hash#inspect` and, through
/// `encoding::rb_inspect_deep`, for every Hash nested in it (or in an
/// Array) whose `inspect` is this one ([`Walker`]): a level of nesting
/// is one frame of this function. The Hash is the caller's to keep
/// alive.
pub(crate) fn inspect_hash(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
) -> Result<Value> {
    use crate::builtins::encoding::{InspectBuf, inspect_resenc, rb_inspect_deep};
    if self_val.as_hash().len() == 0 {
        return Ok(Value::string_from_inner(RStringInner::from_encoding(
            b"{}",
            Encoding::UsAscii,
        )));
    }
    if !crate::value::enter_inspect(self_val.id()) {
        return Ok(Value::string_from_inner(RStringInner::from_encoding(
            b"{...}",
            Encoding::UsAscii,
        )));
    }
    // CRuby's `inspect_hash` / `inspect_i`: keys and values through
    // `rb_inspect`, a Symbol key as its name, the result taking the
    // first key's encoding and then that of any non-ASCII piece (#1841).
    let resenc = inspect_resenc(globals);
    let escape = globals.store.inspect_escape();
    let mut buf = InspectBuf::new("{");
    let mut first = true;
    // Walked as `rb_hash_foreach(hash, inspect_i)` walks it: a key's or
    // a value's `inspect` may change the receiver.
    let hash = self_val.as_hash();
    let res = hash.walk(vm, globals, |vm, globals, _, k, v| {
        if let Some(sym) = k.try_symbol() {
            append_symbol_key(&mut buf, globals, sym, first, escape)?;
        } else {
            let ks = rb_inspect_deep(vm, globals, k, resenc)?;
            buf.append_piece(&globals.store, ks, first, ", ")?;
            buf.cat(" => ");
        }
        first = false;
        let vs = rb_inspect_deep(vm, globals, v, resenc)?;
        buf.append_deep(&globals.store, vs)?;
        Ok(false)
    });
    crate::value::leave_inspect(self_val.id());
    res?;
    buf.cat("}");
    Ok(buf.into_value())
}

/// The Symbol key *sym* of a Hash being inspected, as `inspect_i`
/// writes it: `name: `, after `, ` unless it is the first.
#[inline(never)]
fn append_symbol_key(
    buf: &mut crate::builtins::encoding::InspectBuf,
    globals: &Globals,
    sym: IdentId,
    first: bool,
    escape: bool,
) -> Result<()> {
    // `rb_sym2str(key)` gives the encoding; the label is the bare name,
    // or `"name"` when it needs quoting (stricter than `Symbol#inspect`:
    // operators, `=`-setters, `@` / `$` names are quoted).
    if first {
        buf.copy_encoding(&crate::builtins::symbol::symbol_string_inner(sym));
    } else {
        buf.cat(", ");
    }
    if let Some(label) = crate::value::symbol_hash_label_in_resenc(sym, &globals.store) {
        buf.append(&globals.store, &label)?;
    } else {
        let label = crate::value::symbol_hash_label(sym, escape);
        let label = if escape {
            crate::value::escape_nonascii_to_u(&label)
        } else {
            label
        };
        buf.append_str(&globals.store, &label)?;
    }
    buf.cat(": ");
    Ok(())
}

///
/// ### Hash#reject
///
/// - reject {|key, value| ... } -> Hash
/// - reject -> Enumerator
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/reject.html]
#[monoruby_builtin]
fn reject(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let bh = match lfp.block() {
        None => {
            let id = IdentId::get_id("reject");
            return hash_to_sized_enum(vm, globals, id, lfp.self_val(), pc);
        }
        Some(block) => block,
    };
    // `reject` returns a fresh Hash (NOT the receiver's class, NOT carrying
    // singleton methods, default value, or default_proc).
    let mut inner = HashmapInner::default();
    if lfp.self_val().as_hash().is_compare_by_identity() {
        inner.compare_by_identity(vm, globals)?;
    }
    // Walk a rooted copy of the pairs into a bare `HashmapInner`.
    vm.with_temp_scope(|vm| {
        let p = vm.get_block_data(globals, bh)?;
        let base = vm.temp_len();
        let n = vm.temp_push_pairs(lfp.self_val().as_hash());
        for i in 0..n {
            let (k, v) = vm.temp_pair(base, i);
            if !vm.invoke_block(globals, &p, &[k, v])?.as_bool() {
                inner.insert(k, v, vm, globals)?;
            }
        }
        Ok(Value::hash_from_inner(inner))
    })
}

///
/// ### Hash#delete_if
///
/// - delete_if -> Enumerator
/// - delete_if {|key, value| ... } -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/delete_if.html]
#[monoruby_builtin]
fn delete_if(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let bh = match lfp.block() {
        None => {
            let id = IdentId::get_id("delete_if");
            return hash_to_sized_enum(vm, globals, id, lfp.self_val(), pc);
        }
        Some(block) => block,
    };
    hash_delete_where(vm, globals, lfp.self_val(), bh, true)?;
    Ok(lfp.self_val())
}

///
/// ### Hash#reject!
///
/// - reject! -> Enumerator
/// - reject! {|key, value| ... } -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/reject=21.html]
#[monoruby_builtin]
fn reject_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let bh = match lfp.block() {
        None => {
            let id = IdentId::get_id("reject!");
            return hash_to_sized_enum(vm, globals, id, lfp.self_val(), pc);
        }
        Some(block) => block,
    };
    let changed = hash_delete_where(vm, globals, lfp.self_val(), bh, true)?;
    Ok(if changed {
        lfp.self_val()
    } else {
        Value::nil()
    })
}

///
/// ### Enumerable#sort
///
/// - sort -> [object]
/// - sort {|a, b| ... } -> [object]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Array/i/sort.html]
#[monoruby_builtin]
fn sort(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let hash = lfp.self_val().as_hash();
    // Keys that are all Fixnums, or all Strings, order the pairs by
    // themselves: two distinct keys of those classes never compare equal,
    // so the values are never consulted, and the keys sort without running
    // any Ruby.
    if lfp.block().is_none() {
        let mut keys = hash.keys();
        if matches!(
            executor::op::homogeneous_ord(globals, &keys),
            Some(executor::op::HomogeneousOrd::Fixnum | executor::op::HomogeneousOrd::String)
        ) {
            vm.sort(globals, &mut keys)?;
            let pairs = keys
                .into_iter()
                .map(|k| {
                    // The keys are of a class whose `hash` / `eql?` is
                    // answered natively, so the lookup runs no Ruby.
                    let v = hash.get(k, vm, globals)?.unwrap_or_default();
                    Ok(Value::array2(k, v))
                })
                .collect::<Result<Vec<_>>>()?;
            return Ok(Value::array_from_vec(pairs));
        }
    }
    // Otherwise this is CRuby's `Enumerable#sort`, `to_a.sort`: the pairs
    // themselves are compared — with `Array#<=>`, which goes on to the
    // values when two keys compare equal (`{1 => "b", 1.0 => "a"}`), or
    // with the block — and a failed comparison names the pairs
    // ("comparison of Array with Array failed").
    let pairs: Vec<Value> = hash.iter().map(|(k, v)| Value::array2(k, v)).collect();
    let pairs = Array::new_from_vec(pairs);
    vm.with_temp_scope(|vm| {
        vm.temp_push(pairs.into());
        super::array::sort_inner(vm, globals, lfp.block(), pairs)
    })
}

///
/// ### Hash#assoc
///
/// - assoc(key) -> [key, value] | nil
///
/// [https://docs.ruby-lang.org/ja/3.2/method/Hash/i/assoc.html]
#[monoruby_builtin]
fn assoc(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    key: Value,
) -> Result<Value> {
    let hash = lfp.self_val().as_hash();
    if hash.len() == 0 {
        return Ok(Value::nil());
    }
    // `rb_hash_assoc`: a Hash whose table is an st one — more pairs than
    // an ar table holds — and not an identity table looks the key up
    // first: one `#hash` on the argument, and the pairs filed under it
    // compared with the argument's `==`. Found that way, the pair is
    // `[argument, stored value]`, as `rb_assoc_new(key, value)` makes it.
    // Only a miss scans (#2206).
    if hash.len() > AR_TABLE_MAX_SIZE && !hash.is_compare_by_identity() {
        if let Some(value) = hash.assoc_value(key, vm, globals)? {
            return Ok(Value::array2(key, value));
        }
    }
    // Walked (`Hashmap::walk`): a key's `==` may change the receiver.
    let mut found = Value::nil();
    hash.walk(vm, globals, |vm, globals, _, k, v| {
        // `rb_equal(argument, stored key)` (`assoc_i`): the argument is
        // the receiver of the `==`, and a key that *is* the argument is
        // found without a call.
        let hit = vm.rb_equal(globals, key, k)?;
        if hit {
            found = Value::array2(k, v);
        }
        Ok(hit)
    })?;
    Ok(found)
}

///
/// ### Hash#rassoc
///
/// - rassoc(value) -> [key, value] | nil
///
/// [https://docs.ruby-lang.org/ja/3.2/method/Hash/i/rassoc.html]
#[monoruby_builtin]
fn rassoc(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    value: Value,
) -> Result<Value> {
    let hash = lfp.self_val().as_hash();
    // Walked (`Hashmap::walk`): a value's `==` may change the receiver.
    let mut found = Value::nil();
    hash.walk(vm, globals, |vm, globals, _, k, v| {
        // `rb_equal(argument, stored value)` (`rassoc_i`).
        let hit = vm.rb_equal(globals, value, v)?;
        if hit {
            found = Value::array2(k, v);
        }
        Ok(hit)
    })?;
    Ok(found)
}

///
/// ### Hash#invert
///
/// - invert -> Hash
///
/// [https://docs.ruby-lang.org/ja/3.2/method/Hash/i/invert.html]
#[monoruby_builtin]
fn invert(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    lfp.expect_no_block()?;
    let hash = lfp.self_val().as_hash();
    // Built the way `runtime::gen_hash_inner` builds a Hash literal: in a
    // bare `HashmapInner`, sized for the receiver up front as CRuby's
    // `rb_hash_new_with_size` sizes it, for as long as no Ruby code can
    // run. The map lives on the Rust stack, which the collector does not
    // scan, and it alone holds the frozen copy of an unfrozen String value
    // turned key; that is sound because `aset_native_key` stores a packed
    // key or a String of class String without a call, so nothing here
    // reaches a safepoint. The first value whose `#hash` / `#eql?` may
    // dispatch is declined, and from it on the result is built rooted
    // (`invert_rooted`). Building every result rooted cost ~45% on a
    // 1000-pair Hash (#2173): a call through `Hashmap::aset` and two
    // root-slot stores per pair.
    let mut map = HashmapInner::with_capacity(hash.len());
    for (stored, (k, v)) in hash.iter().enumerate() {
        if !map.aset_native_key(v, k, vm, globals)? {
            return invert_rooted(vm, globals, hash, map, stored);
        }
    }
    Ok(Value::hash_from_inner(map))
}

/// The rest of [`invert`], from the first pair whose new key may run Ruby
/// code: `map`, holding the `stored` pairs before it, becomes the result
/// Hash right away and stays on the temp stack while the others go in, so
/// that a collection inside a key's `#hash` / `#eql?` finds every pair
/// stored so far — the frozen copies of String keys included, which
/// nothing else holds.
///
/// From here the receiver is walked as `rb_hash_foreach(hash,
/// rb_hash_invert_i)` walks it (`Hashmap::walk`, which also keeps the
/// pair being stored rooted): the new key's `hash` / `eql?` may take
/// pairs out of the receiver (#2155). Nothing has run since the native
/// part read the first `stored` pairs, so the walk starts behind them.
#[inline(never)]
fn invert_rooted(
    vm: &mut Executor,
    globals: &mut Globals,
    hash: Hashmap,
    map: HashmapInner,
    stored: usize,
) -> Result<Value> {
    // Where the pair after the `stored` live ones stands: a position
    // counts the tombstones before it too.
    let start = if hash.entry_count() == hash.len() {
        stored
    } else {
        let mut live = 0;
        let mut pos = 0;
        while live < stored {
            live += hash.live_at(pos) as usize;
            pos += 1;
        }
        pos
    };
    vm.with_temp_scope(|vm| {
        let res = Value::hash_from_inner(map);
        vm.temp_push(res);
        let mut map = res.as_hash();
        hash.walk_from(start, vm, globals, |vm, globals, _, k, v| {
            map.aset(v, k, vm, globals)?;
            Ok(false)
        })?;
        Ok(res)
    })
}

///
/// ### Kernel#__tally_up (monoruby intrinsic)
///
/// - __tally_up(hash, key) -> Integer
///
/// One step of `Enumerable#tally` (CRuby's `tally_up`, an `st_update`):
/// count *key* once more in *hash*. The key object is stored as it is — a String
/// is not copied and frozen, which is `rb_hash_aset`'s doing — the
/// Hash's default is not consulted, and a count that is not an Integer
/// is a TypeError.
///
#[monoruby_builtin]
pub(super) fn tally_up(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // `FIXNUM_MAX`: a count that has reached it fails `tally_up`'s
    // `Check_Type(tally, T_BIGNUM)`, as it does in CRuby.
    const FIXNUM_MAX: i64 = (1 << 62) - 1;
    let key = lfp.arg(1);
    let mut h = lfp.arg(0).as_hash_mut(&globals.store)?;
    // One probe, so that the key's `#hash` is sent once (#2265).
    let count = h.update(
        key,
        |v, globals| {
            Ok(match v {
                None => Value::integer(1),
                Some(v) => match v.unpack() {
                    RV::Fixnum(i) if i < FIXNUM_MAX => Value::integer(i + 1),
                    RV::BigInt(b) => Value::bigint(b + 1),
                    _ => {
                        return Err(MonorubyErr::wrong_argument_type(
                            &globals.store,
                            v,
                            "Integer",
                        ));
                    }
                },
            })
        },
        vm,
        globals,
    )?;
    Ok(count)
}

///
/// ### Hash#merge
///
/// - merge(*others) -> Hash
/// - merge(*others) {|key, self_val, other_val| ... } -> Hash
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/merge.html]
#[monoruby_builtin]
fn merge(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let h = lfp.self_val().dup().as_hash();
    // The dup is a fresh Hash referenced only by this Rust local; root it
    // across `#to_hash`, the block calls, and the Ruby `hash`/`eql?`
    // dispatches inside get/insert (contrast `merge!`, where `h` is the
    // frame-rooted receiver).
    vm.with_temp_scope(|vm| {
        vm.temp_push(h.into());
        let data = match lfp.block() {
            Some(block) => Some(vm.get_block_data(globals, block)?),
            None => None,
        };
        for arg in rest.iter() {
            let other_val = arg.coerce_to_hash(vm, globals)?;
            // What a non-Hash operand's `to_hash` answered is referenced
            // from nowhere else: root it while it is walked.
            vm.temp_push(other_val.as_val());
            update_pairs(h, other_val, data.as_ref(), vm, globals)?;
        }
        Ok(h.into())
    })
}

///
/// ### Hash#merge!
///
/// - merge!(*others) -> self
/// - merge!(*others) {|key, self_val, other_val| ... } -> self
/// - update(*others) -> self
/// - update(*others) {|key, self_val, other_val| ... } -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/merge=21.html]
#[monoruby_builtin]
fn merge_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let h = lfp.self_val().as_hash_mut(&globals.store)?;
    // What a non-Hash operand's `to_hash` answers is referenced from
    // nowhere else: it goes on the temp stack, or a collection in the
    // block or in a key's `hash` / `eql?` frees it.
    vm.with_temp_scope(|vm| {
        let data = match lfp.block() {
            Some(block) => Some(vm.get_block_data(globals, block)?),
            None => None,
        };
        for arg in rest.iter() {
            let other = arg.coerce_to_hash(vm, globals)?;
            vm.temp_push(other.as_val());
            update_pairs(h, other, data.as_ref(), vm, globals)?;
        }
        Ok(lfp.self_val())
    })
}

///
/// `{.., **other, ..}` in a Hash literal: merge one `**` operand into the
/// literal's Hash (CRuby's `core#hash_merge_kwd`). Not `merge!`: a
/// redefined `Hash#merge!` is not called, and one operand needs no
/// argument Array. A `nil` operand never gets here (the bytecode skips it).
///
#[monoruby_builtin]
fn merge_kwd(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let h = lfp.self_val().as_hash_mut(&globals.store)?;
    vm.with_temp_scope(|vm| {
        let other = arg0.coerce_to_hash(vm, globals)?;
        vm.temp_push(other.as_val());
        aset_pairs(h, other, vm, globals)?;
        Ok(lfp.self_val())
    })
}

/// `rb_hash_update` for one operand: store the pairs of `other` into
/// `dst`, a key both have going in with what `block` answers for it (the
/// key, `dst`'s value, `other`'s value). Both must be rooted.
///
/// `other` is walked as `rb_hash_foreach(other, rb_hash_update_i /
/// rb_hash_update_block_i, hash)` walks it (`Hashmap::walk`): the block
/// and the keys' `hash` / `eql?` may delete from it or clear it, and a
/// new key in it raises.
fn update_pairs(
    mut dst: Hashmap,
    other: Hashmap,
    block: Option<&ProcData>,
    vm: &mut Executor,
    globals: &mut Globals,
) -> Result<()> {
    let Some(data) = block else {
        return aset_pairs(dst, other, vm, globals);
    };
    other.walk(vm, globals, |vm, globals, _, k, other_v| {
        let Some(self_v) = dst.get(k, vm, globals)? else {
            dst.aset(k, other_v, vm, globals)?;
            return Ok(false);
        };
        let v = vm.invoke_block(globals, data, &[k, self_v, other_v])?;
        // The block's answer is referenced from nowhere else until `aset`
        // (which runs the key's `hash` / `eql?`) has stored it.
        vm.with_temp_scope(|vm| {
            vm.temp_push(v);
            dst.aset(k, v, vm, globals)
        })?;
        Ok(false)
    })?;
    Ok(())
}

///
/// ### Hash#compare_by_identity
///
/// - compare_by_identity -> self
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/compare_by_identity.html]
#[monoruby_builtin]
fn compare_by_identity(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    lfp.expect_no_block()?;
    let mut hash = lfp.self_val().as_hash();
    if hash.is_compare_by_identity() {
        return Ok(lfp.self_val());
    }
    lfp.self_val().ensure_not_frozen(&globals.store)?;
    if hash.iter_active() {
        return Err(MonorubyErr::runtimeerr(
            "compare_by_identity during iteration",
        ));
    }
    hash.compare_by_identity(vm, globals)?;
    Ok(lfp.self_val())
}

/// ### Hash#compare_by_identity?
#[monoruby_builtin]
fn compare_by_identity_(
    _vm: &mut Executor,
    _globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    lfp.expect_no_block()?;
    Ok(Value::bool(
        lfp.self_val().as_hash().is_compare_by_identity(),
    ))
}

/// ### Hash#values_at
#[monoruby_builtin]
fn values_at(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] keys: Array,
) -> Result<Value> {
    let hash = lfp.self_val().as_hash();
    // The values accumulate in a rooted Array: one the default proc made
    // without storing it is referenced from nowhere else, and the next
    // key's default proc may run a collection.
    vm.with_temp_scope(|vm| {
        let res = Value::array_with_capacity(keys.len());
        vm.temp_push(res);
        let mut res = res.as_array();
        for k in keys.iter() {
            let v = hash.index(vm, globals, *k)?;
            res.push(v);
        }
        Ok(res.as_val())
    })
}

///
/// ### Hash#__plain_hash (internal)
///
/// `Hash#to_h` without a block on an instance of a subclass: its pairs, its
/// default (value or proc) and its comparison mode in a plain Hash. Nothing
/// is asked of the receiver, whose class may define `each` or `default` for
/// itself.
#[monoruby_builtin]
fn plain_hash(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::hash_from_inner(
        lfp.self_val().as_hashmap_inner().clone_inner(),
    ))
}

///
/// ### Hash#__modify_check (internal)
///
/// `rb_hash_modify_check`. The methods in builtins/hash.rb test
/// `__frozen?` themselves and come here only to raise.
#[monoruby_builtin]
fn modify_check(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    lfp.self_val().ensure_not_frozen(&globals.store)?;
    Ok(Value::nil())
}

///
/// ### Hash#slice
///
/// - slice(*keys) -> Hash
///
/// A plain Hash with the comparison mode of the receiver.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/slice.html]
#[monoruby_builtin]
fn slice(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] keys: &[Value],
) -> Result<Value> {
    let hash = lfp.self_val().as_hash();
    let mut inner = HashmapInner::default();
    if hash.is_compare_by_identity() {
        inner.compare_by_identity(vm, globals)?;
    }
    let result = Value::hash_from_inner(inner);
    vm.with_temp_scope(|vm| {
        // A key's `#hash` / `#eql?` may run between one pair and the next.
        vm.temp_push(result);
        for k in keys {
            if let Some(v) = hash.get(*k, vm, globals)? {
                result.as_hash().aset(*k, v, vm, globals)?;
            }
        }
        Ok(result)
    })
}

///
/// ### Hash#except
///
/// - except(*keys) -> Hash
///
/// CRuby starts from `hash_dup_with_compare_by_id`, not from `dup`: the
/// result is a plain Hash without a default, whatever the receiver is.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/except.html]
#[monoruby_builtin]
fn except(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] keys: &[Value],
) -> Result<Value> {
    let result = table_copy(vm, globals, lfp.self_val())?;
    vm.with_temp_scope(|vm| {
        vm.temp_push(result);
        for k in keys {
            result.as_hash().remove(*k, vm, globals)?;
        }
        Ok(result)
    })
}

///
/// ### Hash#fetch_values
///
/// - fetch_values(*keys) -> Array
/// - fetch_values(*keys) {|key| ... } -> Array
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/fetch_values.html]
#[monoruby_builtin]
fn fetch_values(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] keys: &[Value],
) -> Result<Value> {
    let self_val = lfp.self_val();
    vm.with_temp_scope(|vm| {
        let res = Value::array_with_capacity(keys.len());
        vm.temp_push(res);
        for k in keys {
            let v = match self_val.as_hash().get(*k, vm, globals)? {
                Some(v) => v,
                None => match lfp.block() {
                    Some(bh) => vm.invoke_block_once(globals, bh, &[*k])?,
                    None => return Err(key_not_found(globals, self_val, *k)),
                },
            };
            res.as_array().push(v);
        }
        Ok(res)
    })
}

///
/// ### Hash#compact
///
/// - compact -> Hash
///
/// `rb_hash_dup` without the pairs whose value is nil: an instance of the
/// receiver's class with its default and its instance variables, for which
/// no copy hook (`initialize_copy`) runs.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/compact.html]
#[monoruby_builtin]
fn compact(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let mut copy = self_val.dup();
    let real = self_val.real_class(&globals.store).id();
    if copy.class() != real {
        copy.change_class_fresh(real);
        globals.store.relayout_ivars(copy, self_val.class());
    }
    delete_nil_values(vm, globals, copy.as_hash())?;
    Ok(copy)
}

///
/// ### Hash#compact!
///
/// - compact! -> self | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/compact.html]
#[monoruby_builtin]
fn compact_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    self_val.ensure_not_frozen(&globals.store)?;
    let hash = self_val.as_hash();
    let size = hash.len();
    delete_nil_values(vm, globals, hash)?;
    Ok(if hash.len() == size {
        Value::nil()
    } else {
        self_val
    })
}

/// Delete the pairs of *hash* whose value is nil. No Ruby code runs: a
/// pair is deleted by its position, not looked up by its key.
fn delete_nil_values(vm: &mut Executor, globals: &mut Globals, mut hash: Hashmap) -> Result<()> {
    if hash.delete_nil_values_inline() || !hash.iter().any(|(_, v)| v.is_nil()) {
        return Ok(());
    }
    hash.walk(vm, globals, |vm, globals, i, _, v| {
        if v.is_nil() {
            let mut hash = hash;
            hash.delete_at(i, vm, globals)?;
        }
        Ok(false)
    })?;
    Ok(())
}

// ENV object

/// Bumped every time monoruby writes to the process environment.
/// `Time`'s local-zone lookup watches it so it can skip re-reading `TZ`
/// (a `getenv` scan plus `tzset`, which re-opens the zone file) on every
/// conversion while nothing has changed.
static ENV_GENERATION: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(0);

/// Record a `setenv` / `unsetenv`.
fn env_did_change() {
    ENV_GENERATION.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
}

/// The current environment generation, for a cache that wants to know
/// whether a variable it read is still current.
pub(crate) fn env_generation() -> u64 {
    ENV_GENERATION.load(std::sync::atomic::Ordering::Relaxed)
}

/// `env_str_new` (`rb_external_str_new_with_enc`): an environment string
/// carries the *locale* encoding — also when its bytes are not valid in
/// it — except under a US-ASCII (or binary) locale, where one with a
/// non-ASCII byte is ASCII-8BIT (a UTF-8 value under the `C` locale is
/// the common case).
fn env_string_bytes(bytes: &[u8]) -> Value {
    let enc = super::encoding::locale_encoding();
    if env_is_binary(enc, bytes) {
        Value::bytes(bytes.to_vec())
    } else {
        Value::string_from_inner(RStringInner::from_encoding(bytes, enc))
    }
}

/// Whether [`env_string_bytes`] hands `bytes` out as ASCII-8BIT under
/// the locale encoding `enc`.
fn env_is_binary(enc: crate::value::Encoding, bytes: &[u8]) -> bool {
    use crate::value::Encoding;
    enc == Encoding::Ascii8 || (enc == Encoding::UsAscii && !bytes.is_ascii())
}

/// [`env_string_bytes`] for bytes already copied into a string of the
/// locale encoding.
fn env_string_from_inner(inner: RStringInner) -> Value {
    if env_is_binary(inner.encoding(), inner.as_bytes()) {
        Value::bytes(inner.as_bytes().to_vec())
    } else {
        Value::string_from_inner(inner)
    }
}

/// The bytes of a String `env_name` / `env_value` / `env_str` answered.
fn env_bytes(s: &Value) -> &[u8] {
    s.is_rstring_inner()
        .expect("an ENV name or value is a String")
        .as_bytes()
}

/// `StringValue`: `v` itself when it is a String, else what its `to_str`
/// answers (`TypeError` when it has none).
fn env_str(vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<Value> {
    if v.is_rstring().is_some() {
        Ok(v)
    } else {
        Ok(v.coerce_to_rstring(vm, globals)?.into())
    }
}

/// CRuby's `get_env_cstr`: what makes a String unusable as the `what`
/// ("name" or "value") of an environment variable. The bytes go to
/// libc as they are, so the encoding has to be one where a NUL byte is
/// a NUL character, and there must be none.
fn env_check(s: Value, what: &str) -> Result<()> {
    let inner = s
        .is_rstring_inner()
        .expect("an ENV name or value is a String");
    let enc = inner.encoding();
    if !enc.is_ascii_compatible() {
        return Err(MonorubyErr::argumenterr(format!(
            "bad environment variable {what}: ASCII incompatible encoding: {}",
            enc.name()
        )));
    }
    if inner.as_bytes().contains(&0) {
        return Err(MonorubyErr::argumenterr(format!(
            "bad environment variable {what}: contains null byte"
        )));
    }
    Ok(())
}

/// CRuby's `env_name`: `v` as the String naming a variable. The caller
/// keeps it rooted if it goes on to run Ruby code.
fn env_name(vm: &mut Executor, globals: &mut Globals, v: Value) -> Result<Value> {
    let s = env_str(vm, globals, v)?;
    env_check(s, "name")?;
    Ok(s)
}

/// `getenv`: the variable `name` as the process environment has it
/// *now*, as the fresh frozen String `env_name_new` hands out —
/// transcoded to `Encoding.default_internal` when one is set.
///
/// ENV is not a cache: native code (a C extension, a library it calls)
/// changes the environment with `setenv(3)` / `unsetenv(3)` behind
/// monoruby's back, and CRuby's ENV asks libc on every access (#2109).
fn env_getenv(globals: &mut Globals, name: &[u8]) -> Option<Value> {
    let enc = super::encoding::locale_encoding();
    // Only the copy is made under the environment lock.
    let inner = crate::environ::get(name, |value| RStringInner::from_encoding(value, enc))?;
    Some(env_fresh_string(globals, env_string_from_inner(inner)))
}

/// `Errno::EINVAL` for a name `setenv(3)` / `unsetenv(3)` (`func`)
/// refuses: an empty one, or one with a `=` in it.
fn env_invalid_name(store: &Store, func: &str, name: &[u8]) -> MonorubyErr {
    let err = std::io::Error::from_raw_os_error(libc::EINVAL);
    MonorubyErr::from_io_err(
        store,
        &err,
        format!(
            "Invalid argument - {func}({})",
            String::from_utf8_lossy(name)
        ),
    )
}

/// CRuby's `env_aset`: set the variable `key` to `val`, or delete it
/// when `val` is nil. Answers the value stored, as a String.
///
/// Both arguments are converted first, then the name is checked, then
/// the value, and only then does `setenv` itself refuse an empty name
/// or one with a `=`.
fn env_aset(vm: &mut Executor, globals: &mut Globals, key: Value, val: Value) -> Result<Value> {
    if val.is_nil() {
        env_delete_name(vm, globals, key)?;
        return Ok(Value::nil());
    }
    vm.with_temp_scope(|vm| {
        // Either conversion may run Ruby code.
        let name = env_str(vm, globals, key)?;
        vm.temp_push(name);
        let value = env_str(vm, globals, val)?;
        vm.temp_push(value);
        env_check(name, "name")?;
        env_check(value, "value")?;
        let (name, bytes) = (env_bytes(&name), env_bytes(&value));
        if !crate::environ::is_settable_name(name) {
            return Err(env_invalid_name(&globals.store, "setenv", name));
        }
        crate::environ::set(name, bytes);
        env_did_change();
        Ok(value)
    })
}

/// CRuby's `env_delete`: unset the variable `key` names and answer the
/// value it had, `None` when it was not set.
///
/// Like CRuby, this asks `getenv(3)` and calls `unsetenv(3)` only when
/// it found something — and `getenv` can find a variable for a name
/// `unsetenv` rejects: Darwin's compares only up to a `=` (`"HOME=r"`
/// finds HOME), glibc's finds `"HOME=r"` in the entry `HOME=r=x`. Then
/// `unsetenv` fails, and CRuby raises its `EINVAL`.
fn env_delete_name(vm: &mut Executor, globals: &mut Globals, key: Value) -> Result<Option<Value>> {
    let name = env_name(vm, globals, key)?;
    let name = env_bytes(&name);
    let removed = env_getenv(globals, name);
    if removed.is_some() {
        if !crate::environ::is_settable_name(name) {
            return Err(env_invalid_name(&globals.store, "unsetenv", name));
        }
        crate::environ::unset(name);
        env_did_change();
    }
    Ok(removed)
}

/// [`env_delete_name`] for a name read out of the environment itself.
fn env_delete_bytes(name: &[u8]) {
    crate::environ::unset(name);
    env_did_change();
}

/// An Enumerator over ENV for a method called without its block, sized
/// by the number of variables there are now (`rb_env_size`).
fn env_to_sized_enum(
    vm: &mut Executor,
    globals: &Globals,
    method: &str,
    self_val: Value,
    pc: BytecodePtr,
) -> Result<Value> {
    let method = super::kernel::invoked_name(vm, globals, self_val, IdentId::get_id(method));
    let size = Value::integer(crate::environ::count() as i64);
    vm.generate_enumerator_with_size(method, self_val, vec![], pc, Some(size))
}

/// `ENV.size` / `ENV.length`: the number of variables in the process
/// environment now.
#[monoruby_builtin]
fn env_size(_: &mut Executor, _: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::integer(crate::environ::count() as i64))
}

/// `ENV.empty?`
#[monoruby_builtin]
fn env_empty(_: &mut Executor, _: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::bool(crate::environ::is_empty()))
}

/// A String just built from the process environment, as ENV hands it
/// out: frozen (so a caller can never take it for the live variable),
/// and transcoded to `Encoding.default_internal` when one is set, as
/// `env_enc_str_new` does.
fn env_fresh_string(globals: &mut Globals, v: Value) -> Value {
    let target = env_internal_encoding(globals);
    env_fresh_string_in(globals, v, target)
}

/// The encoding ENV's strings are handed out in when it is not the
/// locale's: `Encoding.default_internal`, if one is set.
fn env_internal_encoding(globals: &mut Globals) -> Option<crate::value::Encoding> {
    let int = super::io::enc_default_internal_obj(globals)?;
    super::io::enc_obj_to_enum(globals, int)
}

/// [`env_fresh_string`] with [`env_internal_encoding`] already looked
/// up, for the readers that hand out every variable at once.
fn env_fresh_string_in(
    globals: &Globals,
    v: Value,
    target: Option<crate::value::Encoding>,
) -> Value {
    let mut out = v;
    if let Some(target) = target
        && let Some(inner) = v.is_rstring_inner()
        && target != inner.encoding()
    {
        // `rb_str_conv_enc`: a string that does not convert is handed
        // out unchanged, in its locale encoding, rather than raising.
        if let Ok(bytes) = crate::value::transcode::transcode_for_env(
            &globals.store,
            inner.as_bytes(),
            inner.encoding(),
            target,
        ) {
            out = Value::string_from_inner(RStringInner::from_encoding_scanned(&bytes, target));
        }
    }
    out.set_frozen();
    out
}

/// The whole environment, for the readers that hand out every variable:
/// the bytes copied out of `environ` in one go, turned into Strings one
/// variable at a time as the reader gets to it. ENV keeps no state of
/// its own: this copy, and `getenv` for what changed since it was taken
/// (`live_value`), are all a reader consults.
struct EnvReader {
    live: crate::environ::Snapshot,
    target: Option<crate::value::Encoding>,
    /// [`env_generation`] when the snapshot was taken.
    generation: u64,
}

impl EnvReader {
    fn new(globals: &mut Globals) -> Self {
        Self {
            generation: env_generation(),
            live: crate::environ::Snapshot::take(),
            target: env_internal_encoding(globals),
        }
    }

    fn len(&self) -> usize {
        self.live.len()
    }

    /// The bytes of the `i`th variable's name.
    fn name_bytes(&self, i: usize) -> &[u8] {
        self.live.get(i).0
    }

    /// The `i`th variable's name as ENV hands it out.
    fn name(&self, globals: &Globals, i: usize) -> Value {
        env_fresh_string_in(globals, env_string_bytes(self.live.get(i).0), self.target)
    }

    /// The `i`th variable's value as ENV hands it out.
    fn value(&self, globals: &Globals, i: usize) -> Value {
        env_fresh_string_in(globals, env_string_bytes(self.live.get(i).1), self.target)
    }

    /// The `i`th variable's value as the environment has it *now* —
    /// `None` when it has been unset since the snapshot. The readers
    /// CRuby writes as "the names, then `getenv` of each" (`select`,
    /// `delete_if` and their kin) see what the block did meanwhile.
    ///
    /// `getenv` is a scan of `environ`, so one per variable makes the
    /// walk quadratic; it is only made once ENV has been written to
    /// since the snapshot. (What native code changed during the walk
    /// without going through ENV is therefore not seen until the next
    /// call — the snapshot `each` works on has the same limit.)
    fn live_value(&self, globals: &Globals, i: usize) -> Option<Value> {
        if env_generation() == self.generation {
            return Some(self.value(globals, i));
        }
        let enc = super::encoding::locale_encoding();
        let inner = crate::environ::get(self.live.get(i).0, |value| {
            RStringInner::from_encoding(value, enc)
        })?;
        Some(env_fresh_string_in(
            globals,
            env_string_from_inner(inner),
            self.target,
        ))
    }
}

/// Every variable as a fresh `Hash` of fresh frozen Strings
/// (`env_to_hash`), built straight from the environment.
fn env_snapshot_hash(vm: &mut Executor, globals: &mut Globals) -> Result<Value> {
    let env = EnvReader::new(globals);
    vm.with_temp_scope(|vm| {
        vm.temp_push(Value::hash_with_capacity(env.len()));
        let idx = vm.temp_len() - 1;
        for i in 0..env.len() {
            let (k, v) = (env.name(globals, i), env.value(globals, i));
            vm.temp_at(idx).as_hash().insert(k, v, vm, globals)?;
        }
        Ok(vm.temp_at(idx))
    })
}

/// ###ENV.[]
/// - self[key] -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/=5b=5d.html]
#[monoruby_builtin]
fn env_index(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let name = env_name(vm, globals, arg0)?;
    Ok(env_getenv(globals, env_bytes(&name)).unwrap_or_default())
}

///
/// ### ENV.fetch
///
/// - fetch(key) -> String
/// - fetch(key, default) -> String
/// - fetch(key) {|key| ... } -> String
///
/// The key is a name like any other given to ENV (`env_name`: `to_str`,
/// then an ArgumentError for a NUL or an ASCII-incompatible encoding).
/// The block and the `KeyError` get the name as the String it was
/// converted to.
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/fetch.html]
#[monoruby_builtin]
fn env_fetch(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    if lfp.block().is_some() && arg1.is_some() {
        // CRuby's rb_warn: caller-location prefix, straight to $stderr
        // (not the overridable Kernel#warn) — and before the name is
        // looked at.
        vm.ruby_warn_caller(globals, "warning: block supersedes default value argument")?;
    }
    let name = env_name(vm, globals, arg0)?;
    if let Some(v) = env_getenv(globals, env_bytes(&name)) {
        return Ok(v);
    }
    if let Some(bh) = lfp.block() {
        // A converted name is a fresh String only this local holds.
        return vm.with_temp_scope(|vm| {
            vm.temp_push(name);
            vm.invoke_block_once(globals, bh, &[name])
        });
    }
    if let Some(default) = arg1 {
        return Ok(default);
    }
    let inner = name.as_rstring_inner();
    Err(
        MonorubyErr::keyerr_with(String::new(), lfp.self_val(), name).showing(
            &globals.store,
            "key not found: \"",
            inner.as_bytes(),
            inner.encoding(),
            "\"",
        ),
    )
}

///
/// ### ENV.to_hash
///
/// - to_hash -> Hash
///
/// A fresh `Hash` of the environment as it is now; changing it does not
/// change the environment.
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/to_hash.html]
#[monoruby_builtin]
fn env_to_hash(vm: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    env_snapshot_hash(vm, globals)
}

///
/// ### ENV.to_h
///
/// - to_h -> Hash
/// - to_h {|name, value| block } -> Hash
///
/// Like [`env_to_hash`]; with a block, each pair is replaced by the
/// 2-element Array the block answers for it, as `Hash#to_h` does —
/// otherwise an `ArgumentError` (wrong size) or `TypeError` is raised.
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/to_h.html]
#[monoruby_builtin]
fn env_to_h(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let Some(bh) = lfp.block() else {
        return env_snapshot_hash(vm, globals);
    };
    let data = vm.get_block_data(globals, bh)?;
    let env = EnvReader::new(globals);
    // Accumulate into a rooted Ruby Hash (not a bare Rust RubyMap): the
    // entries come from the block's fresh return Arrays and must
    // survive the following block calls.
    vm.with_temp_scope(|vm| {
        vm.temp_push(Value::hash(RubyMap::default()));
        let map_idx = vm.temp_len() - 1;
        for i in 0..env.len() {
            let (k, v) = (env.name(globals, i), env.value(globals, i));
            let result = vm.invoke_block(globals, &data, &[k, v])?;
            // CRuby coerces the block's return value to an Array *only* via
            // `#to_ary` (never `#to_a`); anything else raises
            // `TypeError("wrong element type <Class> (expected array)")`.
            let Some(arr) = result.check_array_type(vm, globals)? else {
                return Err(MonorubyErr::typeerr(format!(
                    "wrong element type {} (expected array)",
                    result.builtin_class_name(&globals.store),
                ))
                .quoting(&globals.store, result));
            };
            if arr.len() != 2 {
                return Err(MonorubyErr::argumenterr(format!(
                    "element has wrong array length (expected 2, was {})",
                    arr.len(),
                )));
            }
            // `insert` runs the key's `#hash` / `#eql?`, and nothing a
            // collection looks at holds the pair: the Array the block
            // answered is referenced from nowhere, and Ruby code there can
            // take the key and the value out of it anyway. Root the two.
            let (k, v) = (arr[0], arr[1]);
            vm.temp_push(k);
            vm.temp_push(v);
            vm.temp_at(map_idx).as_hash().insert(k, v, vm, globals)?;
            vm.temp_clear(map_idx + 1);
        }
        Ok(vm.temp_at(map_idx))
    })
}

///
/// ### ENV.[]=
/// ### ENV.store
///
/// - self[name] = value -> value
/// - store(name, value) -> value
///
/// Sets the environment variable named *name* to *value* with
/// `setenv(3)`, so that native code and child processes see it. If
/// *value* is `nil`, the variable is deleted. Raises `TypeError` when
/// *name* or *value* is not a String and does not respond to `#to_str`,
/// `ArgumentError` when either holds a NUL or is in an
/// ASCII-incompatible encoding, and `Errno::EINVAL` when *name* is
/// empty or contains `'='` — in that order (see [`env_aset`]). With a
/// `nil` *value* such a name is deleted as [`env_delete`] deletes it:
/// nothing happens unless `getenv(3)` finds a variable for it, and then
/// `unsetenv(3)`'s `Errno::EINVAL` is raised.
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/=5b=5d=3d.html]
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/store.html]
#[monoruby_builtin]
fn env_index_assign(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Value,
) -> Result<Value> {
    env_aset(vm, globals, arg0, arg1)
}

///
/// ### ENV.delete
///
/// - delete(name) -> String | nil
/// - delete(name) {|name| block } -> object
///
/// Removes the environment variable named *name* (`unsetenv(3)`).
/// Returns the previous value, or the block's return value (if a
/// block is given and the variable was not set), or `nil`. Raises
/// `Errno::EINVAL` when `getenv(3)` finds a variable for a name
/// `unsetenv` rejects (see [`env_delete_name`]).
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/delete.html]
#[monoruby_builtin]
fn env_delete(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    key: Value,
) -> Result<Value> {
    match env_delete_name(vm, globals, key)? {
        Some(removed) => Ok(removed),
        // The block is given the name as the caller wrote it.
        None => match lfp.block() {
            Some(bh) => vm.invoke_block_once(globals, bh, &[key]),
            None => Ok(Value::nil()),
        },
    }
}

///
/// ### ENV.to_s
///
/// - to_s -> "ENV"
///
/// Returns the literal String `"ENV"`, in US-ASCII as CRuby's
/// `rb_usascii_str_new2("ENV")` (#2525).
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/to_s.html]
#[monoruby_builtin]
fn env_to_s(_: &mut Executor, _: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::string_from_inner(
        RStringInner::from_encoding_scanned(b"ENV", Encoding::UsAscii),
    ))
}

///
/// ### ENV.rehash
///
/// - rehash -> nil
///
/// Provided for compatibility with `Hash#rehash`. monoruby keeps ENV
/// in libc's `environ`, so there is no Ruby-side bucket to rebuild;
/// always returns `nil`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/rehash.html]
#[monoruby_builtin]
fn env_rehash(_: &mut Executor, _: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::nil())
}

///
/// ### ENV.assoc
///
/// - assoc(name) -> [name, value] | nil
///
/// Returns `[name, value]` if the variable is set, otherwise `nil`. The
/// pair holds the name it was *given* (as a String), next to a fresh
/// copy of the value.
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/assoc.html]
#[monoruby_builtin]
fn env_assoc(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let name = env_name(vm, globals, arg0)?;
    Ok(match env_getenv(globals, env_bytes(&name)) {
        Some(v) => Value::array2(name, v),
        None => Value::nil(),
    })
}

///
/// ### ENV.rassoc
///
/// - rassoc(value) -> [name, value] | nil
///
/// Returns `[name, value]` for the first variable whose value is byte
/// for byte *value*'s, or `nil` if none is — also when *value* does not
/// respond to `#to_str` (no `TypeError` is raised, per spec). A value no
/// variable can have (one with a NUL in it) simply matches nothing.
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/rassoc.html]
#[monoruby_builtin]
fn env_rassoc(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let Some(value) = arg0.check_string_type(vm, globals)? else {
        return Ok(Value::nil());
    };
    // `env_rassoc` is the odd one out: it builds the name with a plain
    // `rb_str_new` (so ASCII-8BIT, never transcoded) and pairs it with
    // the *searched-for* value, not a fresh copy.
    Ok(match crate::environ::name_of_value(env_bytes(&value)) {
        Some(name) => Value::array2(Value::bytes(name), value),
        None => Value::nil(),
    })
}

///
/// ### ENV.key
///
/// - key(value) -> String | nil
///
/// Coerces *value* with `#to_str` (raising `TypeError` if not
/// coercible) and returns the name of the first variable whose value
/// is byte for byte the same, or `nil` if none is.
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/key.html]
#[monoruby_builtin]
fn env_key(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let value = env_str(vm, globals, arg0)?;
    Ok(match crate::environ::name_of_value(env_bytes(&value)) {
        Some(name) => env_fresh_string(globals, env_string_bytes(&name)),
        None => Value::nil(),
    })
}

///
/// ### ENV.has_key?
/// ### ENV.include?
/// ### ENV.key?
/// ### ENV.member?
///
/// - has_key?(name) -> bool
/// - include?(name) -> bool
/// - key?(name) -> bool
/// - member?(name) -> bool
///
/// Returns whether the named variable is set.
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/has_key=3f.html]
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/include=3f.html]
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/key=3f.html]
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/member=3f.html]
#[monoruby_builtin]
fn env_has_key(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let name = env_name(vm, globals, arg0)?;
    Ok(Value::bool(crate::environ::is_set(env_bytes(&name))))
}

///
/// ### ENV.has_value?
/// ### ENV.value?
///
/// - has_value?(value) -> bool | nil
/// - value?(value) -> bool | nil
///
/// Returns whether some variable's value is byte for byte *value*'s.
/// If *value* does not respond to `#to_str`, returns `nil` (no
/// `TypeError` is raised, per spec).
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/has_value=3f.html]
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/value=3f.html]
#[monoruby_builtin]
fn env_has_value(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let Some(value) = arg0.check_string_type(vm, globals)? else {
        return Ok(Value::nil());
    };
    Ok(Value::bool(
        crate::environ::name_of_value(env_bytes(&value)).is_some(),
    ))
}

/// Unset every variable for which the block's answer is `remove_when`
/// (`delete_if` / `reject!` / `keep_if` / `select!`). As in CRuby, the
/// names are taken once and each one's value is read when its turn
/// comes, so a variable the block removed meanwhile is passed over.
///
/// Returns the number of variables removed.
fn env_remove_where(
    vm: &mut Executor,
    globals: &mut Globals,
    bh: BlockHandler,
    remove_when: bool,
) -> Result<usize> {
    let data = vm.get_block_data(globals, bh)?;
    let env = EnvReader::new(globals);
    let mut removed = 0;
    for i in 0..env.len() {
        let Some(v) = env.live_value(globals, i) else {
            continue;
        };
        let k = env.name(globals, i);
        if vm.invoke_block(globals, &data, &[k, v])?.as_bool() == remove_when {
            env_delete_bytes(env.name_bytes(i));
            removed += 1;
        }
    }
    Ok(removed)
}

///
/// ### ENV.delete_if
/// ### ENV.reject!
///
/// - delete_if {|name, value| ... } -> ENV
/// - reject! {|name, value| ... } -> ENV | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/delete_if.html]
#[monoruby_builtin]
fn env_delete_if(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    let Some(bh) = lfp.block() else {
        return env_to_sized_enum(vm, globals, "delete_if", lfp.self_val(), pc);
    };
    env_remove_where(vm, globals, bh, true)?;
    Ok(lfp.self_val())
}

#[monoruby_builtin]
fn env_reject_bang(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    let Some(bh) = lfp.block() else {
        return env_to_sized_enum(vm, globals, "reject!", lfp.self_val(), pc);
    };
    let removed = env_remove_where(vm, globals, bh, true)?;
    // `reject!` reports "nothing changed" with nil; `delete_if` always
    // answers ENV.
    Ok(if removed == 0 {
        Value::nil()
    } else {
        lfp.self_val()
    })
}

///
/// ### ENV.keep_if
/// ### ENV.select! / ENV.filter!
///
/// - keep_if {|name, value| ... } -> ENV
/// - select! {|name, value| ... } -> ENV | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/keep_if.html]
#[monoruby_builtin]
fn env_keep_if(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    let Some(bh) = lfp.block() else {
        return env_to_sized_enum(vm, globals, "keep_if", lfp.self_val(), pc);
    };
    env_remove_where(vm, globals, bh, false)?;
    Ok(lfp.self_val())
}

#[monoruby_builtin]
fn env_select_bang(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    let Some(bh) = lfp.block() else {
        return env_to_sized_enum(vm, globals, "select!", lfp.self_val(), pc);
    };
    let removed = env_remove_where(vm, globals, bh, false)?;
    Ok(if removed == 0 {
        Value::nil()
    } else {
        lfp.self_val()
    })
}

///
/// ### ENV.each / ENV.each_pair
///
/// - each {|name, value| ... } -> ENV
/// - each -> Enumerator
///
/// Yields each variable as one `[name, value]` Array of the frozen
/// copies `env_enc_str_new` builds, as `Hash#each` yields a pair. The
/// walk is over a snapshot — the block may change ENV as it goes.
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/each.html]
#[monoruby_builtin]
fn env_each_pair(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    let Some(bh) = lfp.block() else {
        return env_to_sized_enum(vm, globals, "each_pair", lfp.self_val(), pc);
    };
    // `rb_block_pair_yield_optimizable`: the stand-in of a `find` or of
    // a `map` over a block of two parameters takes key and value as two
    // values (`ENV.each.find(&->(k, v) { })`, #2836).
    let two = super::kernel::yields_pair_as_values(vm, globals, vm.cfp(), bh);
    let data = vm.get_block_data(globals, bh)?;
    // The snapshot is the copied-out bytes: a pair's Strings are made
    // as the block is about to see them.
    let env = EnvReader::new(globals);
    for i in 0..env.len() {
        if two {
            let (k, v) = (env.name(globals, i), env.value(globals, i));
            vm.invoke_block(globals, &data, &[k, v])?;
            continue;
        }
        let pair = Value::array2(env.name(globals, i), env.value(globals, i));
        vm.invoke_block(globals, &data, &[pair])?;
    }
    Ok(lfp.self_val())
}

///
/// ### ENV.each_key
/// ### ENV.each_value
///
/// - each_key {|name| ... } -> ENV
/// - each_value {|value| ... } -> ENV
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/each_key.html]
#[monoruby_builtin]
fn env_each_key(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    env_each_half(
        vm,
        globals,
        lfp.self_val(),
        lfp.block(),
        pc,
        false,
        "each_key",
    )
}

#[monoruby_builtin]
fn env_each_value(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    env_each_half(
        vm,
        globals,
        lfp.self_val(),
        lfp.block(),
        pc,
        true,
        "each_value",
    )
}

fn env_each_half(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    bh: Option<BlockHandler>,
    pc: BytecodePtr,
    values: bool,
    name: &str,
) -> Result<Value> {
    let Some(bh) = bh else {
        return env_to_sized_enum(vm, globals, name, self_val, pc);
    };
    let data = vm.get_block_data(globals, bh)?;
    let env = EnvReader::new(globals);
    for i in 0..env.len() {
        let s = if values {
            env.value(globals, i)
        } else {
            env.name(globals, i)
        };
        vm.invoke_block(globals, &data, &[s])?;
    }
    Ok(self_val)
}

///
/// ### ENV.keys
/// ### ENV.values
///
/// - keys -> [String]
/// - values -> [String]
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/keys.html]
#[monoruby_builtin]
fn env_keys(_: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(env_half(globals, false))
}

#[monoruby_builtin]
fn env_values(_: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(env_half(globals, true))
}

/// Every name, or every value: only the Strings asked for are built.
fn env_half(globals: &mut Globals, values: bool) -> Value {
    let env = EnvReader::new(globals);
    let out: Vec<Value> = (0..env.len())
        .map(|i| {
            if values {
                env.value(globals, i)
            } else {
                env.name(globals, i)
            }
        })
        .collect();
    Value::array_from_vec(out)
}

///
/// ### ENV.to_a
///
/// - to_a -> [[String, String]]
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/to_a.html]
#[monoruby_builtin]
fn env_to_a(_: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    let env = EnvReader::new(globals);
    let out: Vec<Value> = (0..env.len())
        .map(|i| Value::array2(env.name(globals, i), env.value(globals, i)))
        .collect();
    Ok(Value::array_from_vec(out))
}

///
/// ### ENV.invert
///
/// - invert -> Hash
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/invert.html]
#[monoruby_builtin]
fn env_invert(vm: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    let env = EnvReader::new(globals);
    vm.with_temp_scope(|vm| {
        vm.temp_push(Value::hash_with_capacity(env.len()));
        let idx = vm.temp_len() - 1;
        for i in 0..env.len() {
            let (k, v) = (env.name(globals, i), env.value(globals, i));
            vm.temp_at(idx).as_hash().insert(v, k, vm, globals)?;
        }
        Ok(vm.temp_at(idx))
    })
}

///
/// ### ENV.select / ENV.filter
///
/// - select {|name, value| ... } -> Hash
///
/// Unlike `select!` this leaves the environment alone and answers a
/// plain `Hash`. CRuby walks the names and reads each one's value when
/// its turn comes, so a value the block changed is the one collected.
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/select.html]
#[monoruby_builtin]
fn env_select(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    let Some(bh) = lfp.block() else {
        return env_to_sized_enum(vm, globals, "select", lfp.self_val(), pc);
    };
    let data = vm.get_block_data(globals, bh)?;
    let env = EnvReader::new(globals);
    vm.with_temp_scope(|vm| {
        vm.temp_push(Value::hash(RubyMap::default()));
        let idx = vm.temp_len() - 1;
        for i in 0..env.len() {
            let Some(v) = env.live_value(globals, i) else {
                continue;
            };
            let k = env.name(globals, i);
            // The pair outlives the block call only on the temp stack.
            vm.temp_push(k);
            vm.temp_push(v);
            if vm.invoke_block(globals, &data, &[k, v])?.as_bool() {
                vm.temp_at(idx).as_hash().insert(k, v, vm, globals)?;
            }
            vm.temp_clear(idx + 1);
        }
        Ok(vm.temp_at(idx))
    })
}

///
/// ### ENV.reject
///
/// - reject {|name, value| ... } -> Hash
///
/// `ENV.to_h` without the pairs the block is true for.
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/reject.html]
#[monoruby_builtin]
fn env_reject(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    let Some(bh) = lfp.block() else {
        return env_to_sized_enum(vm, globals, "reject", lfp.self_val(), pc);
    };
    let data = vm.get_block_data(globals, bh)?;
    let env = EnvReader::new(globals);
    vm.with_temp_scope(|vm| {
        vm.temp_push(Value::hash(RubyMap::default()));
        let idx = vm.temp_len() - 1;
        for i in 0..env.len() {
            let (k, v) = (env.name(globals, i), env.value(globals, i));
            vm.temp_push(k);
            vm.temp_push(v);
            if !vm.invoke_block(globals, &data, &[k, v])?.as_bool() {
                vm.temp_at(idx).as_hash().insert(k, v, vm, globals)?;
            }
            vm.temp_clear(idx + 1);
        }
        Ok(vm.temp_at(idx))
    })
}

///
/// ### ENV.clear
///
/// - clear -> ENV
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/clear.html]
#[monoruby_builtin]
fn env_clear(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let live = crate::environ::Snapshot::take();
    for (name, _) in live.iter() {
        env_delete_bytes(name);
    }
    Ok(lfp.self_val())
}

///
/// ### ENV.shift
///
/// - shift -> [String, String] | nil
///
/// Removes the first variable of the environment and returns it.
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/shift.html]
#[monoruby_builtin]
fn env_shift(_: &mut Executor, globals: &mut Globals, _: Lfp, _: BytecodePtr) -> Result<Value> {
    let mut first = None;
    crate::environ::walk(|name, value| {
        first = Some((name.to_vec(), value.to_vec()));
        false
    });
    let Some((name, value)) = first else {
        return Ok(Value::nil());
    };
    let target = env_internal_encoding(globals);
    let pair = Value::array2(
        env_fresh_string_in(globals, env_string_bytes(&name), target),
        env_fresh_string_in(globals, env_string_bytes(&value), target),
    );
    env_delete_bytes(&name);
    Ok(pair)
}

///
/// ### ENV.merge!
/// ### ENV.update
///
/// - merge!(*others) -> ENV
/// - merge!(*others) {|name, old_value, new_value| block } -> ENV
/// - update(*others) -> ENV
/// - update(*others) {|name, old_value, new_value| block } -> ENV
///
/// Stores each pair of each hash argument as `ENV[name] = value` does
/// ([`env_aset`]): a `nil` value deletes the variable. When a block is
/// given and the variable already exists, the block is invoked with
/// `(name, old_value, new_value)` and what it answers is stored
/// instead. Returns ENV.
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/merge=21.html]
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/update.html]
#[monoruby_builtin]
fn env_merge_bang(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let block_data = match lfp.block() {
        Some(bh) => Some(vm.get_block_data(globals, bh)?),
        None => None,
    };
    let env = lfp.self_val();
    for arg in rest.iter() {
        // `env_update`: ENV itself is skipped (#2157); its pairs are
        // already there, and a block would otherwise run for each one.
        if arg.id() == env.id() {
            continue;
        }
        let other = arg.coerce_to_hash(vm, globals)?;
        let pairs: Vec<(Value, Value)> = other.iter().collect();
        // The pairs wait on the temp stack until they are stored: what
        // a non-Hash's `to_hash` answered is referenced from nowhere
        // else, and the names' and values' `to_str` and the block run
        // Ruby that may empty a Hash the caller holds. A collection
        // there would free a pair this walk has yet to store or yield.
        vm.with_temp_scope(|vm| {
            for &(k, v) in &pairs {
                vm.temp_push(k);
                vm.temp_push(v);
            }
            for (k, mut v) in pairs {
                if let Some(ref data) = block_data {
                    // `env_update_block_i`: the current value is looked
                    // up as `ENV[name]` would, so the name is checked
                    // first — whatever the new value is.
                    let name = env_name(vm, globals, k)?;
                    if let Some(old) = env_getenv(globals, env_bytes(&name)) {
                        v = vm.with_temp_scope(|vm| {
                            vm.temp_push(name);
                            vm.temp_push(old);
                            vm.invoke_block(globals, data, &[k, old, v])
                        })?;
                    }
                }
                // The block's answer is only on the Rust stack while
                // the name is converted.
                vm.with_temp_scope(|vm| {
                    vm.temp_push(v);
                    env_aset(vm, globals, k, v)
                })?;
            }
            Ok(())
        })?;
    }
    Ok(lfp.self_val())
}

///
/// ### ENV.replace
///
/// - replace(other_hash) -> ENV
///
/// Replaces the contents of ENV with *other_hash*. Pairs are stored in
/// order as `ENV[name] = value` does ([`env_aset`]), except that each
/// name is converted and checked before its value is; an invalid one
/// stops the walk with the earlier pairs applied and nothing removed
/// yet, as in CRuby. Only after every pair is in are the variables the
/// Hash did not name removed. Returns ENV.
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/replace.html]
#[monoruby_builtin]
fn env_replace(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    // `env_replace`: the names are taken before the argument is even
    // converted.
    let live = crate::environ::Snapshot::take();
    let mut stale: Vec<&[u8]> = live.iter().map(|(name, _)| name).collect();
    // `if (env == hash) return env;` (#2157).
    if arg0.id() == lfp.self_val().id() {
        return Ok(lfp.self_val());
    }
    let other = arg0.coerce_to_hash(vm, globals)?;
    let pairs: Vec<(Value, Value)> = other.iter().collect();
    // The pairs wait on the temp stack until they are stored, as in
    // `env_merge_bang`: the Hash may be a `to_hash` answer nothing else
    // references, or one the names' and values' `to_str` empty, and a
    // collection there would free a pair not stored yet.
    vm.with_temp_scope(|vm| {
        for &(k, v) in &pairs {
            vm.temp_push(k);
            vm.temp_push(v);
        }
        for (k, v) in pairs {
            // `env_replace_i`: the name is converted and checked before
            // the value is looked at, and it is the converted name that
            // `keylist_delete` takes off the stale list — so a key that
            // answers `to_str` keeps the variable it names. `env_aset`
            // roots the name while it converts the value.
            let name = env_name(vm, globals, k)?;
            env_aset(vm, globals, name, v)?;
            let name = env_bytes(&name);
            stale.retain(|s| *s != name);
        }
        Ok(())
    })?;
    for name in stale {
        env_delete_bytes(name);
    }
    Ok(lfp.self_val())
}

///
/// ### ENV.values_at
///
/// - values_at(*names) -> [String | nil]
///
/// Returns an Array of `ENV[name]` for the given *names*: a name that
/// is not set produces `nil` in the resulting array.
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/values_at.html]
#[monoruby_builtin]
fn env_values_at(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    // The fresh copies accumulate in a rooted Array: converting a later
    // name may run Ruby code, so a bare Rust Vec would not keep the
    // earlier ones alive.
    vm.with_temp_scope(|vm| {
        vm.temp_array_new(args.len());
        for k in args.iter() {
            let name = env_name(vm, globals, *k)?;
            let v = env_getenv(globals, env_bytes(&name)).unwrap_or_default();
            vm.temp_array_push(v);
        }
        Ok(vm.temp_pop())
    })
}

///
/// ### ENV.slice
///
/// - slice(*names) -> Hash
///
/// Returns a Hash containing the names that exist in ENV mapped to
/// their values. Each name argument is converted exactly once; the
/// resulting hash uses the *original* argument objects as keys (so a
/// mock that responds to `#to_str` is preserved as a key in the
/// result).
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/slice.html]
#[monoruby_builtin]
fn env_slice(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    vm.with_temp_scope(|vm| {
        vm.temp_push(Value::hash(RubyMap::default()));
        let idx = vm.temp_len() - 1;
        for k in args.iter() {
            let name = env_name(vm, globals, *k)?;
            if let Some(v) = env_getenv(globals, env_bytes(&name)) {
                // The result is keyed by the *given* name, which — as any
                // `Hash#[]=` does — is stored as a frozen copy. The fresh
                // value waits on the temp stack meanwhile: a key that is
                // not a String runs its own `hash` / `eql?` there.
                vm.temp_push(v);
                vm.temp_at(idx).as_hash().aset(*k, v, vm, globals)?;
                vm.temp_clear(idx + 1);
            }
        }
        Ok(vm.temp_at(idx))
    })
}

/// The KeyError of `fetch` and `fetch_values`.
fn key_not_found(globals: &Globals, hash: Value, key: Value) -> MonorubyErr {
    MonorubyErr::keyerr_with(
        format!("key not found: {}", key.inspect(&globals.store)),
        hash,
        key,
    )
}

///
/// ### Hash#fetch
///
/// - fetch(key) -> object
/// - fetch(key, default) -> object
/// - fetch(key) {|key| ... } -> object
///
/// [https://docs.ruby-lang.org/ja/latest/method/ENV/s/fetch.html]
#[monoruby_builtin]
fn fetch(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1_: Option<Value>,
) -> Result<Value> {
    let hash = lfp.self_val().as_hash();
    let s = if let Some(bh) = lfp.block() {
        if arg1_.is_some() {
            vm.ruby_warn_caller(globals, "warning: block supersedes default value argument")?;
        }
        match hash.get(arg0, vm, globals)? {
            Some(v) => v,
            None => vm.invoke_block_once(globals, bh, &[arg0])?,
        }
    } else if let Some(arg1) = arg1_ {
        match hash.get(arg0, vm, globals)? {
            Some(v) => v,
            None => arg1,
        }
    } else {
        match hash.get(arg0, vm, globals)? {
            Some(v) => v,
            None => {
                return Err(key_not_found(globals, lfp.self_val(), arg0));
            }
        }
    };
    Ok(s)
}

///
/// ### Hash#shift
///
/// - shift -> [key, value] | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/shift.html]
#[monoruby_builtin]
fn shift(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let mut h = lfp.self_val().as_hash_mut(&globals.store)?;
    match h.shift(vm, globals)? {
        Some((k, v)) => Ok(Value::array2(k, v)),
        None => Ok(Value::nil()),
    }
}

///
/// ### Hash#key
///
/// - key(value) -> key | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/key.html]
#[monoruby_builtin]
fn key(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    target: Value,
) -> Result<Value> {
    let hash = lfp.self_val().as_hash();
    // Walked (`Hashmap::walk`): a value's `==` may change the receiver.
    let mut found = Value::nil();
    hash.walk(vm, globals, |vm, globals, _, k, v| {
        // `rb_equal(stored value, argument)` (`key_i`).
        let hit = vm.rb_equal(globals, v, target)?;
        if hit {
            found = k;
        }
        Ok(hit)
    })?;
    Ok(found)
}

///
/// ### Hash#has_value?
///
/// - has_value?(value) -> bool
/// - value?(value) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/has_value=3f.html]
#[monoruby_builtin]
fn has_value(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    target: Value,
) -> Result<Value> {
    let hash = lfp.self_val().as_hash();
    // Walked (`Hashmap::walk`): a value's `==` may change the receiver.
    let mut found = false;
    hash.walk(vm, globals, |vm, globals, _, _, v| {
        // `rb_equal(stored value, argument)` (`rb_hash_search_value`): the
        // stored value is the receiver of the `==`, and one that *is* the
        // argument answers true without it.
        found = vm.rb_equal(globals, v, target)?;
        Ok(found)
    })?;
    Ok(Value::bool(found))
}

///
/// ### Hash#keep_if
///
/// - keep_if {|key, value| ... } -> self
/// - keep_if -> Enumerator
///
/// [https://docs.ruby-lang.org/ja/latest/method/Hash/i/keep_if.html]
#[monoruby_builtin]
fn keep_if(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, pc: BytecodePtr) -> Result<Value> {
    let bh = match lfp.block() {
        None => {
            let id = IdentId::get_id("keep_if");
            return hash_to_sized_enum(vm, globals, id, lfp.self_val(), pc);
        }
        Some(block) => block,
    };
    hash_delete_where(vm, globals, lfp.self_val(), bh, false)?;
    Ok(lfp.self_val())
}

///
/// The positional-walk primitives of `Hash#each` on `Set`, for the
/// Ruby-level `Set#each` (builtins/set.rb): a Set's storage is a Hash
/// table (an `ObjTy::HASH` cell of class Set), so the same natives and
/// the same inline code read it. Called from `set::init`, once the Set
/// class exists.
///
pub(super) fn init_set_walk(globals: &mut Globals) {
    globals.define_builtin(
        SET_CLASS,
        builtin_sig("__key_at", KEY_AT_SIG).inline(inline_gen2!(hash_key_at)),
    );
    globals.define_builtin(
        SET_CLASS,
        builtin("__entry_count", entry_count, 0).inline(inline_gen2!(hash_entry_count)),
    );
    globals.define_builtin(
        SET_CLASS,
        builtin_sig("__live_at", LIVE_AT_SIG).inline(inline_gen2!(hash_live_at)),
    );
    globals.define_builtin(
        SET_CLASS,
        builtin("__iter_begin", iter_begin, 0).inline(inline_gen2!(hash_iter_begin_gen)),
    );
    globals.define_builtin(
        SET_CLASS,
        builtin_sig("__iter_end", ITER_END_SIG).inline(inline_gen2!(hash_iter_end_gen)),
    );
}

#[cfg(test)]
mod tests;
