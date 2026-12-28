use super::*;
use rubymap::RubyEql;

pub(crate) fn init(globals: &mut Globals) {
    globals.define_builtin_class_under_obj("Struct", STRUCT_CLASS, ObjTy::CLASS);
    // Struct itself is not allocatable (`Struct.allocate` and `Struct.new(1)`
    // both raise). Subclasses created via `Struct.new(:a, :b, ...)` get the
    // default allocator installed in `define_struct_class`.
    globals.store[STRUCT_CLASS].clear_alloc_func();
    globals.define_builtin(
        STRUCT_CLASS,
        builtin_sig("new", STRUCT_NEW_SIG).class_method(),
    );
    globals.define_builtin(
        STRUCT_CLASS,
        builtin_sig("initialize", STRUCT_INITIALIZE_SIG).class_method(),
    );

    // Instance-level initialize lives on Struct itself (private, matching
    // CRuby) so that a user's `def initialize ... super(...) end` inside a
    // `Struct.new(...) do ... end` block can reach the default member-
    // assignment initializer via super.
    //
    // `kw_rest=true` collects keyword arguments into a separate Hash
    // (delivered as `lfp.try_arg(1)`), so Ruby 3.2+ "implicit kwargs"
    // calls like `T.new(a: 1, b: 2)` are distinguishable from a literal
    // positional Hash `T.new({a: 1, b: 2})` — the former unpacks into
    // members, the latter is a single positional argument.
    let init_fid = globals.define_builtin(
        STRUCT_CLASS,
        builtin_sig("initialize", INITIALIZE_SIG).private(),
    );
    globals.store.record_struct_initialize_fid(init_fid);

    globals.define_builtin_func(STRUCT_CLASS, "inspect", inspect, 0);
    globals.define_builtin_alias(STRUCT_CLASS, "to_s", "inspect");
    globals.define_builtin_func(STRUCT_CLASS, "members", members, 0);
    globals.define_builtin(STRUCT_CLASS, builtin_sig("==", EQ_SIG));
    globals.define_builtin(STRUCT_CLASS, builtin_sig("eql?", EQL_SIG));
    globals.define_builtin_func(STRUCT_CLASS, "hash", hash, 0);
    // Raw slot access for `builtins/struct.rb`: CRuby's `Struct#to_a`,
    // `#[]`, `#each`, ... read the member slots directly
    // (`RSTRUCT_GET`), never through the member accessors, so a
    // subclass overriding `name` still gets its stored `name` from
    // `to_h` (Rails' `ParamsWrapper::Options` relies on that).
    let size_fid =
        globals.define_builtin(STRUCT_CLASS, builtin("size", size, 0).aliases(&["length"]));
    globals.add_internal_names(STRUCT_CLASS, &[("__size", size_fid)]);
    globals.define_builtin(STRUCT_CLASS, builtin("__members", members_raw, 0).private());
    globals.define_builtin(
        STRUCT_CLASS,
        builtin_sig("__slot_get", SLOT_GET_SIG).private(),
    );
    globals.define_builtin(
        STRUCT_CLASS,
        builtin_sig("__slot_set", SLOT_SET_SIG).private(),
    );
    define_to_h_and_deconstruct_keys(globals, STRUCT_CLASS);
    let init_copy_fid = globals.define_builtin(
        STRUCT_CLASS,
        builtin_sig("initialize_copy", INITIALIZE_COPY_SIG).private(),
    );
    globals.store.add_replacing_initialize_copy(init_copy_fid);
}

///
/// ### Struct#initialize_copy
///
/// - initialize_copy(orig) -> self
///
/// What fills a copy: `dup` / `clone` hand the copy hooks a struct whose
/// members are all `nil` (`kernel::blank_before_copy_hooks`).
#[monoruby_builtin]
fn initialize_copy(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    orig: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    struct_init_copy(globals, self_val, orig)?;
    Ok(self_val)
}

/// CRuby's `rb_struct_init_copy`: the members of *orig*, a struct of the
/// same class, become those of *copy*.
pub(super) fn struct_init_copy(globals: &Globals, mut copy: Value, orig: Value) -> Result<()> {
    if copy.id() == orig.id() {
        return Ok(());
    }
    copy.ensure_not_frozen(&globals.store)?;
    let from = match orig.try_struct() {
        Some(from) if copy.real_class(globals).id() == orig.real_class(globals).id() => from,
        _ => {
            return Err(MonorubyErr::typeerr(
                "initialize_copy should take same class object",
            ));
        }
    };
    if copy.as_struct().len() != from.len() {
        return Err(MonorubyErr::typeerr("struct size mismatch"));
    }
    for (i, member) in from.iter().enumerate() {
        copy.set_struct_slot(i, *member);
    }
    Ok(())
}

/// `to_h` and `deconstruct_keys`, which `Struct` and `Data` share in
/// CRuby (`rb_struct_to_h`, `rb_struct_deconstruct_keys`).
/// Data's `deconstruct_keys` takes member names only (`name_only`).
pub(super) fn define_to_h_and_deconstruct_keys(globals: &mut Globals, class_id: ClassId) {
    globals.define_builtin(class_id, builtin("to_h", to_h, 0));
    if class_id == STRUCT_CLASS {
        globals.define_builtin(
            class_id,
            builtin_sig("deconstruct_keys", DECONSTRUCT_KEYS_SIG),
        );
    } else {
        globals.define_builtin(
            class_id,
            builtin_sig("deconstruct_keys", DATA_DECONSTRUCT_KEYS_SIG),
        );
    }
}

///
/// The `{member => value}` Hash of a Struct or Data instance: CRuby's
/// `rb_struct_to_h` without a block. The keys are the class's member
/// Symbols and the values the raw slots (a reader override does not
/// count), so nothing here runs Ruby code or allocates a Ruby object
/// before the Hash itself.
///
pub(super) fn to_h_noblock(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
) -> Result<Value> {
    let members = get_members(&globals.store, self_val.get_class_obj(globals))?;
    let s = self_val.as_struct();
    let mut h = HashmapInner::with_capacity(s.len());
    for (i, m) in members.iter().take(s.len()).enumerate() {
        h.insert(*m, s.get(i), vm, globals)?;
    }
    Ok(Value::hash_from_inner(h))
}

///
/// Struct#to_h -> Hash
/// Struct#to_h {|member, value| ... } -> Hash
/// Data#to_h -> Hash
/// Data#to_h {|member, value| ... } -> Hash
///
/// CRuby's `rb_struct_to_h`. With a block, each member and its value are
/// yielded and the 2-element Array the block answers is stored instead,
/// as `Hash#to_h` does (`rb_hash_set_pair`).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Struct/i/to_h.html]
#[monoruby_builtin]
fn to_h(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    to_h_inner(vm, globals, lfp)
}

fn to_h_inner(vm: &mut Executor, globals: &mut Globals, lfp: Lfp) -> Result<Value> {
    let self_val = lfp.self_val();
    let Some(bh) = lfp.block() else {
        return to_h_noblock(vm, globals, self_val);
    };
    let data = vm.get_block_data(globals, bh)?;
    let members = get_members(&globals.store, self_val.get_class_obj(globals))?;
    let len = self_val.as_struct().len();
    // The pairs come from the block's fresh Arrays and must survive the
    // following block calls: the result is a Hash on the temp stack.
    vm.with_temp_scope(|vm| {
        let result = Value::hash_from_inner(HashmapInner::with_capacity(len));
        vm.temp_push(result);
        let base = vm.temp_len();
        for i in 0..len {
            let k = members.get(i).copied().unwrap_or_default();
            let v = self_val.as_struct().get(i);
            let pair = vm.invoke_block(globals, &data, &[k, v])?;
            // Only `to_ary` converts (`rb_check_array_type`).
            let Some(ary) = pair.check_array_type(vm, globals)? else {
                return Err(MonorubyErr::typeerr(format!(
                    "wrong element type {} (expected array)",
                    pair.builtin_class_name(&globals.store),
                ))
                .quoting(&globals.store, pair));
            };
            if ary.len() != 2 {
                return Err(MonorubyErr::argumenterr(format!(
                    "element has wrong array length (expected 2, was {})",
                    ary.len(),
                )));
            }
            // The Array the block answered is referenced from nowhere, and
            // the key's `hash` / `eql?` may run Ruby code: root the pair.
            let (k, v) = (ary[0], ary[1]);
            vm.temp_push(k);
            vm.temp_push(v);
            result.as_hash().aset(k, v, vm, globals)?;
            vm.temp_clear(base);
        }
        Ok(result)
    })
}

///
/// Struct#deconstruct_keys(array_of_names) -> Hash
///
/// CRuby's `rb_struct_deconstruct_keys`: `nil` is `to_h` (with the
/// block, if one is given, as CRuby's `rb_block_given_p` sees it);
/// otherwise each key is looked up as `Struct#[]` would (`rb_struct_pos`:
/// a Symbol or String by member name, anything else as an index through
/// NUM2LONG), stopping at the first that names no member. More keys than
/// members answer `{}`. The values are the raw slots.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Struct/i/deconstruct_keys.html]
#[monoruby_builtin]
fn deconstruct_keys(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    keys: Value,
) -> Result<Value> {
    deconstruct_keys_inner(vm, globals, lfp, keys, false)
}

///
/// Data#deconstruct_keys(array_of_names) -> Hash
///
/// `Struct#deconstruct_keys` with member names only (CRuby's
/// `rb_data_deconstruct_keys`): a key that is neither a Symbol nor a
/// String is converted with `to_str` and stored as the String it gives,
/// and one with no `to_str` is a TypeError rather than an index.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Data/i/deconstruct_keys.html]
#[monoruby_builtin]
fn data_deconstruct_keys(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    keys: Value,
) -> Result<Value> {
    deconstruct_keys_inner(vm, globals, lfp, keys, true)
}

/// CRuby's `deconstruct_keys(s, keys, name_only)`.
fn deconstruct_keys_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    keys: Value,
    name_only: bool,
) -> Result<Value> {
    let self_val = lfp.self_val();
    if keys.is_nil() {
        return to_h_inner(vm, globals, lfp);
    }
    let Some(keys) = keys.try_array_ty() else {
        return Err(MonorubyErr::typeerr(format!(
            "wrong argument type {} (expected Array or nil)",
            keys.get_real_class_name(&globals.store)
        ))
        .quoting(&globals.store, keys));
    };
    let len = self_val.as_struct().len();
    if keys.len() > len {
        return Ok(Value::hash_from_inner(HashmapInner::default()));
    }
    // A key's `to_str`, `to_int`, `hash` or `eql?` can run Ruby code (and
    // a collection), and `aset` stores a frozen copy of an unfrozen String
    // key that nothing else references: the result lives on the temp
    // stack. The keys are re-read on each turn, as `RARRAY_AREF` does.
    vm.with_temp_scope(|vm| {
        let result = Value::hash_from_inner(HashmapInner::with_capacity(keys.len()));
        vm.temp_push(result);
        let mut i = 0;
        while let Some(&key) = keys.get(i) {
            i += 1;
            let (key, pos) = if let Some(sym) = key.try_symbol() {
                (key, member_pos(globals, self_val, sym)?)
            } else if name_only || key.is_rstring().is_some() {
                // `rb_check_symbol`: the String `to_str` gives is the key.
                let Some(name) = key.check_string_type(vm, globals)? else {
                    // `rb_check_symbol`'s message shows the key's own
                    // `inspect`.
                    let shown = crate::builtins::encoding::rb_inspect(vm, globals, key)?;
                    return Err(MonorubyErr::typeerr(format!(
                        "{} is not a symbol nor a string",
                        String::from_utf8_lossy(shown.as_rstring_inner().as_bytes())
                    )));
                };
                vm.temp_push(name);
                let pos = match super::kernel::checked_name(vm, globals, name)? {
                    super::kernel::CheckedName::Id(sym) => member_pos(globals, self_val, sym)?,
                    super::kernel::CheckedName::Unknown(_) => None,
                };
                (name, pos)
            } else {
                let idx = key.num2long(vm, globals)?;
                let len = len as i64;
                let idx = if idx < 0 { idx + len } else { idx };
                (key, (0..len).contains(&idx).then_some(idx as usize))
            };
            let Some(pos) = pos else {
                break;
            };
            let v = self_val.as_struct().get(pos);
            result.as_hash().aset(key, v, vm, globals)?;
        }
        Ok(result)
    })
}

/// The slot index of member `name`, if it is one.
fn member_pos(globals: &Globals, self_val: Value, name: IdentId) -> Result<Option<usize>> {
    let members = get_members(&globals.store, self_val.get_class_obj(globals))?;
    Ok(members.iter().position(|m| m.try_symbol() == Some(name)))
}

fn slot_index(globals: &Globals, self_val: Value, idx: Value) -> Result<usize> {
    let len = self_val.as_struct().len();
    let i = idx.expect_integer(&globals.store)?;
    if i < 0 || i as usize >= len {
        return Err(MonorubyErr::indexerr(format!(
            "offset {i} too {} for struct(size:{len})",
            if i < 0 { "small" } else { "large" }
        )));
    }
    Ok(i as usize)
}

/// `Struct#__slot_get(index)`: the raw value of member slot *index*.
#[monoruby_builtin]
fn slot_get(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    let i = slot_index(globals, self_val, arg0)?;
    Ok(self_val.as_struct().get(i))
}

/// `Struct#__slot_set(index, value)`: store into member slot *index*
/// (FrozenError on a frozen struct).
#[monoruby_builtin]
fn slot_set(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    val: Value,
) -> Result<Value> {
    let mut self_val = lfp.self_val();
    let i = slot_index(globals, self_val, arg0)?;
    self_val.ensure_not_frozen(&globals.store)?;
    self_val.set_struct_slot(i, val);
    Ok(val)
}

///
/// Struct.[]
/// - new(*args, keyword_init: nil) -> Class
/// - new(*args, keyword_init: nil) {|subclass| block } -> Class
///
/// [https://docs.ruby-lang.org/ja/latest/method/Struct/s/=5b=5d.html]
#[monoruby_builtin]
fn struct_new(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] rest: Array,
) -> Result<Value> {
    let mut args: Vec<Value> = rest.iter().copied().collect();

    // Strip a trailing `keyword_init:` Hash argument before classifying the
    // first positional. monoruby's `Struct.new` doesn't declare kwargs in
    // its signature, so kwargs land as a positional Hash; we extract
    // `keyword_init:` here and remember it as `/keyword_init`.
    let keyword_init_arg = if let Some(last) = args.last()
        && let Some(h) = last.try_hash_ty()
    {
        let key = Value::symbol_from_str("keyword_init");
        if let Ok(Some(v)) = h.get(key, vm, globals)
            && h.len() == 1
        {
            args.pop();
            Some(v)
        } else {
            None
        }
    } else {
        None
    };

    // `rb_struct_s_def`: a first argument that is not a Symbol is the
    // class name — `nil` for none — and never a member. `new_struct`
    // then reads it with `rb_str_to_str`, checks that it is a constant
    // name *before* it is interned (so a name broken in its encoding is
    // the NameError, #1987), and interns it as `String#to_sym` would
    // (`rb_to_id`).
    let name = if let Some(arg0) = args.first().copied()
        && arg0.try_symbol().is_none()
    {
        args.remove(0);
        if arg0.is_nil() {
            None
        } else {
            let s = arg0.coerce_to_rstring(vm, globals)?;
            let (bytes, enc) = (s.as_bytes(), s.encoding());
            if !super::module::is_const_name_bytes(bytes, enc) {
                // `rb_name_err_raise(…, super, name)`: the NameError is
                // about the name String, on the receiver.
                let bytes = bytes.to_vec();
                return Err(super::kernel::name_error_reflection_bytes(
                    globals,
                    "identifier ",
                    &bytes,
                    enc,
                    " needs to be constant",
                    s.as_val(),
                    lfp.self_val(),
                ));
            }
            Some(super::string::intern_string(&globals.store, &s)?)
        }
    } else {
        None
    };

    // Warn (via Ruby's `$stderr`, so spec `should complain(/constant/)` sees
    // it) when redefining an existing same-name constant on the receiver,
    // matching CRuby's `Struct.new('Person', ...)` behaviour.
    if let Some(n) = name {
        let parent_class = lfp.self_val().as_class().id();
        vm.warn_redefining_struct_constant(globals, parent_class, n);
    }

    let new_struct = globals
        .store
        .define_struct_class(name, lfp.self_val().as_class())
        .as_val();

    if let Some(v) = keyword_init_arg {
        globals
            .store
            .set_ivar(new_struct, IdentId::_KEYWORD_INIT, v)
            .unwrap();
    }

    vm.invoke_method_inner(
        globals,
        IdentId::INITIALIZE,
        new_struct,
        &args,
        lfp.block(),
        None,
    )?;

    Ok(new_struct)
}

///
/// Struct.[]
/// - new(*args, keyword_init: nil) -> Class
/// - new(*args, keyword_init: nil) {|subclass| block } -> Class
///
/// [https://docs.ruby-lang.org/ja/latest/method/Struct/s/=5b=5d.html]
#[monoruby_builtin]
fn struct_initialize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    let new_struct = lfp.self_val();
    let new_module = new_struct.as_class();
    let class_id = new_module.id();

    // Bind `new` / `[]` on the generated class's metaclass to `Class#new`
    // (the Ruby trampoline in startup.rb, optimized end-to-end for the
    // `(...)` forward). Explicit registration is required: without it the
    // generated class would *inherit* `Struct.new` (the struct-class
    // factory on `#<Class:Struct>`) as its class-level `new`, so
    // `S.new("!")` would try to define a struct named `"!"`. Owner-wise
    // this matches CRuby, where both live on `#<Class:S>`.
    let (new_fid, _, _) = globals
        .store
        .find_method_for_class(CLASS_CLASS, IdentId::get_id("new"), RefinementSetId::EMPTY)
        .expect("Class#new must be defined");
    let meta_id = globals.store.get_metaclass(class_id).id();
    for name in ["new", "[]"] {
        globals.add_method(meta_id, IdentId::get_id(name), new_fid, Visibility::Public);
    }
    globals.define_builtin_class_func(class_id, "members", struct_members, 0);
    // `keyword_init?` is defined per Struct subclass (matching CRuby —
    // it is intentionally NOT inherited by direct `class X < Struct`
    // subclasses, only by classes produced by `Struct.new`).
    globals.define_builtin_class_func(class_id, "keyword_init?", keyword_init_p, 0);
    // CRuby's `setup_struct` gives the class a singleton `inspect` too
    // (listed by `S.singleton_methods`; it reads as `Module#inspect`).
    globals.define_builtin_class_func(class_id, "inspect", struct_class_inspect, 0);
    // `initialize`, `==`, `eql?`, `!=`, `hash` are inherited from `Struct`
    // (installed in `init`). Defining them per-subclass would shadow any
    // module the user later `include`s into the subclass — and the `hash`
    // spec explicitly tests that an included module's `hash` overrides the
    // Struct default. Inheriting from `Struct` keeps the user-overrideable
    // method-lookup chain intact.

    // `rb_struct_s_def`: every member is made a Symbol (`rb_to_symbol`,
    // so a String is interned as `String#to_sym` interns it), and one
    // that is a setter's name, or a duplicate, is refused before any
    // accessor is defined.
    let mut seen: Vec<IdentId> = Vec::with_capacity(args.len());
    for arg in args.iter() {
        let name = struct_member_symbol(vm, globals, *arg)?;
        if is_attrset_name(&name.get_ident_name_clone()) {
            return Err(MonorubyErr::argumenterr(format!(
                "invalid struct member: {}",
                name.get_name()
            )));
        }
        if seen.contains(&name) {
            return Err(MonorubyErr::argumenterr(format!(
                "duplicate member: {}",
                name.get_name()
            )));
        }
        seen.push(name);
    }
    let members = ArrayInner::from_iter(seen.iter().map(|id| Value::symbol(*id)));

    // Slot-based readers/writers: each member name gets a dedicated
    // `FuncKind::StructReader { slot_index }` / `StructWriter`, baking
    // the slot index into the function metadata so the JIT can compile
    // them to direct memory accesses (mirrors how `attr_reader` /
    // `attr_writer` lower to inline ivar loads). Slot indices match
    // the position in `/members`.
    //
    // `method_added` is fired after each registration so user hooks
    // (e.g. `def self.method_added`) see the same `[:x, :x=, :y, :y=]`
    // sequence that `attr_reader`/`attr_writer` would have produced.
    let inline = members.len() <= crate::value::STRUCT_INLINE_SLOTS;
    for (i, name) in seen.iter().copied().enumerate() {
        let slot = i as u16;
        vm.warn_method_redefinition(globals, class_id, name, MethodChange::Attribute);
        globals.define_struct_reader(class_id, name, slot, inline, Visibility::Public);
        vm.invoke_method_added(globals, class_id, name, None)?;
        let writer_name = struct_attrset_id(globals, name)?;
        globals.define_struct_writer(class_id, writer_name, slot, inline, Visibility::Public);
        vm.invoke_method_added(globals, class_id, writer_name, None)?;
    }

    globals
        .store
        .set_ivar(new_struct, IdentId::_MEMBERS, Value::array(members))?;

    if let Some(bh) = lfp.block() {
        vm.module_eval(globals, new_module, bh)?;
    };
    Ok(Value::nil())
}

/// `rb_to_symbol` of a member name: a Symbol; a String, or what
/// `to_str` answers, interned as `String#to_sym` interns it; and a
/// TypeError for anything else.
fn struct_member_symbol(vm: &mut Executor, globals: &mut Globals, arg: Value) -> Result<IdentId> {
    if let Some(sym) = arg.try_symbol() {
        return Ok(sym);
    }
    let s = if arg.is_rstring().is_some() {
        arg
    } else {
        match arg.check_string_type(vm, globals)? {
            Some(s) => s,
            None => return Err(MonorubyErr::is_not_symbol_nor_string(&globals.store, arg)),
        }
    };
    super::string::intern_string(&globals.store, s.as_rstring_inner())
}

/// `rb_is_attrset_sym`: a setter's name — `=` after the name of a local
/// or constant (a method name ending in `?` or `!` included), or of an
/// instance, class or global variable.
fn is_attrset_name(name: &IdentName) -> bool {
    let Some(prefix) = name.as_str().and_then(|s| s.strip_suffix('=')) else {
        return false;
    };
    let starts_like_operator = prefix
        .chars()
        .next()
        .is_some_and(|c| c.is_ascii_punctuation() && !matches!(c, '@' | '$' | '_'));
    !prefix.is_empty()
        && !prefix.ends_with('=')
        && !starts_like_operator
        && crate::value::is_simple_symbol(&IdentName::Utf8(prefix.to_string()))
}

/// `rb_id_attrset`: the name of the setter of *member*. An operator has
/// none — the empty name, a single ASCII punctuation character other
/// than `_`, and the operator tokens — except `[]` and `[]=`, whose
/// setter is `[]=`. Any other name gets `=` appended, which is refused
/// as a name when its bytes are broken (a US-ASCII member with 8-bit
/// bytes).
fn struct_attrset_id(globals: &Globals, member: IdentId) -> Result<IdentId> {
    let name = super::symbol::symbol_string_inner(member);
    let bytes = name.as_bytes();
    let operator = match bytes {
        b"[]" | b"[]=" => return Ok(IdentId::get_id("[]=")),
        [] => true,
        [c] => c.is_ascii_punctuation() && *c != b'_',
        _ => matches!(
            bytes,
            b".."
                | b"..."
                | b"+@"
                | b"-@"
                | b"**"
                | b"<=>"
                | b"=="
                | b"==="
                | b"!="
                | b">="
                | b"<="
                | b"&&"
                | b"||"
                | b"=~"
                | b"!~"
                | b"<<"
                | b">>"
                | b"&."
                | b"::"
        ),
    };
    if operator {
        return Err(MonorubyErr::new(
            MonorubyErrKind::Name(Some(member), None),
            format!("cannot make operator ID :{} attrset", member.get_name()),
        ));
    }
    let mut setter = bytes.to_vec();
    setter.push(b'=');
    super::string::intern_name_string(
        &globals.store,
        &RStringInner::from_encoding(&setter, name.encoding()),
    )
}

#[monoruby_builtin]
pub(super) fn struct_members(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // `self` is the struct class itself. A class produced via
    // `Class.new(SomeStruct)` stores `/members` on its ancestor, so walk
    // the superclass chain rather than assuming the ivar is local.
    let members = get_members(&globals.store, lfp.self_val().as_class())?;
    Ok(members_copy(members))
}

/// A fresh Array of the member names. `/members` itself is the class's
/// own record (the allocator, `size` and the slot accessors all read it),
/// so handing it out would let `s.members << :z` change the class's shape;
/// CRuby's `rb_struct_s_members_m` likewise returns a copy.
fn members_copy(members: Array) -> Value {
    Value::array_from_iter(members.iter().cloned())
}

pub(super) fn get_members(store: &Store, mut class: Module) -> Result<Array> {
    let mut members = None;
    loop {
        if let Some(m) = store.get_ivar(class.as_val(), IdentId::_MEMBERS) {
            members = Some(m);
            break;
        } else if let Some(s) = class.superclass()
            && s.id() != STRUCT_CLASS
        {
            class = s;
        } else {
            break;
        }
    }
    Ok(members
        .ok_or_else(|| MonorubyErr::runtimeerr("no ivar /members."))?
        .as_array())
}

/// Fill the members of *self_val* from the pairs of *hash*
/// (`struct_hash_set_i`). A key names a member as the index of `Struct#[]`
/// does: a Symbol, a String, or anything else through `to_int`. The keys
/// that name none are reported together, after the others are set.
fn set_by_keyword(
    vm: &mut Executor,
    globals: &mut Globals,
    mut self_val: Value,
    members: Array,
    hash: Hashmap,
) -> Result<()> {
    for i in 0..members.len() {
        self_val.set_struct_slot(i, Value::nil());
    }
    let mut unknown = vec![];
    let runs_ruby = |k: Value| {
        k.try_symbol().is_none()
            && k.is_rstring_inner().is_none()
            && k.try_fixnum().is_none()
            && k.try_float().is_none()
    };
    if hash.iter().any(|(k, _)| runs_ruby(k)) {
        // A `to_int` can change the Hash the walk is over.
        let pairs: Vec<_> = hash.iter().collect();
        vm.with_temp_scope(|vm| {
            for (k, v) in &pairs {
                vm.temp_push(*k);
                vm.temp_push(*v);
            }
            for (k, v) in pairs {
                match keyword_pos(vm, globals, members, k)? {
                    Ok(i) => self_val.set_struct_slot(i, v),
                    Err(name) => push_unknown(&mut unknown, &name),
                }
            }
            Ok(())
        })?;
    } else {
        for (k, v) in hash.iter() {
            match keyword_pos(vm, globals, members, k)? {
                Ok(i) => self_val.set_struct_slot(i, v),
                Err(name) => push_unknown(&mut unknown, &name),
            }
        }
    }
    if unknown.is_empty() {
        return Ok(());
    }
    // `%s`: the bytes of the names, in a BINARY message.
    let mut err = MonorubyErr::argumenterr(String::from_utf8_lossy(&unknown));
    err.raw_message = Some((unknown, Encoding::Ascii8));
    Err(err)
}

fn push_unknown(msg: &mut Vec<u8>, name: &[u8]) {
    msg.extend_from_slice(if msg.is_empty() {
        b"unknown keywords: "
    } else {
        b", "
    });
    msg.extend_from_slice(name);
}

/// `rb_struct_pos`: the member *key* stands for, or how a message shows a
/// key that stands for none.
fn keyword_pos(
    vm: &mut Executor,
    globals: &mut Globals,
    members: Array,
    key: Value,
) -> Result<std::result::Result<usize, Vec<u8>>> {
    let pos = |id: IdentId| members.iter().position(|m| m.try_symbol() == Some(id));
    if let Some(sym) = key.try_symbol() {
        return Ok(
            pos(sym).ok_or_else(|| super::symbol::symbol_string_inner(sym).as_bytes().to_vec())
        );
    }
    if let Some(name) = key.is_rstring_inner() {
        super::string::check_symbol_bytes(&globals.store, name, true)?;
        return Ok(super::string::existing_name_id(name)
            .and_then(pos)
            .ok_or_else(|| name.as_bytes().to_vec()));
    }
    let i = key.num2long(vm, globals)?;
    let len = members.len() as i64;
    let at = if i < 0 { i + len } else { i };
    Ok(if (0..len).contains(&at) {
        Ok(at as usize)
    } else {
        Err(i.to_string().into_bytes())
    })
}

#[monoruby_builtin]
fn initialize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] pos_args: Array,
    #[kw_rest] kw_rest: Option<Value>,
) -> Result<Value> {
    // `rb_struct_modify`: refilling a frozen instance is a FrozenError,
    // checked before the arguments are looked at.
    lfp.self_val().ensure_not_frozen(&globals.store)?;
    let kw_args_val = kw_rest.filter(|v| v.try_hash_ty().map(|h| !h.is_empty()).unwrap_or(false));
    let kw_args = kw_args_val.and_then(|v| v.try_hash_ty());
    let mut self_val = lfp.self_val();
    let class_obj = self_val.get_class_obj(globals);
    let members = get_members(&globals.store, class_obj)?;
    let setting = keyword_init_setting(&globals.store, class_obj);
    let keyword_init = setting.as_bool();
    // `keyword_init: false`: keywords are never the members, only one
    // more positional Hash.
    let never_by_keyword = setting == Value::bool(false);

    if keyword_init {
        // `Struct.new(:a, :b, keyword_init: true)`. Accepts kwargs (preferred)
        // or a single Hash. Combinations of positional + kwargs raise.
        if !pos_args.is_empty() && kw_args.is_some() {
            // The keywords are one more argument here.
            return Err(MonorubyErr::argumenterr(format!(
                "wrong number of arguments (given {}, expected 0)",
                pos_args.len() + 1
            )));
        }
        let hash_opt = if let Some(kw) = kw_args {
            Some(kw)
        } else if pos_args.is_empty() {
            None
        } else if pos_args.len() == 1 {
            // `T.new({...})` accepted as a single Hash.
            match pos_args.get(0).copied().and_then(|v| v.try_hash_ty()) {
                Some(h) => Some(h),
                None => {
                    return Err(MonorubyErr::argumenterr(format!(
                        "wrong number of arguments (given {}, expected 0)",
                        pos_args.len()
                    )));
                }
            }
        } else {
            return Err(MonorubyErr::argumenterr(format!(
                "wrong number of arguments (given {}, expected 0)",
                pos_args.len()
            )));
        };
        if let Some(hash) = hash_opt {
            set_by_keyword(vm, globals, self_val, members, hash)?;
        } else {
            for i in 0..members.len() {
                self_val.set_struct_slot(i, Value::nil());
            }
        }
        return Ok(Value::nil());
    }

    // Non-keyword_init struct: a kwargs-only call (no positionals) is
    // promoted to keyword_init style — `T.new(a: 1)` for `T = Struct.new(:a)`
    // sets member `a` to 1, matching Ruby 3.2+ implicit-kwargs behavior. If
    // any positionals are present, the kwargs are appended as a single Hash
    // positional (`type.new("a", b: "b")` -> `s.b == {b: "b"}`), preserving
    // the historical behavior the spec still tests.
    if let Some(kw_hash) = kw_args {
        if pos_args.is_empty() && !never_by_keyword {
            set_by_keyword(vm, globals, self_val, members, kw_hash)?;
            return Ok(Value::nil());
        } else {
            // pos + kwargs: kwargs become one extra positional Hash.
            let total = pos_args.len() + 1;
            if total > members.len() {
                return Err(MonorubyErr::argumenterr("struct size differs"));
            }
            let _ = kw_hash;
            let kw_val = kw_args_val.unwrap();
            for i in 0..members.len() {
                let val = if i < pos_args.len() {
                    pos_args.get(i).copied().unwrap_or(Value::nil())
                } else if i == pos_args.len() {
                    kw_val
                } else {
                    Value::nil()
                };
                self_val.set_struct_slot(i, val);
            }
            return Ok(Value::nil());
        }
    }

    if members.len() < pos_args.len() {
        return Err(MonorubyErr::argumenterr("struct size differs"));
    };
    // Slot-only storage (Phase 6): members live in the per-instance
    // `StructInner` slot vector and are NOT also kept as ivars. This is
    // why `Struct#instance_variables` returns `[]` and
    // `Struct#instance_variable_get(:@a)` returns nil even after
    // `S.new(1).a == 1`, matching CRuby's `RStruct` semantics.
    for i in 0..members.len() {
        let val = pos_args.get(i).copied().unwrap_or(Value::nil());
        self_val.set_struct_slot(i, val);
    }
    Ok(Value::nil())
}

/// The `keyword_init:` *class* was made with, or `nil`: its own, or that
/// of the class made by `Struct.new` it descends from (CRuby's
/// `struct_ivar_get`), as `/members` is looked up in `get_members`.
fn keyword_init_setting(store: &Store, mut class: Module) -> Value {
    loop {
        if let Some(v) = store.get_ivar(class.as_val(), IdentId::_KEYWORD_INIT) {
            return v;
        }
        match class.superclass() {
            Some(s) if s.id() != STRUCT_CLASS => class = s,
            _ => return Value::nil(),
        }
    }
}

/// Whether instances of `class_obj` are built by keyword (`Struct.new(...,
/// keyword_init: true)`, or a subclass of such a class). Fixed once the
/// class exists, so the JIT may bake it (`inline_class_new`).
pub(crate) fn struct_keyword_init(store: &Store, class_obj: Module) -> bool {
    keyword_init_setting(store, class_obj).as_bool()
}

///
/// The singleton `inspect` of a class made by `Struct.new`, and of its
/// subclasses: the class's name, and `(keyword_init: true)` after it for
/// a class built by keyword (CRuby's `rb_struct_s_inspect`). `to_s` and
/// `name` stay plain.
///
#[monoruby_builtin]
fn struct_class_inspect(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let name = super::module::module_to_s(vm, globals, lfp.self_val())?;
    if !struct_keyword_init(&globals.store, lfp.self_val().as_class()) {
        return Ok(name);
    }
    let mut inner = name.as_rstring_inner().clone();
    inner.extend_from_slice_checked(b"(keyword_init: true)")?;
    Ok(Value::string_from_inner(inner))
}

#[monoruby_builtin]
fn inspect(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_val = lfp.self_val();
    let store = &globals.store;
    let class_id = self_val.real_class(store).id();
    let open = match if store[class_id].get_name().is_some() {
        qualified_real_class_name(store, class_id)
    } else {
        None
    } {
        Some(name) => format!("#<struct {name}"),
        None => "#<struct".to_string(),
    };
    let recursive = recursive_struct_label(store, self_val);
    inspect_members(vm, globals, self_val, open, recursive)
}

/// `Struct#inspect` and `Data#inspect` (CRuby's `inspect_struct`):
/// `open`, then each member as `name=value` with the value through
/// `rb_inspect` — its own `#inspect`, dispatched — and `recursive` in
/// place of the whole when the value is reached again from one of its
/// own members.
pub(super) fn inspect_members(
    vm: &mut Executor,
    globals: &mut Globals,
    self_val: Value,
    open: String,
    recursive: String,
) -> Result<Value> {
    use crate::builtins::encoding::{InspectBuf, inspect_resenc, rb_inspect_in};
    let class_id = self_val.real_class(&globals.store).id();
    let members: Vec<IdentId> = get_members(&globals.store, globals.store[class_id].get_module())?
        .iter()
        .map(|m| m.try_symbol().unwrap())
        .collect();
    crate::value::exec_recursive(
        self_val.id(),
        || {
            let resenc = inspect_resenc(globals);
            let mut buf = InspectBuf::new("");
            buf.append_str(&globals.store, &open)?;
            for (i, name) in members.iter().enumerate() {
                buf.cat(if i == 0 { " " } else { ", " });
                buf.append_str(&globals.store, &member_label(&globals.store, *name))?;
                buf.cat("=");
                // Read when it is shown: a member's `#inspect` may have
                // assigned the ones after it.
                match self_val.try_struct().and_then(|s| s.try_get(i)) {
                    Some(v) => {
                        let s = rb_inspect_in(vm, globals, v, resenc)?;
                        buf.append(&globals.store, s.as_rstring_inner())?;
                    }
                    None => buf.cat("nil"),
                }
            }
            buf.cat(">");
            Ok(buf.into_value())
        },
        Value::string_sprintf(recursive),
    )
}

/// Render a `Struct` instance as `#inspect` does. Shared with the
/// Rust-level inspect (`RValue::inspect`), so a struct nested inside
/// another struct, a `Data`, an Array or a Hash renders as
/// `#<struct …>` instead of the default `#<S:0x…>` — and a struct that
/// contains itself renders CRuby's `#<struct S:...>` rather than
/// recursing forever.
///
/// Class name: the fully qualified path (`M::S`), bypassing any
/// user-defined `#name` so e.g. `def self.name; "x"; end` cannot affect
/// inspect (CRuby's `rb_struct_inspect` uses the `rb_class_real` path
/// for the same reason). An anonymous class — or any anonymous segment
/// of the path — drops the label entirely.
pub(crate) fn render_struct(
    store: &Store,
    val: Value,
    set: &mut std::collections::HashSet<u64>,
) -> Result<String> {
    // The real class: an `extend`ed struct's own class is a singleton,
    // which has no name — CRuby labels it with `rb_class_real`'s answer.
    let class_id = val.real_class(store).id();
    let class_name = if store[class_id].get_name().is_some() {
        qualified_real_class_name(store, class_id)
    } else {
        None
    };
    let mut inspect = String::from("#<struct");
    if let Some(name) = &class_name {
        inspect.push(' ');
        inspect.push_str(name);
    }
    let members = get_members(store, store[class_id].get_module())?;
    let slots = val.try_struct();
    let mut first = true;
    for (i, m) in members.iter().enumerate() {
        let name = m.try_symbol().unwrap();
        // Slot-based read: by Phase 3 the per-instance slot vec is the
        // canonical store. Fall back to the ivar (legacy) if the value
        // is somehow unsynced -- a paranoia net during the migration.
        let v = match slots.and_then(|s| s.try_get(i)) {
            Some(v) => v.inspect_inner(store, set),
            None => "nil".to_string(),
        };
        inspect.push_str(if first { " " } else { ", " });
        first = false;
        inspect.push_str(&format!("{}={v}", member_label(store, name)));
    }
    inspect.push('>');
    Ok(inspect)
}

/// A member's name as `inspect` shows it: bare when it could be a local
/// variable or a constant, as a Symbol literal otherwise (`:"a b"`,
/// `:c?`) — CRuby's `rb_is_local_id(id) || rb_is_const_id(id)`.
pub(super) fn member_label(store: &Store, name: IdentId) -> String {
    let s = name.get_name();
    let mut chars = s.chars();
    let plain = chars
        .next()
        .is_some_and(|c| c == '_' || c.is_alphabetic() || !c.is_ascii())
        && chars.all(|c| c == '_' || c.is_alphanumeric() || !c.is_ascii());
    if plain {
        s
    } else {
        Value::symbol(name).inspect(store)
    }
}

/// The label a self-referential `Struct` renders as: `#<struct S:...>`,
/// or `#<struct:...>` for an anonymous class.
pub(crate) fn recursive_struct_label(store: &Store, val: Value) -> String {
    let class_id = val.real_class(store).id();
    match if store[class_id].get_name().is_some() {
        qualified_real_class_name(store, class_id)
    } else {
        None
    } {
        Some(name) => format!("#<struct {name}:...>"),
        None => "#<struct:...>".to_string(),
    }
}

/// Returns the fully-qualified class name (`M::S`) by walking the
/// parent chain. Returns `None` if any ancestor (including the class
/// itself) is anonymous, matching CRuby's "drop class label entirely
/// if any segment is anonymous" rule for `Struct#inspect`.
pub(super) fn qualified_real_class_name(store: &Store, class_id: ClassId) -> Option<String> {
    let parents = store.get_parents(class_id);
    if parents.iter().any(|s| s.starts_with("#<")) {
        // `get_parents` renders anonymous segments as `#<Class:...>`.
        return None;
    }
    let v: Vec<String> = parents.into_iter().rev().collect();
    if v.is_empty() {
        None
    } else {
        Some(v.join("::"))
    }
}

/// Whether member-wise `==` of `lhs` and `rhs` can skip the recursion
/// guard: every pair is two immediates that `==` settles without a method
/// call (the same immediate, two Integers, two flonums), and no basic
/// operator has been redefined. Such a comparison never re-enters Ruby, so
/// it cannot reach this pair of structs again, and the guard's insert and
/// remove are most of the cost of comparing a small struct.
fn eq_needs_no_guard(globals: &Globals, lhs: &StructInner, rhs: &StructInner) -> bool {
    !globals.store.basic_op_redefined()
        && (0..lhs.len()).all(|i| {
            let (l, r) = (lhs.get(i), rhs.get(i));
            l.is_packed_value()
                && r.is_packed_value()
                && (l.id() == r.id()
                    || (l.is_fixnum() && r.is_fixnum())
                    || (l.is_flonum() && r.is_flonum()))
        })
}

///
/// Struct#==
/// - self == other -> bool
///
/// Recursive structures are handled via `exec_recursive_paired`: a
/// `(self_id, other_id)` pair already on the comparison stack returns
/// `true` (matching CRuby — recursive equal pairs are treated as equal
/// unless a difference is found elsewhere).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Struct/i/=3d=3d.html]
#[monoruby_builtin]
pub(super) fn eq(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    // A Struct equals itself without comparing a member, as in
    // `rb_struct_equal`.
    if self_val.id() == other.id() {
        return Ok(Value::bool(true));
    }
    // The *real* classes, as CRuby's `rb_obj_class` gives: an object
    // that has been `extend`ed carries a singleton class of its own, and
    // comparing those made two otherwise-identical extended structs
    // unequal.
    if self_val.real_class(&globals.store).id() != other.real_class(&globals.store).id() {
        return Ok(Value::bool(false));
    }
    let lhs_struct = match self_val.try_struct() {
        Some(s) => s,
        None => return Ok(Value::bool(false)),
    };
    let rhs_struct = match other.try_struct() {
        Some(s) => s,
        None => return Ok(Value::bool(false)),
    };
    if lhs_struct.len() != rhs_struct.len() {
        return Ok(Value::bool(false));
    }
    let len = lhs_struct.len();
    let body = |vm: &mut Executor, globals: &mut Globals| {
        let lhs_struct = self_val.try_struct().unwrap();
        let rhs_struct = other.try_struct().unwrap();
        for i in 0..len {
            let lhs = lhs_struct.get(i);
            let rhs = rhs_struct.get(i);
            // `rb_equal`: identical members are equal without a call,
            // otherwise the member's own `==`, never `!=`.
            if lhs.id() != rhs.id() && !vm.eq_values_bool(globals, lhs, rhs)? {
                return Ok(Value::bool(false));
            }
        }
        Ok(Value::bool(true))
    };
    if eq_needs_no_guard(globals, lhs_struct, rhs_struct) {
        return body(vm, globals);
    }
    crate::value::exec_recursive_paired(
        self_val.id(),
        other.id(),
        || body(vm, globals),
        Value::bool(true),
    )
}

///
/// Struct#eql?
/// - self.eql?(other) -> bool
///
/// Type-strict comparison: each pair of slots is compared with `eql?`
/// (so `1.eql?(1.0)` is false). Recursive structures use the same
/// `exec_recursive_paired` machinery as `==`.
#[monoruby_builtin]
pub(super) fn eql(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    let self_val = lfp.self_val();
    // A Struct equals itself without comparing a member, as in
    // `rb_struct_equal`.
    if self_val.id() == other.id() {
        return Ok(Value::bool(true));
    }
    // The *real* classes, as CRuby's `rb_obj_class` gives: an object
    // that has been `extend`ed carries a singleton class of its own, and
    // comparing those made two otherwise-identical extended structs
    // unequal.
    if self_val.real_class(&globals.store).id() != other.real_class(&globals.store).id() {
        return Ok(Value::bool(false));
    }
    let lhs_struct = match self_val.try_struct() {
        Some(s) => s,
        None => return Ok(Value::bool(false)),
    };
    let rhs_struct = match other.try_struct() {
        Some(s) => s,
        None => return Ok(Value::bool(false)),
    };
    if lhs_struct.len() != rhs_struct.len() {
        return Ok(Value::bool(false));
    }
    let len = lhs_struct.len();
    let body = |vm: &mut Executor, globals: &mut Globals| {
        let lhs_struct = self_val.try_struct().unwrap();
        let rhs_struct = other.try_struct().unwrap();
        for i in 0..len {
            let lhs = lhs_struct.get(i);
            let rhs = rhs_struct.get(i);
            if !lhs.eql(&rhs, vm, globals)? {
                return Ok(Value::bool(false));
            }
        }
        Ok(Value::bool(true))
    };
    // `eql?` of two immediates is a bit comparison (`Value::eql`), so an
    // all-immediate pair never re-enters Ruby; see `eq_needs_no_guard`.
    if (0..len).all(|i| lhs_struct.get(i).is_packed_value() && rhs_struct.get(i).is_packed_value())
    {
        return body(vm, globals);
    }
    crate::value::exec_recursive_paired(
        self_val.id(),
        other.id(),
        || body(vm, globals),
        Value::bool(true),
    )
}

///
/// Struct#hash
///
/// Order-dependent hash that includes the receiver's class so different
/// Struct subclasses with identical content do not collide. A member
/// that leads back to an enclosing struct hashes as 0 (`rb_hash`'s
/// outer-recursion guard).
#[monoruby_builtin]
pub(super) fn hash(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    use std::hash::Hasher;
    let self_val = lfp.self_val();
    // Keyed on the real class, so `#hash` agrees with `#eql?` for an
    // `extend`ed struct (whose own class is a singleton).
    let class_hash =
        (self_val.real_class(&globals.store).id().u32() as u64).wrapping_mul(0x100000001b3);
    let body = |vm: &mut Executor, globals: &mut Globals| {
        let mut hasher = crate::value::seeded_hasher();
        hasher.write_u64(class_hash);
        if let Some(s) = self_val.try_struct() {
            for i in 0..s.len() {
                let v = s.get(i);
                let h = v.hash_value(vm, globals)?;
                hasher.write_i64(h);
            }
        }
        Ok(Value::from_hash_digest(hasher.finish()))
    };
    // No guard of its own, as `rb_struct_hash` has none: the
    // outer-recursion collapse is around each member's hash
    // (`Value::hash_value`, `rb_hash`), so two structs that cycle at
    // different depths still hash the same.
    body(vm, globals)
}

#[monoruby_builtin]
pub(super) fn members(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // Walk the superclass chain: an instance of a `Class.new(SomeStruct)`
    // subclass has `/members` defined on the ancestor, not its own class.
    let class_obj = lfp.self_val().get_class_obj(globals);
    let members = get_members(&globals.store, class_obj)?;
    Ok(members_copy(members))
}

/// `Struct#__members`: the class's own `/members` Array, uncopied, for
/// `builtins/struct.rb`'s read-only lookups (`members.index(sym)`), which
/// would otherwise allocate a copy per call.
#[monoruby_builtin]
fn members_raw(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let class_obj = lfp.self_val().get_class_obj(globals);
    Ok(get_members(&globals.store, class_obj)?.into())
}

/// `Struct#size` / `#length`: the slot count, which is the member count.
#[monoruby_builtin]
fn size(_vm: &mut Executor, _globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::integer(lfp.self_val().as_struct().len() as i64))
}

///
/// `extern "C"` runtime helper for `FuncKind::StructWriter`. The
/// JIT-emitted wrapper for a Struct member writer calls this to do
/// the frozen-check + slot store. Returns `Some(val)` on success and
/// `None` (with the error stored on `vm`) on FrozenError. Mirrors the
/// shape of `set_instance_var_with_cache`.
pub(crate) extern "C" fn set_struct_slot_with_check(
    vm: &mut Executor,
    globals: &mut Globals,
    mut self_val: Value,
    val: Value,
    slot_index: u32,
) -> Option<Value> {
    if let Err(err) = self_val.ensure_not_frozen(&globals.store) {
        vm.set_error(err);
        return None;
    }
    self_val.set_struct_slot(slot_index as usize, val);
    Some(val)
}

///
/// Struct.keyword_init? -> true | false | nil
///
/// Whether the struct was created with `keyword_init: true`. Returns
/// `nil` if no `keyword_init:` was passed (or it was passed as `nil`),
/// `false` if it was passed as `false`, and `true` for any other truthy
/// value (`Struct.new(:x, keyword_init: 1).keyword_init? == true`).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Struct/s/keyword_init=3f.html]
#[monoruby_builtin]
fn keyword_init_p(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let v = keyword_init_setting(&globals.store, lfp.self_val().as_class());
    if v.is_nil() {
        Ok(Value::nil())
    } else if v == Value::bool(false) {
        Ok(Value::bool(false))
    } else {
        Ok(Value::bool(true))
    }
}

#[cfg(test)]
mod tests;
