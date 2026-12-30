use super::*;

//
// MatchData class
//

pub(super) fn init(globals: &mut Globals) {
    globals.define_builtin_class_under_obj("MatchData", MATCHDATA_CLASS, ObjTy::MATCHDATA);
    globals.store[MATCHDATA_CLASS].clear_alloc_func();
    // CRuby: `rb_undef_method(CLASS_OF(rb_cMatch), "allocate")` and
    // `"new"`. Both are undefined on the singleton class, so calling
    // either is a NoMethodError (`undefined method 'allocate' for class
    // MatchData`), `respond_to?` answers false and a subclass inherits
    // the undefinition.
    // (`Class#new` is not defined yet: no ancestry check.)
    let meta = globals.store.get_metaclass(MATCHDATA_CLASS).id();
    globals.add_empty_method(meta, IdentId::ALLOCATE, Visibility::Undefined);
    globals.add_empty_method(meta, IdentId::NEW, Visibility::Undefined);
    let init_copy_fid = globals.define_builtin(
        MATCHDATA_CLASS,
        builtin_sig("initialize_copy", MATCH_INITIALIZE_COPY_SIG).private(),
    );
    globals.store.add_replacing_initialize_copy(init_copy_fid);
    globals.define_builtin_func(MATCHDATA_CLASS, "captures", captures, 0);
    globals.define_builtin_func(MATCHDATA_CLASS, "to_a", to_a, 0);
    globals.define_builtin(MATCHDATA_CLASS, builtin_sig("[]", INDEX_SIG));
    globals.define_builtin(MATCHDATA_CLASS, builtin_sig("begin", MATCH_BEGIN_SIG));
    globals.define_builtin(MATCHDATA_CLASS, builtin_sig("end", MATCH_END_SIG));
    globals.define_builtin(
        MATCHDATA_CLASS,
        builtin_sig("named_captures", NAMED_CAPTURES_SIG),
    );
    globals.define_builtin(
        MATCHDATA_CLASS,
        builtin("size", size, 0).aliases(&["length"]),
    );
    globals.define_builtin_func(MATCHDATA_CLASS, "regexp", regexp_, 0);
    globals.define_builtin_func(MATCHDATA_CLASS, "string", string_, 0);
    globals.define_builtin_func(MATCHDATA_CLASS, "pre_match", pre_match, 0);
    globals.define_builtin_func(MATCHDATA_CLASS, "post_match", post_match, 0);
    globals.define_builtin(MATCHDATA_CLASS, builtin_sig("offset", OFFSET_SIG));
    globals.define_builtin_func(MATCHDATA_CLASS, "names", names, 0);
    globals.define_builtin(MATCHDATA_CLASS, builtin_sig("values_at", VALUES_AT_SIG));
    globals.define_builtin_func(MATCHDATA_CLASS, "deconstruct", deconstruct, 0);
    globals.define_builtin(MATCHDATA_CLASS, builtin_sig("match", MATCH__SIG));
    globals.define_builtin(
        MATCHDATA_CLASS,
        builtin_sig("match_length", MATCH_LENGTH_SIG),
    );
    globals.define_builtin(MATCHDATA_CLASS, builtin_sig("bytebegin", BYTEBEGIN_SIG));
    globals.define_builtin(MATCHDATA_CLASS, builtin_sig("byteend", BYTEEND_SIG));
    globals.define_builtin(MATCHDATA_CLASS, builtin_sig("byteoffset", BYTEOFFSET_SIG));
    globals.define_builtin(
        MATCHDATA_CLASS,
        builtin_sig("deconstruct_keys", DECONSTRUCT_KEYS_MD_SIG),
    );
    globals.define_builtin(
        MATCHDATA_CLASS,
        builtin_sig("==", EQ_SIG).aliases(&["eql?"]),
    );
    globals.define_builtin_func(MATCHDATA_CLASS, "hash", hash, 0);
    globals.define_builtin_func(MATCHDATA_CLASS, "inspect", inspect, 0);
    globals.define_builtin_func(MATCHDATA_CLASS, "to_s", to_s, 0);
}

///
/// ### MatchData#to_s
///
/// - to_s -> String
///
/// The whole match, in the subject's encoding (`rb_reg_last_match`).
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/to_s.html]
#[monoruby_builtin]
fn to_s(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(lfp
        .self_val()
        .as_match_data()
        .at_value(0)
        .unwrap_or_else(|| Value::string_from_str("")))
}

///
/// ### MatchData#inspect
///
/// - inspect -> String
///
/// CRuby's `match_inspect` (re.c). The rendering is built in a BINARY
/// buffer: a group's name is copied into it byte for byte
/// (`rb_str_buf_cat`), in whatever encoding the pattern is, and only the
/// captures go through `rb_str_inspect` and `rb_str_buf_append`'s
/// encoding negotiation. So `/(?<é>x)/.match("x").inspect` is a BINARY
/// string holding the name's two bytes, the rendering takes a
/// capture's encoding only when the capture shows non-ASCII, and a
/// non-ASCII capture after a non-ASCII name is
/// `Encoding::CompatibilityError`, as it is there (#1907).
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/inspect.html]
#[monoruby_builtin]
fn inspect(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let m = self_.as_match_data();
    // A substring-search match nobody has asked the Regexp of has none
    // in CRuby, and `match_inspect` shows it another way: the matched
    // text as it is, through `rb_sprintf`.
    if m.is_substring_match() {
        let mut buf = crate::builtins::encoding::InspectBuf::new("#<MatchData: ");
        if let Some(matched) = m.at_value(0) {
            let matched = matched.as_rstring_inner();
            if matched.encoding().is_ascii_compatible() {
                buf.append(&globals.store, matched)?;
            } else {
                // `rb_sprintf` reads a UTF-16 / UTF-32 string as the C
                // string its bytes make.
                if matched.as_bytes().contains(&0) {
                    return Err(MonorubyErr::argumenterr("string contains null byte"));
                }
                buf.cat_bytes(matched.as_bytes());
            }
        }
        buf.cat(">");
        return Ok(buf.into_value());
    }
    let re = m.regexp();
    let names: &[Vec<u8>] = match &re {
        Some(re) => re.capture_names(),
        None => &[],
    };
    let mut buf = crate::builtins::encoding::InspectBuf::new("#<MatchData");
    for i in 0..m.len() {
        buf.cat(" ");
        if i > 0 {
            // An unnamed group has an empty entry, and is shown by number.
            match names.get(i - 1).filter(|name| !name.is_empty()) {
                Some(name) => buf.cat_bytes(name),
                None => buf.cat(&i.to_string()),
            }
            buf.cat(":");
        }
        match m.at_value(i) {
            Some(capture) => {
                let piece =
                    crate::builtins::encoding::str_inspect(globals, capture.as_rstring_inner());
                buf.append(&globals.store, piece.as_rstring_inner())?;
            }
            None => buf.cat("nil"),
        }
    }
    buf.cat(">");
    Ok(buf.into_value())
}

///
/// ### MatchData#== / #eql?
///
/// Two MatchData are equal iff their target strings, patterns, and all
/// match positions are equal.
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/=3d=3d.html]
#[monoruby_builtin]
fn eq(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    other: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    if !matches!(other.unpack(), RV::Object(rv) if rv.ty() == ObjTy::MATCHDATA) {
        return Ok(Value::bool(false));
    }
    if self_.as_match_data().string_value().as_rstring_inner()
        != other.as_match_data().string_value().as_rstring_inner()
    {
        return Ok(Value::bool(false));
    }
    // CRuby compares `match_regexp` of both sides, which builds and
    // keeps the Regexp of a substring-search match.
    let re_eq = match (
        match_regexp(vm, globals, self_)?,
        match_regexp(vm, globals, other)?,
    ) {
        (Some(x), Some(y)) => super::regexp::reg_equal(&x, &y),
        (None, None) => true,
        _ => false,
    };
    let a = self_.as_match_data();
    let b = other.as_match_data();
    let pos_eq = a.len() == b.len() && (0..a.len()).all(|i| a.pos(i) == b.pos(i));
    Ok(Value::bool(re_eq && pos_eq))
}

///
/// ### MatchData#hash
///
/// CRuby's `match_hash`: the target string, the pattern (`match_regexp`,
/// so a substring-search match gets its Regexp here) and every match
/// position — what `==` compares.
#[monoruby_builtin]
fn hash(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    use std::hash::{Hash, Hasher};
    let self_ = lfp.self_val();
    let re = match_regexp(vm, globals, self_)?;
    let m = self_.as_match_data();
    let mut h = crate::value::seeded_hasher();
    m.string_value().as_rstring_inner().hash(&mut h);
    if let Some(re) = re {
        super::regexp::reg_hash(&re, &mut h);
    }
    m.len().hash(&mut h);
    for i in 0..m.len() {
        m.pos(i).hash(&mut h);
    }
    Ok(Value::from_hash_digest(h.finish()))
}

///
/// ### MatchData#initialize_copy
///
/// - initialize_copy(orig) -> self
///
/// CRuby's `match_init_copy`: after `rb_obj_init_copy`'s checks (the
/// receiver itself, a frozen receiver, another class), the receiver
/// becomes the match *orig* is: its subject, its Regexp and its
/// registers. `dup` and `clone` do not come here while the hooks are
/// the builtin ones: their shallow copy is that already
/// (`Store::add_replacing_initialize_copy`).
#[monoruby_builtin]
fn match_initialize_copy(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    orig: Value,
) -> Result<Value> {
    let mut self_ = lfp.self_val();
    if self_.id() == orig.id() {
        return Ok(self_);
    }
    self_.ensure_not_frozen(&globals.store)?;
    if orig.ty() != Some(ObjTy::MATCHDATA)
        || self_.real_class(globals).id() != orig.real_class(globals).id()
    {
        return Err(MonorubyErr::typeerr(
            "initialize_copy should take same class object",
        ));
    }
    let mut inner = orig.as_match_data().clone();
    // The copy is an object of the program's, never a `gsub` walk's.
    inner.set_walk_owned(false);
    *self_.as_match_data_mut() = inner;
    Ok(self_)
}

/// A capture-name argument (Symbol or String) as the string the regexp's
/// group names are compared against. A String is read as it is: it used to
/// be interned into a symbol first, which for a name the regexp does not
/// have meant one more symbol for every wrong name ever asked about.
pub(super) fn group_name_of(arg: Value) -> Option<Vec<u8>> {
    if let Some(sym) = arg.try_symbol() {
        return Some(sym.with_ident_name(|name, _| name.as_bytes().to_vec()));
    }
    let inner = arg.is_rstring_inner()?;
    Some(inner.as_bytes().to_vec())
}

/// `IndexError` for a group name the pattern does not have.
pub(super) fn undefined_group_name(name: &[u8]) -> MonorubyErr {
    MonorubyErr::indexerr(format!(
        "undefined group name reference: {}",
        String::from_utf8_lossy(name)
    ))
}

/// Resolve a `begin`/`end`/`offset`/`bytebegin`/`byteend`/`byteoffset`
/// argument to a non-negative capture index. Accepts Integer / String /
/// Symbol; for the latter two, looks up the named capture and returns
/// the *last* group index sharing that name (matching CRuby's "farthest
/// match" semantics for duplicated capture names). Out-of-range
/// integers and unknown names raise IndexError.
fn resolve_capture_index(
    vm: &mut Executor,
    globals: &mut Globals,
    m: &crate::value::rvalue::MatchDataInner,
    arg: Value,
) -> Result<usize> {
    if let Some(group_name) = group_name_of(arg) {
        if let Some(i) = m
            .regexp()
            .and_then(|r| r.get_group_members(&group_name).last().copied())
        {
            return Ok(i as usize);
        }
        return Err(undefined_group_name(&group_name));
    }
    let idx = arg.num2long(vm, globals)?;
    let len = m.len() as i64;
    // `begin`/`end`/`offset`/`byte*` reject negative indexes outright
    // (no wrap-around), matching CRuby's `match_array_subseq` rules.
    if idx < 0 || idx >= len {
        return Err(MonorubyErr::indexerr(format!(
            "index {idx} out of matches"
        )));
    }
    Ok(idx as usize)
}

///
/// ### MatchData#deconstruct_keys
///
/// - deconstruct_keys(keys) -> Hash
///
/// Returns a hash of named captures for pattern matching. With `nil`,
/// returns every named capture. With an Array of Symbols, CRuby's
/// all-or-nothing rule applies: if any requested key isn't a named
/// capture, returns `{}`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/deconstruct_keys.html]
#[monoruby_builtin]
fn deconstruct_keys_md(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let m = self_.as_match_data();
    let Some(re) = m.regexp() else {
        return Ok(Value::hash(RubyMap::default()));
    };
    let names = re.unique_capture_names();
    let val_for = |name: &[u8]| -> Value {
        re.get_group_members(name)
            .last()
            .and_then(|&i| m.at_value(i as usize))
            .unwrap_or_default()
    };
    let mut map = RubyMap::default();
    if arg.is_nil() {
        for &name in &names {
            let key = re.name_symbol(name);
            map.insert(key, val_for(name), vm, globals)?;
        }
    } else if arg.is_array_ty() {
        let arr = arg.as_array();
        // CRuby: more requested keys than named captures -> `{}`.
        if arr.len() > names.len() {
            return Ok(Value::hash(RubyMap::default()));
        }
        for key in arr.iter() {
            let Some(sym) = key.try_symbol() else {
                return Err(MonorubyErr::typeerr(format!(
                    "wrong argument type {} (expected Symbol)",
                    key.builtin_class_name(globals)
                ))
                .quoting(globals, *key));
            };
            let name = sym.with_ident_name(|name, _| name.as_bytes().to_vec());
            // Stop at the first key with no corresponding named
            // capture, returning what was collected so far.
            if !names.contains(&name.as_slice()) {
                break;
            }
            map.insert(*key, val_for(&name), vm, globals)?;
        }
    } else {
        return Err(MonorubyErr::typeerr(format!(
            "wrong argument type {} (expected Array)",
            arg.builtin_class_name(globals)
        ))
        .quoting(globals, arg));
    }
    Ok(Value::hash(map))
}

///
/// ### MatchData#bytebegin
///
/// - bytebegin(n) -> Integer | nil
///
/// Byte-based offset of the start of the nth match.
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/bytebegin.html]
#[monoruby_builtin]
fn bytebegin(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let m = self_.as_match_data();
    let idx = resolve_capture_index(vm, globals, &m, arg0)?;
    match m.pos(idx) {
        Some((start, _)) => Ok(Value::integer(start as i64)),
        None => Ok(Value::nil()),
    }
}

///
/// ### MatchData#byteend
///
/// - byteend(n) -> Integer | nil
///
/// Byte-based offset just past the end of the nth match.
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/byteend.html]
#[monoruby_builtin]
fn byteend(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let m = self_.as_match_data();
    let idx = resolve_capture_index(vm, globals, &m, arg0)?;
    match m.pos(idx) {
        Some((_, end)) => Ok(Value::integer(end as i64)),
        None => Ok(Value::nil()),
    }
}

///
/// ### MatchData#byteoffset
///
/// - byteoffset(n) -> [Integer, Integer] | [nil, nil]
///
/// Byte-based `[begin, end]` offsets of the nth match.
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/byteoffset.html]
#[monoruby_builtin]
fn byteoffset(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let m = self_.as_match_data();
    let idx = resolve_capture_index(vm, globals, &m, arg0)?;
    match m.pos(idx) {
        Some((s, e)) => Ok(Value::array_from_vec(vec![
            Value::integer(s as i64),
            Value::integer(e as i64),
        ])),
        None => Ok(Value::array_from_vec(vec![Value::nil(), Value::nil()])),
    }
}

///
/// ### MatchData#size
///
/// - size -> Integer
/// - length -> Integer
///
/// Number of captures including the whole match (index 0).
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/length.html]
#[monoruby_builtin]
fn size(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::integer(lfp.self_val().as_match_data().len() as i64))
}

///
/// ### MatchData#regexp
///
/// - regexp -> Regexp | nil
///
/// Returns the Regexp that produced this MatchData.
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/regexp.html]
#[monoruby_builtin]
fn regexp_(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    match match_regexp(vm, globals, lfp.self_val())? {
        Some(r) => Ok(r.as_val()),
        None => Ok(Value::nil()),
    }
}

/// CRuby's `match_regexp`: the Regexp of `md`. A substring-search match
/// has none until this is called; it is then built from the matched
/// text (`rb_reg_regcomp(rb_reg_quote(match[0]))`, in the text's own
/// encoding) and kept, so every later call answers the same object.
fn match_regexp(vm: &mut Executor, globals: &mut Globals, mut md: Value) -> Result<Option<Regexp>> {
    let m = md.as_match_data();
    if !m.is_substring_match() {
        return Ok(m.regexp());
    }
    let Some(matched) = m.at(0) else {
        return Ok(None);
    };
    let enc = m.string_value().as_rstring_inner().encoding();
    let escaped = RegexpInner::escape_in(matched, enc);
    // `rb_reg_quote` tags a 7-bit result US-ASCII.
    let enc = if enc.is_ascii_compatible() && escaped.is_ascii() {
        crate::value::Encoding::UsAscii
    } else {
        enc
    };
    let source = Value::string_from_inner(RStringInner::from_encoding(&escaped, enc));
    let inner = crate::builtins::regexp::regexp_inner_from_string(vm, globals, source, 0, None)?;
    let re = Value::regexp(inner).is_regex().unwrap();
    md.as_match_data_mut().set_regexp(re);
    Ok(Some(re))
}

///
/// ### MatchData#string
///
/// - string -> String
///
/// Returns the source string against which the match was performed.
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/string.html]
#[monoruby_builtin]
fn string_(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // CRuby returns a single frozen copy of the subject string, the same
    // object on every call. Our MatchData already holds an immutable
    // snapshot of the haystack, so freeze it in place and return it.
    let mut s = lfp.self_val().as_match_data().string_value();
    s.set_frozen();
    Ok(s)
}

///
/// ### MatchData#pre_match
///
/// - pre_match -> String
///
/// Returns the portion of the source string before the match.
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/pre_match.html]
#[monoruby_builtin]
fn pre_match(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // The result carries the source string's encoding (CRuby semantics);
    // `pre_match_value` returns a CoW substring of the haystack snapshot.
    Ok(lfp.self_val().as_match_data().pre_match_value())
}

///
/// ### MatchData#post_match
///
/// - post_match -> String
///
/// Returns the portion of the source string after the match.
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/post_match.html]
#[monoruby_builtin]
fn post_match(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    // The result carries the source string's encoding (CRuby semantics).
    Ok(lfp.self_val().as_match_data().post_match_value())
}

///
/// ### MatchData#offset
///
/// - offset(n) -> [Integer, Integer] | [nil, nil]
///
/// Character-based `[begin, end]` offsets of the nth match.
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/offset.html]
#[monoruby_builtin]
fn offset(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let mut self_ = lfp.self_val();
    let idx = resolve_capture_index(vm, globals, &self_.as_match_data(), arg0)?;
    match self_.as_match_data_mut().char_pos(idx) {
        Some((s, e)) => Ok(Value::array_from_vec(vec![
            Value::integer(s as i64),
            Value::integer(e as i64),
        ])),
        None => Ok(Value::array_from_vec(vec![Value::nil(), Value::nil()])),
    }
}

///
/// ### MatchData#names
///
/// - names -> [String]
///
/// Returns the names of named captures in the original Regexp.
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/names.html]
#[monoruby_builtin]
fn names(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let m = self_.as_match_data();
    // A name shared by several groups appears only once (== Regexp#names).
    Ok(match m.regexp() {
        Some(re) => Value::array_from_iter(
            re.unique_capture_names()
                .into_iter()
                .map(|n| re.name_string(n)),
        ),
        None => Value::array_empty(),
    })
}

/// The value of named capture `name`: the *last* group sharing that
/// name whose capture actually participated in the match (CRuby
/// "latest matched capture"); `None` if the name never matched.
fn last_matched_named(
    m: &crate::value::rvalue::MatchDataInner,
    capture_names: &[Vec<u8>],
    name: &[u8],
) -> Option<usize> {
    let mut result = None;
    for (i, n) in capture_names.iter().enumerate() {
        if n.as_slice() == name && m.at(i + 1).is_some() {
            result = Some(i + 1);
        }
    }
    result
}

///
/// ### MatchData#values_at
///
/// - values_at(*indices) -> [String | nil]
///
/// Returns captures at the given integer indices (nil for out-of-range).
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/values_at.html]
#[monoruby_builtin]
fn values_at(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let m = self_.as_match_data();
    // The captures accumulate in a rooted Array: each `at_value` is a fresh
    // String, and a later index's `to_int` may run a collection, which
    // would free the ones held in a Rust Vec.
    vm.with_temp_scope(|vm| {
        let res = Value::array_with_capacity(args.len());
        vm.temp_push(res);
        let mut res = res.as_array();
        for a in args.iter() {
            // Range argument: append the slice (out-of-range range
            // raises RangeError).
            if let Some(range) = a.is_range() {
                let len = m.len() as i64;
                let (start, slice_len) = match range_to_slice(vm, globals, range, len)? {
                    Some(v) => v,
                    None => {
                        let sep = if range.exclude_end() { "..." } else { ".." };
                        return Err(MonorubyErr::rangeerr(format!(
                            "{}{sep}{} out of range",
                            range.start().to_s(&globals.store),
                            range.end().to_s(&globals.store),
                        )));
                    }
                };
                let s = start as usize;
                let e = (s + slice_len as usize).min(m.len());
                for i in s..e {
                    res.push(
                        m.at_value(i)
                            .unwrap_or_default(),
                    );
                }
                // Pad with nil for positions past the end.
                let requested = (start + slice_len) as usize;
                for _ in e..requested {
                    res.push(Value::nil());
                }
                continue;
            }
            // Symbol/String: named-capture lookup.
            if let Some(group_name) = group_name_of(*a) {
                let i = m
                    .regexp()
                    .and_then(|r| r.get_group_members(&group_name).last().copied())
                    .map(|i| i as usize)
                    .ok_or_else(|| undefined_group_name(&group_name))?;
                res.push(
                    m.at_value(i)
                        .unwrap_or_else(Value::nil),
                );
                continue;
            }
            let idx = a.num2long(vm, globals)?;
            let idx = if idx >= 0 {
                idx as usize
            } else {
                let v = idx + m.len() as i64;
                if v < 0 {
                    res.push(Value::nil());
                    continue;
                }
                v as usize
            };
            if idx >= m.len() {
                res.push(Value::nil());
            } else {
                res.push(
                    m.at_value(idx)
                        .unwrap_or_default(),
                );
            }
        }
        Ok(res.as_val())
    })
}

///
/// ### MatchData#deconstruct
///
/// - deconstruct -> [String | nil]
///
/// Returns the captures (without the whole-match at index 0) for array
/// pattern matching.
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/deconstruct.html]
#[monoruby_builtin]
fn deconstruct(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::array_from_iter(
        lfp.self_val()
            .as_match_data()
            .captures_values()
            .skip(1)
            .map(|s| s.unwrap_or_default()),
    ))
}

///
/// ### MatchData#match
///
/// - match(n) -> String | nil
/// - match(name) -> String | nil
///
/// Returns the matched string for the given index or named capture.
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/match.html]
#[monoruby_builtin]
fn match_(
    _vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let m = self_.as_match_data();
    if let Some(idx) = arg.try_fixnum() {
        let idx = if idx >= 0 {
            idx as usize
        } else {
            let v = idx + m.len() as i64;
            if v < 0 { return Ok(Value::nil()); }
            v as usize
        };
        if idx >= m.len() {
            return Ok(Value::nil());
        }
        Ok(m.at_value(idx)
            .unwrap_or_default())
    } else if let Some(sym) = group_name_of(arg) {
        if let Some(i) = m
            .regexp()
            .map(|r| r.get_group_members(&sym))
            .and_then(|g| g.last().copied())
        {
            Ok(m.at_value(i as usize)
                .unwrap_or_default())
        } else {
            Err(undefined_group_name(&sym))
        }
    } else {
        Err(MonorubyErr::typeerr(format!(
            "no implicit conversion of {} into Integer",
            arg.builtin_class_name(globals)
        ))
        .quoting(globals, arg))
    }
}

///
/// ### MatchData#match_length
///
/// - match_length(n) -> Integer | nil
/// - match_length(name) -> Integer | nil
///
/// Character length of the nth / named match, or nil if the group
/// didn't match.
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/match_length.html]
#[monoruby_builtin]
fn match_length(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let m = self_.as_match_data();
    let idx = if let Some(idx) = arg.try_fixnum() {
        if idx >= 0 {
            idx as usize
        } else {
            let v = idx + m.len() as i64;
            if v < 0 { return Ok(Value::nil()); }
            v as usize
        }
    } else if let Some(sym) = group_name_of(arg) {
        if let Some(i) = m
            .regexp()
            .map(|r| r.get_group_members(&sym))
            .and_then(|g| g.last().copied())
        {
            i as usize
        } else {
            return Err(undefined_group_name(&sym));
        }
    } else {
        let _ = (vm, globals);
        return Err(MonorubyErr::typeerr("no implicit conversion into Integer"));
    };
    if idx >= m.len() {
        return Ok(Value::nil());
    }
    match m.at(idx) {
        Some(s) => Ok(Value::integer(
            String::from_utf8_lossy(s).chars().count() as i64,
        )),
        None => Ok(Value::nil()),
    }
}

///
/// ### MatchData#captures
///
/// - captures -> [String]
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/captures.html]
#[monoruby_builtin]
fn captures(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::array_from_iter(
        lfp.self_val()
            .as_match_data()
            .captures_values()
            .skip(1)
            .map(|s| s.unwrap_or_default()),
    ))
}

/// ### MatchData#to_a
///
/// - to_a -> [String]
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/to_a.html]
#[monoruby_builtin]
fn to_a(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(Value::array_from_iter(
        lfp.self_val()
            .as_match_data()
            .captures_values()
            .map(|s| s.unwrap_or_default()),
    ))
}

///
/// ### MatchData#[]
///
/// - self[n] -> String | nil
/// - self[name] -> String | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/=5b=5d.html]
#[monoruby_builtin]
fn index(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1_: Option<Value>,
) -> Result<Value> {
    let self_ = lfp.self_val();
    // `[start, length]` two-argument form returns a slice as Array
    // (`rb_ary_aref2` over the captures: both read with `NUM2LONG`).
    if let Some(arg1) = arg1_ {
        let start = arg0.num2long(vm, globals)?;
        let len = arg1.num2long(vm, globals)?;
        return Ok(slice_match_data(&self_.as_match_data(), start, len));
    }
    let m = self_.as_match_data();
    if let Some(idx) = arg0.try_fixnum() {
        let idx = if idx >= 0 {
            idx as usize
        } else {
            let idx = idx + m.len() as i64;
            if idx < 0 {
                return Ok(Value::nil());
            }
            idx as usize
        };
        if idx >= m.len() {
            return Ok(Value::nil());
        }
        Ok(m.at_value(idx as usize).unwrap_or_default())
    } else if let Some(range) = arg0.is_range() {
        // `[start..end]` / `[start...]` / `[..end]` slicing.
        let len = m.len() as i64;
        let (start, slice_len) = match range_to_slice(vm, globals, range, len)? {
            Some(v) => v,
            None => return Ok(Value::nil()),
        };
        Ok(slice_match_data(&m, start, slice_len))
    } else if let Some(sym) = arg0.try_symbol()
        && let Some(r) = m.regexp()
        && let Some(members) =
            Some(sym.with_ident_name(|name, _| r.get_group_members(name.as_bytes())))
        && !members.is_empty()
    {
        // `m[:name]`, the common form: look the name up in place rather
        // than copying it out of the identifier table first.
        Ok(last_matched_member(&m, members))
    } else if let Some(sym) = group_name_of(arg0) {
        let members = m
            .regexp()
            .map(|r| r.get_group_members(&sym))
            .unwrap_or_default();
        if members.is_empty() {
            return Err(undefined_group_name(&sym));
        }
        Ok(last_matched_member(&m, members))
    } else {
        // Anything else is an index, read as `Array#[]` reads one.
        let idx = arg0.num2long(vm, globals)?;
        let m = self_.as_match_data();
        let len = m.len() as i64;
        let idx = if idx < 0 { idx + len } else { idx };
        if idx < 0 || idx >= len {
            return Ok(Value::nil());
        }
        Ok(m.at_value(idx as usize).unwrap_or_default())
    }
}

/// Among groups sharing a name, the last one that actually matched (CRuby
/// semantics); nil if none matched.
fn last_matched_member(m: &crate::value::rvalue::MatchDataInner, members: Vec<i32>) -> Value {
    let mut result = Value::nil();
    for i in members {
        if let Some(s) = m.at_value(i as usize) {
            result = s;
        }
    }
    result
}

/// Slice `[start, length]` semantics over a MatchData. `start` may be
/// negative (counts from end). Returns `nil` for out-of-range start.
/// Out-of-range tail is silently truncated.
fn slice_match_data(
    m: &crate::value::rvalue::MatchDataInner,
    start: i64,
    length: i64,
) -> Value {
    let len = m.len() as i64;
    let s = if start < 0 { start + len } else { start };
    if s < 0 || s > len || length < 0 {
        return Value::nil();
    }
    let s = s as usize;
    let e = (s + length as usize).min(m.len());
    let mut out = Vec::with_capacity(e - s);
    for i in s..e {
        out.push(
            m.at_value(i)
                .unwrap_or_default(),
        );
    }
    Value::array_from_vec(out)
}

/// Convert a `Range` of integers (possibly with nil endpoints for
/// beginningless / endless) into a `(start, length)` pair suitable
/// for `slice_match_data`. Returns `None` when the start exceeds the
/// match-array length (CRuby returns `nil` in that case).
///
/// The ends are read as `rb_range_beg_len` reads them, with NUM2LONG: a
/// Float end truncates (`m[1.9..]` is `m[1..]`), and one that is no
/// number is a TypeError.
fn range_to_slice(
    vm: &mut Executor,
    globals: &mut Globals,
    range: &crate::value::rvalue::RangeInner,
    len: i64,
) -> Result<Option<(i64, i64)>> {
    let start_v = range.start();
    let end_v = range.end();
    let start = if start_v.is_nil() {
        0
    } else {
        start_v.num2long(vm, globals)?
    };
    let end = if end_v.is_nil() {
        None
    } else {
        Some(end_v.num2long(vm, globals)?)
    };
    let start = if start < 0 { start + len } else { start };
    if start < 0 || start > len {
        return Ok(None);
    }
    let end = match end {
        None => len,
        Some(v) => {
            let v = if v < 0 { v + len } else { v };
            if range.exclude_end() { v } else { v + 1 }
        }
    };
    let length = (end.max(start) - start).max(0);
    Ok(Some((start, length)))
}

///
/// ### MatchData#begin
///
/// - begin(n) -> Integer | nil
///
/// Returns the offset of the start of the nth match.
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/begin.html]
#[monoruby_builtin]
fn match_begin(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let mut self_ = lfp.self_val();
    let idx = resolve_capture_index(vm, globals, &self_.as_match_data(), arg0)?;
    match self_.as_match_data_mut().char_pos(idx) {
        Some((start, _)) => Ok(Value::integer(start as i64)),
        None => Ok(Value::nil()),
    }
}

///
/// ### MatchData#end
///
/// - end(n) -> Integer | nil
///
/// Returns the offset of the character just past the end of the nth match.
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/end.html]
#[monoruby_builtin]
fn match_end(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let mut self_ = lfp.self_val();
    let idx = resolve_capture_index(vm, globals, &self_.as_match_data(), arg0)?;
    match self_.as_match_data_mut().char_pos(idx) {
        Some((_, end)) => Ok(Value::integer(end as i64)),
        None => Ok(Value::nil()),
    }
}

///
/// ### MatchData#named_captures
///
/// - named_captures -> Hash
///
/// Returns a Hash of named captures.
///
/// [https://docs.ruby-lang.org/ja/latest/method/MatchData/i/named_captures.html]
#[monoruby_builtin]
fn named_captures(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Option<Value>,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let m = self_.as_match_data();
    let Some(re) = m.regexp() else {
        return Ok(Value::hash(RubyMap::default()));
    };
    let names = re.capture_names();
    // `named_captures(symbolize_names: true)` -> Symbol keys.
    let symbolize = arg0
        .and_then(|h| h.try_hash_ty())
        .and_then(|h| h.get(Value::symbol_from_str("symbolize_names"), vm, globals).ok().flatten())
        .map(|v| v.as_bool())
        .unwrap_or(false);
    let mut map = RubyMap::default();
    for name in re.unique_capture_names() {
        let key = if symbolize {
            re.name_symbol(name)
        } else {
            re.name_string(name)
        };
        let val = last_matched_named(&m, names, name)
            .and_then(|i| m.at_value(i))
            .unwrap_or_default();
        // `rb_hash_aset`: a String name goes in as its frozen copy.
        map.insert(key.frozen_hash_key(&globals.store), val, vm, globals)?;
    }
    Ok(Value::hash(map))
}

#[cfg(test)]
mod tests;
