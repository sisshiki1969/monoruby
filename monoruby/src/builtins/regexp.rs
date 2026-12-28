use super::*;

//
// Regexp class
//

pub(crate) fn init(globals: &mut Globals) {
    globals.define_builtin_class_under_obj("Regexp", REGEXP_CLASS, ObjTy::REGEXP);
    globals.define_builtin(
        REGEXP_CLASS,
        builtin_sig("new", REGEXP_NEW_SIG)
            .aliases(&["compile"])
            .class_method(),
    );
    globals.define_builtin(
        REGEXP_CLASS,
        builtin_sig("escape", REGEXP_ESCAPE_SIG)
            .aliases(&["quote"])
            .class_method(),
    );
    globals.define_builtin(
        REGEXP_CLASS,
        builtin_sig("union", REGEXP_UNION_SIG).class_method(),
    );
    globals.define_builtin(
        REGEXP_CLASS,
        builtin_sig("last_match", REGEXP_LAST_MATCH_SIG).class_method(),
    );
    globals.define_builtin(
        REGEXP_CLASS,
        builtin_sig("try_convert", REGEXP_TRY_CONVERT_SIG).class_method(),
    );
    globals.define_builtin(
        REGEXP_CLASS,
        builtin_sig("linear_time?", REGEXP_LINEAR_TIME_P_SIG).class_method(),
    );
    // Regexp::TimeoutError < RegexpError — raised when a match runs past
    // `Regexp.timeout` / `Regexp.new(timeout:)`. Registered here rather
    // than with the other exception classes because `exception::init`
    // runs before `Regexp` itself exists, and this one is named under
    // it (#1423).
    let regexp_error = globals.store.get_module(REGEX_ERROR_CLASS);
    let timeout_error = globals.store.define_builtin_class(
        "TimeoutError",
        REGEX_TIMEOUT_ERROR_CLASS,
        Some(regexp_error),
        REGEXP_CLASS,
        ObjTy::EXCEPTION,
    );
    globals.store.get_metaclass(REGEX_TIMEOUT_ERROR_CLASS);
    // Naming it under Regexp sets the class's *name*; the constant that
    // `Regexp::TimeoutError` resolves has to be set as well.
    globals.set_constant_by_str(REGEXP_CLASS, "TimeoutError", timeout_error.get());
    globals.define_builtin_class_func(REGEXP_CLASS, "timeout", regexp_timeout_get, 0);
    globals.define_builtin(
        REGEXP_CLASS,
        builtin_sig("timeout=", REGEXP_TIMEOUT_SET_SIG).class_method(),
    );
    globals.define_builtin(REGEXP_CLASS, builtin_sig("=~", REGEXP_MATCH_SIG));
    globals.define_builtin_func(REGEXP_CLASS, "~", regexp_tilde, 0);
    globals.define_builtin(REGEXP_CLASS, builtin_sig("===", TEQ_SIG));
    globals.define_builtin(
        REGEXP_CLASS,
        builtin_sig("==", REGEXP_EQ_SIG).aliases(&["eql?"]),
    );
    globals.define_builtin_func(REGEXP_CLASS, "hash", regexp_hash, 0);
    globals.define_builtin_func(REGEXP_CLASS, "source", source, 0);
    globals.define_builtin_func(REGEXP_CLASS, "to_s", to_s, 0);
    globals.define_builtin_func(REGEXP_CLASS, "inspect", inspect, 0);
    globals.define_builtin_func(REGEXP_CLASS, "options", options, 0);
    globals.define_builtin_func(REGEXP_CLASS, "casefold?", casefold_p, 0);
    globals.define_builtin_func(REGEXP_CLASS, "encoding", encoding, 0);
    globals.define_builtin_func(REGEXP_CLASS, "fixed_encoding?", fixed_encoding_p, 0);
    globals.define_builtin_func(REGEXP_CLASS, "named_captures", named_captures, 0);
    let predicate = builtin_sig("match?", MATCH__SIG);
    #[cfg(target_arch = "x86_64")]
    let predicate = predicate.inline(inline_gen2!(regexp_match_p_gen));
    globals.define_builtin(REGEXP_CLASS, predicate);
    globals.define_builtin(REGEXP_CLASS, builtin_sig("match", RMATCH_SIG));
    globals.define_builtin_func(REGEXP_CLASS, "names", names, 0);
    globals.define_builtin_func(REGEXP_CLASS, "timeout", regexp_inst_timeout, 0);
    // `Regexp#initialize` is a private method that always raises:
    // - `FrozenError` if the receiver is frozen (literals are frozen);
    // - `TypeError` otherwise (CRuby treats every monoruby Regexp as
    //   "already initialized" since `Regexp.new` is the sole entry
    //   point and produces a fully-built instance).
    let init_id = globals.define_builtin(
        REGEXP_CLASS,
        builtin_sig("initialize", REGEXP_INITIALIZE_SIG).private(),
    );
    let _ = init_id;
    let init_copy_fid = globals.define_builtin(
        REGEXP_CLASS,
        builtin_sig("initialize_copy", REGEXP_INITIALIZE_COPY_SIG).private(),
    );
    globals.store.add_replacing_initialize_copy(init_copy_fid);
    globals.store[REGEXP_CLASS].set_alloc_func(regexp_alloc_func);
}

///
/// ### Regexp#names
///
/// - names -> [String]
///
/// Returns the names of named captures declared in the pattern.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Regexp/i/names.html]
#[monoruby_builtin]
fn names(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let re = self_.as_regexp_inner();
    re.check()?;
    // A name is spelled in the pattern's encoding (in a UTF-16 regexp
    // it is the UTF-16 bytes), and CRuby hands it back as it is.
    Ok(Value::array_from_iter(
        re.unique_capture_names()
            .into_iter()
            .map(|n| re.name_string(n)),
    ))
}

// Class methods

/// Allocator for `Regexp` and its subclasses. The result is
/// uninitialized: `initialize` or `initialize_copy` gives it its pattern,
/// and until then what reads one raises (`RegexpInner::check`).
pub(crate) extern "C" fn regexp_alloc_func(class_id: ClassId, _: &mut Globals) -> Value {
    Value::regexp_with_class(RegexpInner::uninitialized(), class_id)
}

/// Private `Regexp#initialize`. On a freshly-`allocate`d (uninitialized)
/// receiver — the path taken by `SubclassOfRegexp.new` and an explicit
/// `super` from an overridden `#initialize` — it compiles the source and
/// fills in the instance. Re-initialising an already-built regexp is
/// rejected: `FrozenError` for a frozen literal, otherwise `TypeError`
/// "already initialized regexp" (matches CRuby).
#[monoruby_builtin]
fn regexp_initialize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
    #[kw] timeout: Option<Value>,
) -> Result<Value> {
    let mut self_ = lfp.self_val();
    if self_.is_frozen() {
        return Err(MonorubyErr::cant_modify_frozen(&globals.store, self_));
    }
    if self_.as_regexp_inner().initialized() {
        return Err(MonorubyErr::typeerr("already initialized regexp"));
    }
    // Root the receiver and the source/option args across the allocating
    // build below: this runs from `super` in an overridden `#initialize`,
    // whose frame slots aren't otherwise reachable by the GC here.
    let temp = vm.temp_len();
    vm.temp_push(self_);
    vm.temp_push(arg0);
    if let Some(a1) = arg1 {
        vm.temp_push(a1);
    }
    // The `timeout:` keyword is read (and rejected) before the source
    // is compiled, as CRuby does.
    let nanos = timeout_arg(vm, globals, timeout.unwrap_or_default())?;
    let inner = build_regexp_inner(vm, globals, arg0, arg1)?;
    vm.flush_compile_warnings(globals);
    *self_.as_regexp_inner_mut() = inner;
    store_regexp_timeout(globals, self_, nanos)?;
    vm.temp_clear(temp);
    Ok(Value::nil())
}

///
/// ### Regexp#initialize_copy
///
/// - initialize_copy(orig) -> self
///
/// What fills a copy: `dup` / `clone` hand the copy hooks an
/// uninitialized Regexp (`kernel::blank_before_copy_hooks`). As
/// `initialize`, it fills a Regexp once.
#[monoruby_builtin]
fn regexp_initialize_copy(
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
    let from = match orig.is_regex() {
        Some(re) if self_.real_class(globals).id() == orig.real_class(globals).id() => re,
        _ => {
            return Err(MonorubyErr::typeerr(
                "initialize_copy should take same class object",
            ));
        }
    };
    from.check()?;
    if self_.as_regexp_inner().initialized() {
        return Err(MonorubyErr::typeerr("already initialized regexp"));
    }
    *self_.as_regexp_inner_mut() = RegexpInner::clone(&from);
    Ok(self_)
}

///
/// ### Regexp.new
/// - new(string, option=nil, [NOT SUPPORTED] code=nil) -> Regexp
/// - compile(string, option=nil, [NOT SUPPORTED] code=nil) -> Regexp
///
/// [https://docs.ruby-lang.org/ja/latest/method/Regexp/s/compile.html]
#[monoruby_builtin]
fn regexp_new(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
    #[kw] timeout: Option<Value>,
) -> Result<Value> {
    let class_id = lfp.self_val().as_class_id();
    // The `timeout:` keyword is read (and rejected) before the source is
    // compiled, as CRuby does.
    let nanos = timeout_arg(vm, globals, timeout.unwrap_or_default())?;
    if class_id == REGEXP_CLASS {
        // Fast path for the base class: build directly.
        let inner = build_regexp_inner(vm, globals, arg0, arg1)?;
        // Surface Onigmo compile-time diagnostics right away, like
        // CRuby's rb_warn during Regexp.new.
        vm.flush_compile_warnings(globals);
        let re = Value::regexp(inner);
        store_regexp_timeout(globals, re, nanos)?;
        return Ok(re);
    }
    // A subclass: allocate an instance of it, then initialize. Root the
    // fresh instance across the construction below, which allocates (and
    // may GC) before the instance is reachable from the Ruby stack.
    let mut obj = regexp_alloc_func(class_id, globals);
    let temp = vm.temp_len();
    vm.temp_push(obj);
    let init_fid = vm.find_method(globals, obj, IdentId::INITIALIZE, true)?;
    if globals.store[init_fid].is_iseq().is_some() {
        // The subclass overrides `#initialize` (a Ruby method): run it so
        // its `super` reaches `Regexp#initialize` and its own body (e.g.
        // `@args = args`) executes.
        let args: Vec<Value> = match arg1 {
            Some(opt) => vec![arg0, opt],
            None => vec![arg0],
        };
        let kw = match timeout.filter(|v| !v.is_nil()) {
            Some(t) => {
                let mut map = RubyMap::default();
                map.insert(Value::symbol(IdentId::get_id(TIMEOUT_KW)), t, vm, globals)?;
                Some(Hashmap::new(Value::hash(map)))
            }
            None => None,
        };
        vm.invoke_func_inner(globals, init_fid, obj, &args, None, kw)?;
    } else {
        // Inherited `Regexp#initialize`: build the data directly into the
        // freshly-allocated instance.
        let inner = build_regexp_inner(vm, globals, arg0, arg1)?;
        vm.flush_compile_warnings(globals);
        *obj.as_regexp_inner_mut() = inner;
        store_regexp_timeout(globals, obj, nanos)?;
    }
    vm.temp_clear(temp);
    Ok(obj)
}

/// The flag letters CRuby's `rb_reg_desc` appends to a rendered
/// source, in its order (`/\x81/mix`). `n` is left out: the only
/// caller skips a `NOENCODING` source entirely.
fn option_letters(option: u32) -> String {
    let mut res = String::new();
    if option & naraku_regex::ONIG_OPTION_MULTILINE != 0 {
        res.push('m');
    }
    if option & naraku_regex::ONIG_OPTION_IGNORECASE != 0 {
        res.push('i');
    }
    if option & naraku_regex::ONIG_OPTION_EXTEND != 0 {
        res.push('x');
    }
    res
}

/// CRuby's `rb_reg_preprocess` walks the source in the encoding it is
/// tagged with and refuses it as soon as the bytes spell no character
/// there: `Regexp.new("a\xA4".force_encoding("EUC-JP"))` raises
/// `RegexpError: invalid multibyte character: /a\xA4/`, whatever
/// Onigmo would later have said about the truncated lead byte.
///
/// Two sources are exempt. A BINARY one has a character per byte, so
/// it can never be broken; and a `NOENCODING` (`/…/n`) one is read as
/// bytes rather than in its tag's encoding — CRuby refuses that with a
/// different complaint ("/.../n has a non escaped non ASCII character
/// in non ASCII-8BIT script"), which monoruby does not raise yet, so
/// leave that case as it stands instead of answering it with this one.
///
/// The walk skips comments unread, so a source broken only inside an
/// extended-mode `# …` line or a `(?#…)` passes (`(?x)# \xE3\x81\x82`
/// in US-ASCII); an escape the walk refuses before it reaches the
/// broken byte is reported as that refusal.
pub(super) fn check_regexp_source_valid(source: &RStringInner, option: u32) -> Result<()> {
    if option & RegexpInner::NOENCODING != 0
        || source.encoding() == crate::value::Encoding::Ascii8
        || source.is_valid_encoding()
    {
        return Ok(());
    }
    let msg = if source.encoding().is_ascii_compatible() {
        match crate::value::rvalue::regexp::reg_preprocess(
            source.as_bytes(),
            source.encoding(),
            option & naraku_regex::ONIG_OPTION_EXTEND != 0,
        ) {
            Ok(_) => return Ok(()),
            Err(msg) => msg,
        }
    } else {
        "invalid multibyte character"
    };
    Err(MonorubyErr::regexerr(format!(
        "{msg}: /{}/{}",
        super::string::regexp_source_desc(source),
        option_letters(option)
    )))
}

/// [`check_regexp_source_valid`] for a caller that holds the source as
/// loose bytes rather than as a `String` object — `Marshal.load`,
/// which rebuilds a Regexp straight from a `/` payload.
pub(super) fn check_regexp_source_bytes_valid(
    bytes: &[u8],
    encoding: crate::value::Encoding,
    option: u32,
) -> Result<()> {
    check_regexp_source_valid(&RStringInner::from_encoding(bytes, encoding), option)
}

/// A regexp source as an error message renders it: a character the
/// default internal / external encoding shows stands for itself, and
/// any other is escaped by value (`/é/` in UTF-8 under a UTF-8 locale,
/// `/\u00E9/` under `C`, `/\x{A4A2}/` in EUC-JP). The message is
/// UTF-8, so only a UTF-8 source is ever shown raw.
fn regexp_source_desc_in_message(bytes: &[u8], enc: crate::value::Encoding) -> String {
    String::from_utf8_lossy(&super::string::regexp_source_desc_bytes(
        bytes,
        enc,
        Some(crate::value::rvalue::regexp::message_resenc()),
    ))
    .into_owned()
}

/// `rb_reg_preprocess`'s refusals of a regexp source read in `enc`
/// ([`reg_preprocess`](crate::value::rvalue::regexp::reg_preprocess)):
/// an escaped byte above `0x7F` has to spell, together with the byte
/// escapes right after it (`\xHH`, `\OOO`, `\cX`, `\M-X`, … in any mix),
/// one character of `enc` — "too short escaped multibyte character"
/// when the escapes run out first, "invalid multibyte escape" when they
/// spell none — and the `\u` escapes have to be well formed and agree
/// with the rest of the source. Raised as CRuby words it, with the
/// source and `option`'s letters (`/\xA4/i`). UTF-16 / UTF-32 sources
/// are not walked: they spell their escapes in code units.
///
/// Answers the encoding the content pins (see
/// [`reg_content_fixed_encoding`](crate::value::rvalue::regexp::reg_content_fixed_encoding)).
pub(crate) fn check_regexp_preprocess(
    bytes: &[u8],
    enc: crate::value::Encoding,
    option: u32,
) -> Result<Option<crate::value::Encoding>> {
    Ok(match regexp_preprocess_checked(bytes, enc, option)? {
        Some(pre) => pre.fixed,
        None => Some(enc),
    })
}

/// [`check_regexp_preprocess`], handing back the walk itself (`None`
/// for a UTF-16 / UTF-32 source, which is not walked).
fn regexp_preprocess_checked(
    bytes: &[u8],
    enc: crate::value::Encoding,
    option: u32,
) -> Result<Option<crate::value::rvalue::regexp::RegPreprocessed>> {
    if enc.is_wide() {
        return Ok(None);
    }
    let extended = option & naraku_regex::ONIG_OPTION_EXTEND != 0;
    match crate::value::rvalue::regexp::reg_preprocess(bytes, enc, extended) {
        Ok(pre) => Ok(Some(pre)),
        Err(msg) => Err(MonorubyErr::regexerr(format!(
            "{msg}: /{}/{}",
            regexp_source_desc_in_message(bytes, enc),
            option_letters(option)
        ))),
    }
}

/// Parse `Regexp.new`/`#initialize` arguments (source + optional option)
/// into a fully-built `RegexpInner`.
fn build_regexp_inner(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<RegexpInner> {
    // When given an existing Regexp, carry over both source and
    // options so `Regexp.new(/abc/i) == /abc/i`. CRuby's `rb_reg_init`
    // copies the source verbatim and inherits the options unless the
    // caller passes an explicit second argument. We also forward the
    // existing regex's declared encoding so the new copy renders
    // the same `Regexp#encoding` even though we re-parse the source.
    // When the source is a Regexp, also forward the kcode bits
    // derived from its declared encoding so that `Regexp.new(/abc/u)`
    // ends up with `encoding == UTF-8` and `fixed_encoding? == true`.
    // `raw_option()` doesn't carry KCODE/NOENCODING/FIXEDENCODING
    // bits (those live in `RegexpInner`, not in Onigmo's option word).
    // The flags a Regexp source carries over. Settle them before the
    // source string is taken: CRuby's `rb_reg_initialize_m` reads the
    // options first, and the broken-source check below renders the
    // offending pattern with them (`/\x81/i`).
    let (default_option, default_kcode) = if let Some(re) = arg0.is_regex() {
        re.check()?;
        let kc = if re.fixed_encoding() {
            kcode_from_encoding(re.declared_encoding())
        } else {
            None
        };
        let mut opt = re.raw_option();
        if let Some(bits) = kc {
            opt |= bits;
        }
        (Some(opt), kc)
    } else {
        (None, None)
    };
    let option_provided = arg1.is_some_and(|v| !v.is_nil());
    if arg0.is_regex().is_some() && option_provided {
        // CRuby emits "warning: flags ignored" (without raising) when
        // a Regexp arg is combined with explicit options. The original
        // regex's flags are preserved.
        warn_flags_ignored(vm, globals);
    }
    let option = if let Some(option) = arg1 {
        if option.is_nil() {
            default_option.unwrap_or(naraku_regex::ONIG_OPTION_NONE)
        } else if arg0.is_regex().is_some() {
            // Flags ignored; use the source regex's options unchanged.
            default_option.unwrap_or(naraku_regex::ONIG_OPTION_NONE)
        } else if let Some(option) = option.try_fixnum() {
            option as i32 as u32
        } else if let Some(s) = option.is_str() {
            parse_option_string(s)?
        } else if option == Value::bool(false) {
            naraku_regex::ONIG_OPTION_NONE
        } else if option == Value::bool(true) {
            naraku_regex::ONIG_OPTION_IGNORECASE
        } else {
            warn_unexpected_regexp_option(vm, globals, option);
            naraku_regex::ONIG_OPTION_IGNORECASE
        }
    } else {
        default_option.unwrap_or(naraku_regex::ONIG_OPTION_NONE)
    };
    if arg0.is_regex().is_none() {
        return regexp_inner_from_string(vm, globals, arg0, option, default_kcode);
    }
    let re = arg0.is_regex().unwrap();
    let (string, source_encoding, source_bytes) = (
        re.as_str().to_string(),
        Some(re.declared_encoding()),
        // Preserve the original Regexp's source verbatim.
        Some(re.source_bytes().to_vec()),
    );
    regexp_inner_from_parts(string, source_encoding, source_bytes, option, default_kcode)
}

/// `Regexp.new(string, option)` — and `get_pat`, which is how a String
/// handed to `String#match` / `#index` / `#byteindex` becomes a
/// pattern: the string is compiled as a regexp source in its own
/// encoding, whatever that encoding is.
pub(crate) fn regexp_inner_from_string(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Value,
    option: u32,
    default_kcode: Option<u32>,
) -> Result<RegexpInner> {
    let enc = arg0.is_rstring_inner().map(|r| r.encoding());
    regexp_inner_from_string_(vm, globals, arg0, option, default_kcode).map_err(|mut err| {
        // `rb_enc_reg_error_desc` tags the message with the source's
        // encoding (#2254) — not a UTF-16 / UTF-32 one, which the
        // ASCII text here would not be valid in.
        if let Some(enc) = enc
            && err.kind == MonorubyErrKind::Regex
            && enc != crate::value::Encoding::UTF8
            && enc.is_ascii_compatible()
            && err.raw_message.is_none()
        {
            err.raw_message = Some((err.message.as_bytes().to_vec(), enc));
        }
        err
    })
}

fn regexp_inner_from_string_(
    vm: &mut Executor,
    globals: &mut Globals,
    arg0: Value,
    option: u32,
    default_kcode: Option<u32>,
) -> Result<RegexpInner> {
    // The matching engine needs a UTF-8 view, so escape non-UTF-8
    // bytes (`coerce_to_string`), but keep the *raw* bytes for
    // `Regexp#source` so a Shift_JIS/EUC-JP/binary source survives.
    let (raw, enc) = match arg0.is_rstring_inner() {
        Some(r) => {
            check_regexp_source_valid(&r, option)?;
            // `/…/n` reads its source as bytes, so a non-ASCII character
            // written raw in any source but a BINARY one — and every
            // character of a UTF-16 / UTF-32 source — is refused
            // (`unescape_nonascii`); the `\xHH` form is how such a byte
            // is spelled there.
            if option & RegexpInner::NOENCODING != 0
                && r.encoding() != crate::value::Encoding::Ascii8
                && (!r.encoding().is_ascii_compatible() || !r.is_ascii_only())
            {
                return Err(MonorubyErr::regexerr(format!(
                    "/.../n has a non escaped non ASCII character in non ASCII-8BIT script: /{}/",
                    regexp_source_desc_in_message(r.as_bytes(), r.encoding())
                )));
            }
            (Some(r.as_bytes().to_vec()), r.encoding())
        }
        None => (None, crate::value::Encoding::UTF8),
    };
    let s = arg0.coerce_to_string(vm, globals)?;
    regexp_inner_from_parts(s, Some(enc), raw, option, default_kcode)
}

/// The reading of a regexp source shared by `Regexp.new`, the literal
/// (`const_regexp`) and the interpolated literal (`concatenate_regexp`):
/// `rb_reg_initialize` plus `rb_reg_preprocess`. `string` is the
/// source as UTF-8 text (the engine's view when the pattern compiles
/// under UTF-8), `source_bytes` the bytes as written, in
/// `source_encoding`; an `e` / `s` / `u` modifier (`default_kcode` or the
/// `KCODE_*` bits of `option`) re-tags them first, as
/// `reg_fragment_setenc` does.
pub(crate) fn regexp_inner_from_parts(
    string: String,
    source_encoding: Option<crate::value::Encoding>,
    source_bytes: Option<Vec<u8>>,
    option: u32,
    default_kcode: Option<u32>,
) -> Result<RegexpInner> {
    // `rb_reg_initialize` refuses a source in a dummy encoding (UTF-7,
    // ISO-2022-JP, the BOM-carrying UTF-16 / UTF-32, …) before it reads
    // it at all — such an encoding has no characters for a pattern to
    // be made of — and whatever modifier came with it (#1986). Only
    // `/…/n` is looked at first, by the callers: it complains about the
    // source not being BINARY.
    if option & RegexpInner::NOENCODING == 0
        && let Some(enc) = source_encoding
        && enc.is_cruby_dummy()
    {
        let bytes = source_bytes.as_deref().unwrap_or(string.as_bytes());
        return Err(MonorubyErr::regexerr(format!(
            "can't make regexp with dummy encoding: /{}/{}",
            regexp_source_desc_in_message(bytes, enc),
            option_letters(option)
        )));
    }
    // The encoding the source is read in: the modifier's when there
    // is one, else the string's own.
    let kcode_bits = option & RegexpInner::KCODE_MASK;
    let effective_kcode = if kcode_bits != 0 { Some(kcode_bits) } else { default_kcode };
    let source_encoding = match effective_kcode {
        Some(k) if k & RegexpInner::KCODE_UTF8 != 0 => Some(crate::value::Encoding::UTF8),
        Some(k) if k & RegexpInner::KCODE_EUCJP != 0 => Some(crate::value::Encoding::EUC_JP),
        Some(k) if k & RegexpInner::KCODE_SJIS != 0 => Some(crate::value::Encoding::Sjis(1)),
        _ => source_encoding,
    };
    // The source as `rb_reg_preprocess` reads it: a byte escape spelling
    // no character of that encoding is refused here, before Onigmo
    // (whose own reading of the bytes is worded differently), and what
    // the content pins decides the codec below.
    let pre = match (source_encoding, source_bytes.as_deref()) {
        (Some(enc), Some(bytes)) if option & RegexpInner::NOENCODING == 0 => {
            regexp_preprocess_checked(bytes, enc, option)?
        }
        _ => None,
    };
    let content_fixed = pre.as_ref().and_then(|pre| pre.fixed);
    // A BINARY source carrying high bytes — raw, or as byte escapes
    // (`Regexp.new("[\xC2-\xDF]".b)`, what `Regexp.union` of `/…/n`
    // regexps hands back) — is matched byte-wise like `/…/n`; under the
    // UTF-8 codec such an escape is "too short multibyte code string".
    let binary_source = source_encoding == Some(crate::value::Encoding::Ascii8)
        && source_bytes.as_ref().is_some_and(|b| {
            !b.is_ascii()
                || content_fixed == Some(crate::value::Encoding::Ascii8)
        });
    // A source in a native ASCII-compatible codec (EUC-JP, Shift_JIS,
    // ISO-8859-*) carrying non-ASCII bytes has to be compiled under
    // *that* codec: the escaped UTF-8 view hands Onigmo a `\xA4\xEC`
    // pair, which is "too short multibyte code string" under UTF-8.
    let native_source = if option & RegexpInner::NOENCODING == 0 && !binary_source {
        source_encoding
            .filter(|e| {
                !matches!(
                    e,
                    crate::value::Encoding::Utf8(_)
                        | crate::value::Encoding::UsAscii
                        | crate::value::Encoding::Ascii8
                )
            })
            .filter(|e| {
                source_bytes.as_ref().is_some_and(|b| {
                    !b.is_ascii() || content_fixed == Some(*e)
                })
            })
            .and_then(RegexpInner::onigmo_encoding_for)
    } else {
        None
    };
    // A UTF-16 / UTF-32 source is compiled under its own codec whatever
    // it contains: even its ASCII characters are not the bytes the
    // UTF-8 engine reads.
    let wide_source = if option & RegexpInner::NOENCODING == 0 {
        source_encoding
            .filter(|e| e.is_wide())
            .and_then(RegexpInner::onigmo_encoding_for)
    } else {
        None
    };
    let encoding = if option & RegexpInner::NOENCODING != 0 || binary_source {
        naraku_regex::OnigmoEncoding::ASCII
    } else {
        native_source
            .or(wide_source)
            .unwrap_or(naraku_regex::OnigmoEncoding::UTF8)
    };
    // Pull the kcode bit out of the option mask before passing to
    // onigmo (which doesn't understand the modifier letters).
    let kcode_bits = option & RegexpInner::KCODE_MASK;
    let kcode = if kcode_bits != 0 {
        Some(kcode_bits)
    } else {
        default_kcode
    };
    let regexp = RegexpInner::with_preprocessed(
        string,
        option,
        encoding,
        kcode,
        source_encoding,
        source_bytes,
        pre,
    )?;
    Ok(regexp)
}

/// Map a Ruby-visible encoding to the matching KCODE_* bit, mirroring
/// what `n`/`u`/`e`/`s` modifiers would set. Used when reconstructing
/// a Regexp from another Regexp so the new one's `encoding`/
/// `fixed_encoding?` mirrors the original.
fn kcode_from_encoding(enc: crate::value::Encoding) -> Option<u32> {
    use crate::value::Encoding;
    match enc {
        Encoding::Utf8(_) => Some(RegexpInner::KCODE_UTF8),
        Encoding::EucJp(_) => Some(RegexpInner::KCODE_EUCJP),
        Encoding::Sjis(_) => Some(RegexpInner::KCODE_SJIS),
        _ => None,
    }
}

/// Emit CRuby's "flags ignored" warning to `$stderr`, used when
/// `Regexp.new(/.../, opt)` is called with a Regexp source — the
/// options in the second arg are discarded and the source regex's
/// flags are preserved.
fn warn_flags_ignored(vm: &mut Executor, globals: &mut Globals) {
    let stderr_id = IdentId::get_id("$stderr");
    let stderr = match globals.get_gvar(stderr_id) {
        Some(v) => v,
        None => return,
    };
    let _ = vm.invoke_method_inner(
        globals,
        IdentId::get_id("write"),
        stderr,
        &[Value::string(
            "warning: flags ignored\n".to_string(),
        )],
        None,
        None,
    );
}

/// Parse a Ruby flag string like "im" into an Onigmo options bitmap.
/// Only `i`/`m`/`x` are accepted; the kcode letters
/// (`n`/`u`/`e`/`s`) are *literal-only* flags in CRuby — passing
/// them via `Regexp.new("...", "u")` raises
/// `ArgumentError: unknown regexp option: u`. Anything else also
/// raises `ArgumentError`.
fn parse_option_string(s: &str) -> Result<u32> {
    // First pass: scan for any non-`i`/`m`/`x` char. If we hit
    // one, CRuby reports the *whole* string in the error message
    // (`Regexp.new("...", "mjx")` → "unknown regexp option: mjx",
    // not just "j") — we replicate that here.
    if !s.chars().all(|c| matches!(c, 'i' | 'm' | 'x')) {
        return Err(MonorubyErr::argumenterr(format!(
            "unknown regexp option: {s}"
        )));
    }
    let mut opt = naraku_regex::ONIG_OPTION_NONE;
    for c in s.chars() {
        match c {
            'i' => opt |= naraku_regex::ONIG_OPTION_IGNORECASE,
            'm' => opt |= naraku_regex::ONIG_OPTION_MULTILINE,
            'x' => opt |= naraku_regex::ONIG_OPTION_EXTEND,
            _ => unreachable!(),
        }
    }
    Ok(opt)
}

/// Emit CRuby's "expected true or false as ignorecase" warning to
/// `$stderr`, used when `Regexp.new`'s second argument is a non-
/// Integer / non-String / non-nil / non-bool value. We don't need to
/// invoke `Kernel#warn` here — `complain` matchers in mspec read
/// `$stderr.write` output, which is what the spec checks.
fn warn_unexpected_regexp_option(vm: &mut Executor, globals: &mut Globals, option: Value) {
    let stderr_id = IdentId::get_id("$stderr");
    let stderr = match globals.get_gvar(stderr_id) {
        Some(v) => v,
        None => return,
    };
    let msg = format!(
        "warning: expected true or false as ignorecase: {}\n",
        option.inspect(&globals.store)
    );
    let _ = vm.invoke_method_inner(
        globals,
        IdentId::get_id("write"),
        stderr,
        &[Value::string(msg)],
        None,
        None,
    );
}

///
/// ### Regexp.escape
/// - escape(string) -> String
/// - quote(string) -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Regexp/s/escape.html]
#[monoruby_builtin]
fn regexp_escape(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    // CRuby accepts both String and Symbol; for a Symbol we use its
    // textual form. Other types still go through `to_str`. Work on
    // raw bytes so "broken" strings (invalid byte sequences for
    // their encoding) escape byte-wise instead of raising.
    let (bytes, src_enc) = if let Some(r) = arg0.is_rstring_inner() {
        (r.as_bytes().to_vec(), r.encoding())
    } else if let Some(sym) = arg0.try_symbol() {
        (
            sym.to_string().into_bytes(),
            crate::value::Encoding::UTF8,
        )
    } else {
        (
            arg0.coerce_to_str(vm, globals)?.into_bytes(),
            crate::value::Encoding::UTF8,
        )
    };
    let escaped = RegexpInner::escape_in(&bytes, src_enc);
    // CRuby tags the result US-ASCII when it is 7-bit in an
    // ASCII-compatible encoding (otherwise it keeps the source's — a
    // UTF-16 string is never 7-bit, whatever it spells). The escape
    // itself only adds ASCII metacharacters, so the result is 7-bit iff
    // the input is.
    let result_enc = if src_enc.is_ascii_compatible() && escaped.is_ascii() {
        crate::value::Encoding::UsAscii
    } else {
        src_enc
    };
    Ok(Value::string_from_inner(
        crate::value::rvalue::RStringInner::from_encoding_scanned(
            &escaped,
            result_enc,
        ),
    ))
}

///
/// ### Regexp.union
/// - union(*pattern) -> Regexp
///
/// [https://docs.ruby-lang.org/ja/latest/method/Regexp/s/union.html]
#[monoruby_builtin]
fn regexp_union(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    #[rest] mut rest: Array,
) -> Result<Value> {
    // A lone Array argument is the list of members.
    if rest.len() == 1
        && let Some(arr) = rest[0].try_array_ty()
    {
        rest = arr;
    }
    if rest.is_empty() {
        return Ok(Value::regexp(RegexpInner::with_option("(?!)", 0)?));
    }
    if rest.len() == 1 {
        let arg = rest[0];
        if let Some(re) = arg.is_regex() {
            return Ok(re.into());
        }
        if let Some(result) =
            crate::coerce::check_funcall(vm, globals, arg, IdentId::get_id("to_regexp"))?
        {
            if let Some(re) = result.is_regex() {
                return Ok(re.into());
            }
        }
        let arg = union_member_value(vm, globals, arg)?;
        let s = format_union_member(vm, globals, arg)?;
        // Single non-Regexp arg: pin the encoding to the
        // arg's source encoding (CRuby behaviour), rendering
        // through the same compat-check pipeline so a
        // non-ASCII-compatible source produces a
        // non-ASCII-compatible regex.
        let enc = union_arg_encoding(globals, arg);
        let combined = if enc.fixed {
            UnionEnc::Pinned(enc.encoding)
        } else {
            UnionEnc::Free
        };
        return Ok(Value::regexp(union_inner_with_encoding(s, combined)?));
    }
    // `rb_reg_s_union`'s negotiation: every member is ASCII-only (a
    // String of 7-bit content, a Regexp that is not `fixed_encoding?`),
    // pinned to an ASCII-compatible encoding, or in an encoding that is
    // not ASCII-compatible. Two members of the same kind have to agree,
    // and the last kind cannot meet either of the other two; both are
    // checked as each member is read, so the first clash in argument
    // order is the one reported.
    let mut parts = Vec::with_capacity(rest.len());
    let mut all_ascii_only = true;
    let mut any_free = false;
    let mut compat_fixed: Option<crate::value::Encoding> = None;
    let mut incompat: Option<crate::value::Encoding> = None;
    let agree = |seen: &mut Option<crate::value::Encoding>, enc: crate::value::Encoding| match *seen
    {
        Some(prev) if prev != enc => Err(MonorubyErr::argumenterr(format!(
            "incompatible encodings: {} and {}",
            prev.name(),
            enc.name()
        ))),
        _ => {
            *seen = Some(enc);
            Ok(())
        }
    };
    for arg in rest.iter() {
        let arg = union_member_value(vm, globals, *arg)?;
        // Among several members a Symbol is not one: only a lone
        // argument is read through `Regexp.escape`, which takes it.
        if arg.try_symbol().is_some() {
            return Err(MonorubyErr::no_implicit_conversion(
                &globals.store,
                arg,
                STRING_CLASS,
            ));
        }
        let enc = union_arg_encoding(globals, arg);
        if !enc.ascii_only {
            all_ascii_only = false;
        }
        if !union_ascii_compatible(enc.encoding) {
            agree(&mut incompat, enc.encoding)?;
        } else if enc.fixed {
            agree(&mut compat_fixed, enc.encoding)?;
        } else {
            any_free = true;
        }
        if let Some(wide) = incompat {
            if any_free {
                return Err(MonorubyErr::argumenterr(format!(
                    "ASCII incompatible encoding: {}",
                    wide.name()
                )));
            }
            if let Some(fixed) = compat_fixed {
                return Err(MonorubyErr::argumenterr(format!(
                    "incompatible encodings: {} and {}",
                    wide.name(),
                    fixed.name()
                )));
            }
        }
        parts.push(format_union_member(vm, globals, arg)?);
    }
    let combined = match incompat.or(compat_fixed) {
        Some(enc) => UnionEnc::Pinned(enc),
        None => UnionEnc::Free,
    };
    // CRuby's `Regexp.union` downgrades the result to US-ASCII
    // when *every* arg was 7-bit ASCII content, even if
    // individual args were declared as a pinned encoding via a
    // `/.../e`-style modifier. Honour that downgrade unless an
    // ASCII-incompatible encoding is in play (UTF-16, UTF-32),
    // which we always pin.
    let resolved_combined = if all_ascii_only
        && !matches!(combined, UnionEnc::Pinned(e) if !union_ascii_compatible(e))
    {
        UnionEnc::Free
    } else {
        combined
    };
    // The `|` between members is a character of the result's encoding
    // (`rb_str_buf_cat_ascii`): two bytes in UTF-16.
    let bar = crate::value::enc_mbcput(resolved_combined.resolved(), b'|' as u32)
        .unwrap_or_else(|_| vec![b'|']);
    let s = parts.join(&bar[..]);
    Ok(Value::regexp(union_inner_with_encoding(s, resolved_combined)?))
}

/// Tracks the running encoding state of a `Regexp.union` build:
///   - `Free`: nothing requires a particular encoding yet (only
///     ASCII-only / not-fixed args seen).
///   - `Pinned(enc)`: at least one arg pinned the result to a
///     specific encoding; subsequent fixed args must agree.
#[derive(Clone, Copy)]
enum UnionEnc {
    Free,
    Pinned(crate::value::Encoding),
}

/// Encoding info extracted from a single `Regexp.union` argument.
/// `fixed` is true when the arg's encoding is non-negotiable (a
/// Regexp with `fixed_encoding?` true, or a String with non-ASCII
/// content / a non-ASCII-compatible source encoding).
struct ArgEnc {
    encoding: crate::value::Encoding,
    fixed: bool,
    /// Whether the arg's *content* is all 7-bit ASCII. Tracked
    /// separately from `fixed` because CRuby's `Regexp.union`
    /// downgrades a string of all-ASCII-only args to `US-ASCII`
    /// even when individual args were pinned by an
    /// `e`/`u`/`s`/`n` modifier.
    ascii_only: bool,
}

impl UnionEnc {
    fn resolved(self) -> crate::value::Encoding {
        match self {
            UnionEnc::Free => crate::value::Encoding::UsAscii,
            UnionEnc::Pinned(e) => e,
        }
    }
}

/// `rb_enc_asciicompat` as `Regexp.union` asks it: a dummy encoding
/// (UTF-7, ISO-2022-JP, …) is not ASCII-compatible to CRuby whatever
/// its bytes look like, so a String in one pins the union to it — and
/// the union is then refused as a regexp of a dummy encoding.
fn union_ascii_compatible(enc: crate::value::Encoding) -> bool {
    enc.is_ascii_compatible() && !enc.is_cruby_dummy()
}

/// Read encoding info off a `Regexp.union` argument: Regexp uses
/// its declared encoding + `fixed_encoding?`, String uses the
/// content's actual encoding + "non-ASCII content / non-ASCII-
/// compat source" as the fixed bit. Other types fall back to a
/// non-fixed US-ASCII bucket.
fn union_arg_encoding(globals: &Globals, arg: Value) -> ArgEnc {
    if let Some(re) = arg.is_regex() {
        // A BINARY (`/.../n` with high `\xHH` escapes) regexp carries
        // non-ASCII content even though its source *text* is 7-bit, so
        // it must not be treated as ASCII-only (which would let
        // `Regexp.union` downgrade the result to US-ASCII).
        let ascii_only = re.declared_encoding() != crate::value::Encoding::Ascii8
            && re.source_bytes().is_ascii();
        return ArgEnc {
            encoding: re.declared_encoding(),
            fixed: re.fixed_encoding(),
            ascii_only,
        };
    }
    if let Some(s) = arg.is_rstring_inner() {
        let enc = s.encoding();
        let has_non_ascii = !s.as_bytes().is_ascii();
        let fixed = has_non_ascii || !union_ascii_compatible(enc);
        return ArgEnc {
            encoding: enc,
            fixed,
            ascii_only: !has_non_ascii && union_ascii_compatible(enc),
        };
    }
    // A Symbol is its name (`rb_sym2str`), in the encoding the Symbol
    // carries: US-ASCII for an ASCII one, else its own.
    if let Some(sym) = arg.try_symbol() {
        let ascii = sym.with_ident_name(|name, _| name.is_ascii());
        let enc = sym.symbol_encoding().unwrap_or(if ascii {
            crate::value::Encoding::UsAscii
        } else {
            crate::value::Encoding::UTF8
        });
        return ArgEnc {
            encoding: enc,
            fixed: !ascii || !union_ascii_compatible(enc),
            ascii_only: ascii && union_ascii_compatible(enc),
        };
    }
    let _ = globals;
    ArgEnc {
        encoding: crate::value::Encoding::UsAscii,
        fixed: false,
        ascii_only: true,
    }
}

/// Build the resulting `RegexpInner` for `Regexp.union`, picking
/// the matching engine (`OnigmoEncoding::ASCII` for BINARY,
/// `OnigmoEncoding::UTF8` for everything else) and faking the
/// kcode bit so the declared encoding round-trips through
/// `Regexp#encoding`.
fn union_inner_with_encoding(
    pattern: Vec<u8>,
    union_enc: UnionEnc,
) -> Result<RegexpInner> {
    use crate::value::Encoding;
    let enc = union_enc.resolved();
    let pinned = matches!(union_enc, UnionEnc::Pinned(_));
    // For pinned encodings without a kcode equivalent (UTF-16LE,
    // UTF-32, ISO-8859-*, …) we can't piggy-back on the
    // `KCODE_*` bits — set `FIXEDENCODING` instead so the source-
    // encoding fallback branch in `resolve_declared_encoding`
    // honours the encoding we computed.
    // `FIXEDENCODING`, never a `KCODE_*` bit: the result is pinned to
    // the encoding a member had — Shift_JIS stays Shift_JIS where the
    // `s` modifier would have made it Windows-31J — and a BINARY member
    // pins BINARY without the `n` modifier having been written (CRuby's
    // union of a `/…/n` member carries no `n` of its own, #1516).
    let (option, kcode) = if pinned || matches!(enc, Encoding::Ascii8) {
        (RegexpInner::FIXEDENCODING, None)
    } else {
        (0u32, None)
    };
    // `Regexp.union` ends in `rb_reg_new_str`, so the joined source is
    // preprocessed like any other and a member that is broken in its
    // own encoding is refused there — after the per-member encoding
    // combine above, which is what raises for two *different* broken
    // encodings. The source CRuby renders is the join, not the member
    // (`Regexp.union("x", eucbad)` is `/x|a\xA4/`), which is exactly
    // what `pattern` now holds.
    check_regexp_source_bytes_valid(&pattern, enc, option)?;
    // From here the join is read exactly as `Regexp.new` reads a String
    // in `enc` — the engine (a Shift_JIS join compiles under Shift_JIS,
    // a UTF-16 one under UTF-16), the declared encoding and the `\xHH`
    // escapes are all the shared builder's.
    let text = String::from_utf8_lossy(&pattern).into_owned();
    regexp_inner_from_parts(text, Some(enc), Some(pattern), option, kcode)
}

/// What a `Regexp.union` argument stands for: itself when it is a
/// String, Regexp or Symbol, else the Regexp its `to_regexp` or the
/// String its `to_str` answers — so the member's encoding is read off
/// the converted value, as CRuby reads it. Anything else is handed
/// back as it is, for `format_union_member` to refuse.
fn union_member_value(vm: &mut Executor, globals: &mut Globals, arg: Value) -> Result<Value> {
    if arg.is_rstring().is_some() || arg.is_regex().is_some() || arg.try_symbol().is_some() {
        return Ok(arg);
    }
    if let Some(result) =
        crate::coerce::check_funcall(vm, globals, arg, IdentId::get_id("to_regexp"))?
    {
        if result.is_regex().is_some() {
            return Ok(result);
        }
    }
    if let Some(result) = crate::coerce::check_funcall(vm, globals, arg, IdentId::TO_STR)? {
        if result.is_rstring().is_some() {
            return Ok(result);
        }
    }
    Ok(arg)
}

/// Render a single `Regexp.union` argument into its embedded form.
/// Strings and Symbols are passed through `Regexp.escape`; Regexps
/// use their `to_s` group form so flags are preserved. Falls back to
/// `to_regexp` then `to_str` for general objects, matching CRuby.
fn format_union_member(
    vm: &mut Executor,
    globals: &mut Globals,
    arg: Value,
) -> Result<Vec<u8>> {
    // Bytes, not a Rust `String`: a member whose source is not UTF-8
    // has to reach the union's own source as the bytes that went in,
    // or the union neither renders nor *matches* what it was built
    // from (#1516).
    //
    // `is_rstring_inner()` (not `is_str()`) — a String tagged as
    // an ASCII-incompatible encoding (UTF-16LE etc.) or one
    // carrying invalid UTF-8 bytes shows up here, and `is_str()`
    // would reject it for not being valid UTF-8.
    if let Some(s) = arg.is_rstring_inner() {
        return Ok(RegexpInner::escape_in(s.as_bytes(), s.encoding()));
    }
    if let Some(re) = arg.is_regex() {
        re.check()?;
        return Ok(re.tos_bytes());
    }
    if let Some(sym) = arg.try_symbol() {
        // The name's own bytes, read in the encoding the Symbol carries
        // (see `union_arg_encoding`).
        let enc = union_arg_encoding(globals, arg).encoding;
        return Ok(sym.with_ident_name(|name, _| RegexpInner::escape_in(name.as_bytes(), enc)));
    }
    if let Some(result) =
        crate::coerce::check_funcall(vm, globals, arg, IdentId::get_id("to_regexp"))?
    {
        if let Some(re) = result.is_regex() {
            re.check()?;
            return Ok(re.tos_bytes());
        }
    }
    if let Some(result) = crate::coerce::check_funcall(vm, globals, arg, IdentId::TO_STR)? {
        if let Some(s) = result.is_rstring_inner() {
            return Ok(RegexpInner::escape_in(s.as_bytes(), s.encoding()));
        }
    }
    let class = arg.builtin_class_name(&globals.store);
    Err(MonorubyErr::typeerr(format!(
        "no implicit conversion of {class} into String"
    )))
}

///
/// ### Regexp.last_match
/// - last_match -> MatchData
/// - last_match(nth) -> String | nil           (Integer nth)
/// - last_match(name) -> String | nil          (Symbol / String name)
///
/// [https://docs.ruby-lang.org/ja/latest/method/Regexp/s/last_match.html]
#[monoruby_builtin]
fn regexp_last_match(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg0_: Option<Value>,
) -> Result<Value> {
    let Some(arg0) = arg0_ else {
        return Ok(vm.get_last_matchdata());
    };
    // CRuby short-circuits to `nil` when there is no last match,
    // even for arguments that would otherwise raise (e.g. an
    // arbitrary `Object` that doesn't respond to `to_int`). Test
    // the no-match case before dispatching so we don't surface
    // a coercion `TypeError` that wouldn't fire on CRuby.
    if vm.current_match_data().is_none() {
        return Ok(Value::nil());
    }
    // Symbol / String name → look up as a named capture in the
    // most recent MatchData. CRuby raises `IndexError` on a
    // missing name *only* when there is a current match;
    // when the last match is `nil` we just propagate `nil`.
    let is_name = arg0.try_symbol().is_some() || arg0.is_str().is_some();
    if is_name {
        // Dispatch to `MatchData#[]` so the name-lookup logic
        // (and the IndexError on missing name) lives in one
        // place rather than duplicating it here. The MatchData is
        // handed to a method here; the numbered form below reads a
        // group out of it and hands the object to nobody.
        let md = vm.get_last_matchdata();
        return vm.invoke_method_inner(
            globals,
            IdentId::get_id("[]"),
            md,
            &[arg0],
            None,
            None,
        );
    }
    // Integer / `to_int`-coercible arg: treat as an Nth-capture
    // index. CRuby silently returns `nil` when the index is out of
    // range; `get_special_matches` already does that.
    let nth = arg0.num2long(vm, globals)?;
    Ok(vm.get_special_matches(nth).unwrap_or_default())
}

/// Mask of Onigmo options that participate in `Regexp#==` / `#eql?` /
/// `#hash`. Only the `m`/`i`/`x` flags belong here; encoding bits
/// participate via the separately-tracked `declared_encoding` field
/// so that, e.g., `/abc/u == /abc/n` is `false` while `// == //n`
/// is `true` (empty source ⇒ both resolve to US-ASCII).
const REGEXP_EQ_OPTION_MASK: u32 = naraku_regex::ONIG_OPTION_MULTILINE
    | naraku_regex::ONIG_OPTION_IGNORECASE
    | naraku_regex::ONIG_OPTION_EXTEND;

///
/// ### Regexp#==, Regexp#eql?
/// - self == other -> bool
/// - self.eql?(other) -> bool
///
/// True when both are regexps with the same source pattern, the
/// same `m`/`i`/`x` options, and the same declared encoding.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Regexp/i/=3d=3d.html]
#[monoruby_builtin]
fn regexp_eq(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let lhs = self_.as_regexp_inner();
    let rhs = match arg0.is_regex() {
        Some(r) => r,
        None => return Ok(Value::bool(false)),
    };
    if self_.id() == arg0.id() {
        return Ok(Value::bool(true));
    }
    lhs.check()?;
    rhs.check()?;
    Ok(Value::bool(reg_equal(lhs, &rhs)))
}

/// CRuby's `rb_reg_equal` on two initialized regexps: same source
/// bytes, same `m` / `i` / `x` options, same encoding.
pub(crate) fn reg_equal(lhs: &RegexpInner, rhs: &RegexpInner) -> bool {
    lhs.source_bytes() == rhs.source_bytes()
        && (lhs.raw_option() & REGEXP_EQ_OPTION_MASK) == (rhs.raw_option() & REGEXP_EQ_OPTION_MASK)
        && lhs.declared_encoding() == rhs.declared_encoding()
}

/// CRuby's `reg_hash`: the source bytes and the options `reg_equal`
/// compares.
pub(crate) fn reg_hash(re: &RegexpInner, h: &mut impl std::hash::Hasher) {
    use std::hash::Hash;
    re.source_bytes().hash(h);
    (re.raw_option() & REGEXP_EQ_OPTION_MASK).hash(h);
}

/// ### Regexp#hash
/// Returns a hash code based on the source pattern and the `m`/`i`/`x`
/// options. CRuby intentionally hashes only `source` + onigmo options
/// (encoding flags don't participate), so `/abc/u.hash == /abc/n.hash`
/// even though `/abc/u != /abc/n` — collisions are fine for hash
/// semantics.
#[monoruby_builtin]
fn regexp_hash(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    use std::hash::Hasher;
    let self_ = lfp.self_val();
    let re = self_.as_regexp_inner();
    re.check()?;
    let mut h = crate::value::seeded_hasher();
    reg_hash(re, &mut h);
    Ok(Value::from_hash_digest(h.finish()))
}

/// ### Regexp#===
/// - self === string -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Regexp/i/=3d=3d=3d.html]
#[monoruby_builtin]
fn teq(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let regex = self_.is_regex().unwrap();
    // CRuby returns false (without matching) for nil / Regexp
    // and other non-string-like args. For string-like args
    // (responds to `to_str`), it coerces and matches.
    let subject = if arg0.is_rstring().is_some() {
        arg0
    } else if arg0.try_symbol().is_some() {
        symbol_as_string(arg0)
    } else if let Some(result) = crate::coerce::check_funcall(vm, globals, arg0, IdentId::TO_STR)? {
        // `to_str` coercion path: call the method, then accept the
        // result iff it's a String. CRuby raises TypeError on a
        // non-String return value (`can't convert X to String
        // (X#to_str gives Y)`); we mirror that.
        if result.is_str().is_none() {
            let class = arg0.get_real_class_name(&globals.store);
            let res_class = result.get_real_class_name(&globals.store);
            return Err(MonorubyErr::typeerr(format!(
                "can't convert {class} to String ({class}#to_str gives {res_class})"
            ))
            .quoting_both(&globals.store, arg0, result));
        }
        result
    } else {
        return Ok(Value::bool(false));
    };
    prepare_subject_match(vm, globals, &regex, subject)?;
    // A subject Onigmo walks natively is matched on its own bytes (see
    // `Regexp#match`).
    if let Some(rs) = subject.is_rstring()
        && rs.code_range() != CodeRange::SevenBit
        && let Some(native_enc) = RegexpInner::native_codec_for(&subject.as_rstring_inner())
    {
        let bytes = subject.as_rstring_inner().as_bytes();
        let hit = regex
            .captures_bytes_from_pos(
                bytes,
                subject,
                native_enc,
                0,
                vm,
                MatchOrigin::Regexp(self_),
            )?
            .is_some();
        return Ok(Value::bool(hit));
    }
    // Stash a UTF-8-valid String subject so the MatchData snapshot is
    // zero-copy and carries the subject's encoding into $&/$1..$N;
    // non-UTF-8 subjects fall back to the owned lossy copy as before.
    let given_owned;
    let given: &str = match subject.is_rstring() {
        Some(rs) if is_utf8(&rs) => {
            vm.set_match_haystack(subject);
            // SAFETY: just validated as UTF-8.
            unsafe { std::str::from_utf8_unchecked(subject.as_rstring_inner().as_bytes()) }
        }
        _ => {
            given_owned =
                String::from_utf8_lossy(subject.as_rstring_inner().as_bytes()).into_owned();
            &given_owned
        }
    };
    let res = Value::bool(
        regex
            .find_one(vm, given, MatchOrigin::Regexp(self_))?
            .is_some(),
    );
    Ok(res)
}

/// CRuby's `rb_reg_prepare_enc`: verify that `regex` is initialized and
/// can be matched
/// against a subject of encoding `str_enc` (with `str_ascii_only`
/// telling whether its content is entirely 7-bit), raising
/// `Encoding::CompatibilityError` when it cannot. No-op for
/// Symbol subjects and for compatible String/Regexp encoding pairs.
///
/// The rule:
///   - An **ASCII-incompatible** subject (UTF-16/32) is matchable only
///     by a regexp of the *same* encoding.
///   - A **fixed-encoding** regexp on an ASCII-compatible subject must
///     share the subject's encoding, unless the regexp's own encoding is
///     ASCII-compatible *and* the subject is entirely 7-bit.
///   - Otherwise (a non-fixed, ASCII-compatible regexp on an
///     ASCII-compatible subject) any content is fine.
pub(crate) fn check_match_encoding(
    store: &Store,
    regex: &RegexpInner,
    subject: &RStringInner,
) -> Result<()> {
    // `rb_reg_prepare_enc` refuses a broken subject before it looks at
    // the encodings at all, naming the subject's own encoding — so an
    // odd-length UTF-16LE string is "invalid byte sequence in UTF-16LE"
    // and never "incompatible encoding regexp match", and a US-ASCII
    // string with a high byte names US-ASCII, not the UTF-8 its view
    // is read through.
    if !subject.is_valid_encoding() {
        return Err(MonorubyErr::argumenterr(format!(
            "invalid byte sequence in {}",
            subject.encoding().name()
        )));
    }
    regex.check()?;
    let str_enc = subject.encoding();
    let reg_enc = regex.declared_encoding();
    if !str_enc.is_ascii_compatible() {
        if reg_enc != str_enc {
            return Err(regexp_encoding_mismatch(store, reg_enc, str_enc));
        }
    } else if regex.fixed_encoding() {
        if reg_enc != str_enc && (!reg_enc.is_ascii_compatible() || !subject.is_ascii_only()) {
            return Err(regexp_encoding_mismatch(store, reg_enc, str_enc));
        }
    } else if reg_enc != str_enc
        // Cheapest first: almost every source reads the same anywhere,
        // and the 7-bit test walks the subject.
        && regex.source_reads_bytes()
        && !(reg_enc == crate::value::Encoding::UsAscii && subject.is_ascii_only())
    {
        // An unpinned regexp is read again in the subject's encoding.
        regex.check_reread(str_enc)?;
    }
    Ok(())
}

/// `Encoding::CompatibilityError` for a regexp/subject encoding clash,
/// worded as CRuby's `reg_enc_error`.
fn regexp_encoding_mismatch(
    store: &Store,
    reg_enc: crate::value::Encoding,
    str_enc: crate::value::Encoding,
) -> MonorubyErr {
    MonorubyErr::encoding_compatibility_error_with_store(
        store,
        format!(
            "incompatible encoding regexp match ({} regexp with {} string)",
            reg_enc.inspect_label(),
            str_enc.inspect_label()
        ),
    )
}

/// [`check_match_encoding`], with the warning CRuby gives there for a
/// `/n` regexp ([`RegexpInner::reads_as_binary`]).
pub(crate) fn prepare_match(
    vm: &mut Executor,
    globals: &mut Globals,
    regex: &RegexpInner,
    subject: &RStringInner,
) -> Result<()> {
    // String methods already have their receiver in the Ruby frame.
    prepare_match_with_owner(vm, globals, regex, subject, None)
}

fn prepare_match_with_owner(
    vm: &mut Executor,
    globals: &mut Globals,
    regex: &RegexpInner,
    subject: &RStringInner,
    owner: Option<Value>,
) -> Result<()> {
    check_match_encoding(&globals.store, regex, subject)?;
    if regex.reads_as_binary(subject) {
        let encoding = subject.encoding().name();
        // Warning.warn can run Ruby and collect a fresh String produced by
        // Symbol conversion or to_str. Only the warning path needs a root.
        vm.with_temp_scope(|vm| {
            if let Some(owner) = owner {
                vm.temp_push(owner);
            }
            vm.ruby_warn_caller(
                globals,
                &format!(
                    "warning: historical binary regexp match /.../n against {encoding} string"
                ),
            )
        })?;
    }
    Ok(())
}

/// Run [`prepare_match`] for a subject `Value` — only Strings
/// carry an encoding that can clash; Symbols are always compatible.
fn prepare_subject_match(
    vm: &mut Executor,
    globals: &mut Globals,
    regex: &RegexpInner,
    subject: Value,
) -> Result<()> {
    if let Some(inner) = subject.is_rstring_inner() {
        prepare_match_with_owner(vm, globals, regex, inner, Some(subject))?;
    } else if let Some(sym) = subject.try_symbol() {
        // `rb_reg_match` reads a Symbol as its String (US-ASCII when
        // 7-bit, UTF-8 otherwise), so a regexp that cannot match such a
        // string cannot match the Symbol either.
        let name = sym.get_name();
        let enc = if name.is_ascii() {
            crate::value::Encoding::UsAscii
        } else {
            crate::value::Encoding::UTF8
        };
        let inner = RStringInner::from_encoding(name.as_bytes(), enc);
        prepare_match(vm, globals, regex, &inner)?;
    }
    Ok(())
}

///
/// ### Regexp#=~
/// - self =~ string -> Integer | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Regexp/i/=3d=7e.html]
#[monoruby_builtin]
fn regexp_match(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0_: Value,
) -> Result<Value> {
    if arg0_.is_nil() {
        vm.clear_capture_special_variables();
        return Ok(Value::nil());
    }
    let self_ = lfp.self_val();
    let regex = self_.is_regex().unwrap();
    // Borrow the subject's bytes directly (and stash the Value for the
    // zero-copy MatchData snapshot, which also propagates the subject's
    // encoding to $&/$`/$'/$1..$N) when it is a UTF-8-valid String;
    // Symbols and non-UTF-8 subjects fall back to the owned conversion.
    let arg0 = reg_operand(vm, globals, arg0_)?;
    prepare_subject_match(vm, globals, &regex, arg0)?;
    // A subject in a non-UTF-8 encoding Onigmo has a native codec for
    // is matched on its raw bytes (see `Regexp#match`); the result is
    // the *character* index of the match start.
    if let Some(rs) = arg0.is_rstring()
        && rs.code_range() != CodeRange::SevenBit
        && let Some(native_enc) = RegexpInner::onigmo_encoding_for(rs.encoding())
    {
        let bytes = arg0.as_rstring_inner().as_bytes();
        let res = match regex.captures_bytes_from_pos(
            bytes,
            arg0,
            native_enc,
            0,
            vm,
            MatchOrigin::Regexp(self_),
        )? {
            Some(captures) => {
                let start = captures.pos(0).map_or(0, |(s, _)| s);
                Value::integer(char_index_of_byte(arg0.as_rstring_inner(), start) as i64)
            }
            None => Value::nil(),
        };
        return Ok(res);
    }
    let given_owned;
    let given: &str = match arg0.is_rstring() {
        Some(rs) if is_utf8(&rs) => {
            vm.set_match_haystack(arg0);
            // SAFETY: just validated as UTF-8.
            unsafe { std::str::from_utf8_unchecked(arg0.as_rstring_inner().as_bytes()) }
        }
        _ => {
            given_owned = subject_to_string(globals, arg0)?;
            &given_owned
        }
    };
    // The *character* index of the match start, as for the native
    // subjects above: a byte offset is one only while everything before
    // it is ASCII (`/b/ =~ "aéb"` is 2).
    let res = match regex.find_one(vm, given, MatchOrigin::Regexp(self_))? {
        Some(mat) => Value::integer(given[..mat.start].chars().count() as i64),
        None => Value::nil(),
    };
    Ok(res)
}

/// The character index of byte offset `byte` in `s`, walking the
/// string's own encoding (one char per byte for single-byte encodings).
pub(super) fn char_index_of_byte(s: &crate::value::rvalue::RStringInner, byte: usize) -> usize {
    s.char_index_of_byte(byte)
}

/// Whether `rs`'s bytes are valid UTF-8, as the `&str` the text matcher
/// takes must be: read off the cached code range when it says so (a 7-bit
/// string, or a valid one tagged UTF-8), so that matching the same subject
/// again does not validate it again (#2535); scanned otherwise.
fn is_utf8(rs: &crate::value::rvalue::RStringInner) -> bool {
    match rs.code_range() {
        CodeRange::SevenBit => true,
        CodeRange::Valid if matches!(rs.encoding(), crate::value::Encoding::Utf8(_)) => true,
        _ => std::str::from_utf8(rs.as_bytes()).is_ok(),
    }
}

/// The byte offset of character index `cp` in `s`, walking the string's
/// own encoding; clamps to the end for a position past it.
pub(super) fn byte_offset_of_char(s: &crate::value::rvalue::RStringInner, cp: usize) -> usize {
    s.iter_char_bytes().take(cp).map(|c| c.len()).sum()
}

/// The character `Regexp#match(str, pos)` starts at in a string of `len`
/// characters (`reg_match_pos`): a negative `pos` counts from the end,
/// and is no match when it still falls before the start; one past the
/// end is clamped to the end (`rb_str_offset`), where a pattern that can
/// match the empty string still does — `/x?/.match("abc", 9)` is `""`.
/// `Regexp#match?` does not clamp ([`conv_index`]).
fn match_start_char(pos: i64, len: usize) -> Option<usize> {
    if pos >= 0 {
        Some((pos as u64).min(len as u64) as usize)
    } else {
        match len as i64 + pos {
            n if n < 0 => None,
            n => Some(n as usize),
        }
    }
}

///
/// Convert `i` to the position of the char in the string with `len` chars.
///
/// Return None if `i` is out of range.
///
fn conv_index(i: i64, len: usize) -> Option<usize> {
    if i >= 0 {
        if i <= len as i64 {
            Some(i as usize)
        } else {
            None
        }
    } else {
        match len as i64 + i {
            n if n < 0 => None,
            n => Some(n as usize),
        }
    }
}

///
/// ### Regexp#to_s
/// - to_s -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Regexp/i/to_s.html]
#[monoruby_builtin]
fn to_s(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let re = lfp.self_val().is_regex().unwrap();
    re.check()?;
    // `(?-mix:…)` is the pattern's own bytes, unescaped, and carries the
    // pattern's encoding, so it is never built as a UTF-8 `String`, which
    // would replace anything that is not UTF-8 (#1516).
    Ok(Value::string_from_inner(RStringInner::from_encoding(
        &re.tos_bytes(),
        re.declared_encoding(),
    )))
}

///
/// ### Regexp#inspect
/// - inspect -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Regexp/i/inspect.html]
#[monoruby_builtin]
fn inspect(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let re = self_.is_regex().unwrap();
    if !re.initialized() {
        // `rb_any_to_s`
        return Ok(super::kernel::any_to_s(globals, self_));
    }
    // `rb_reg_desc` escapes what the result encoding cannot show, as any
    // `#inspect` does, but associates the *pattern's* encoding rather than
    // the result's, so `/ab/.inspect` is US-ASCII and `/\xff/n.inspect` is
    // ASCII-8BIT under every locale (#1494) — except a UTF-16 / UTF-32
    // pattern, whose rendering is US-ASCII: it is built as such and never
    // re-associated.
    let resenc = crate::builtins::encoding::inspect_result_encoding(globals);
    let enc = match re.declared_encoding() {
        e if e.is_wide() => crate::value::Encoding::UsAscii,
        e => e,
    };
    Ok(Value::string_from_inner(RStringInner::from_encoding(
        &re.desc_bytes(resenc),
        enc,
    )))
}

///
/// ### Regexp#source
/// - source -> String
///
/// [https://docs.ruby-lang.org/ja/latest/method/Regexp/i/source.html]
#[monoruby_builtin]
fn source(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let re = self_.is_regex().unwrap();
    re.check()?;
    // CRuby's `Regexp#source.encoding`: a regexp whose encoding is pinned
    // (the `u`/`e`/`s` modifiers, a non-ASCII `\u{}` escape, or non-ASCII
    // source bytes) carries that encoding; an unpinned, 7-bit-only source
    // is US-ASCII.
    let enc = if re.fixed_encoding() {
        re.declared_encoding()
    } else {
        crate::value::Encoding::UsAscii
    };
    Ok(Value::string_from_inner(
        crate::value::rvalue::RStringInner::from_encoding_scanned(re.source_bytes(), enc),
    ))
}

///
/// ### Regexp#options
/// - options -> Integer
///
/// [https://docs.ruby-lang.org/ja/latest/method/Regexp/i/options.html]
#[monoruby_builtin]
fn options(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let regexp = self_.is_regex().unwrap();
    regexp.check()?;
    Ok(Value::integer(regexp.option() as i64))
}

/// The ordinary method lookup and version guards already proved the
/// builtin. Only specialize a frozen, concrete Regexp: a class guard
/// alone would not identify the pattern. Its cached Arc pins the Matcher
/// for as long as this literal (or version-guarded constant) is live.
#[cfg(target_arch = "x86_64")]
fn regexp_match_p_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &jitgen::JitContext,
    store: &Store,
    callid: CallSiteId,
    recv_class: Option<CachedClass>,
    arg_class: Option<CachedClass>,
) -> bool {
    let site = &store[callid];
    if state.pc().impure_helper()
        || !site.is_simple()
        || site.block_fid.is_some()
        || site.pos_num != 1
        || !recv_class.is_some_and(|c| c.is(REGEXP_CLASS))
        || arg_class.is_some_and(|c| c != CachedClass::STRING)
    {
        return false;
    }
    let Some(recv) = state.concrete_value(site.recv) else {
        return false;
    };
    let Some(regex) = recv.is_regex() else {
        return false;
    };
    if !recv.is_frozen() || recv.class() != REGEXP_CLASS {
        return false;
    }
    let Some(predicate) = regex.predicate_site() else {
        return false;
    };
    let owner = predicate.owner() as u64;
    let verify = predicate.verify();
    // Like the poll word, this address belongs to this VM. Read the
    // value on every invocation: Regexp.timeout= needs no invalidation.
    let timeout = REGEXP_GLOBAL_TIMEOUT.with(|n| n.as_ptr() as u64);
    let miss = ctx.pure_helper_miss(state, ir);
    state.load(ir, site.args, GP::Rcx);
    state.guard_class(ir, site.args, GP::Rcx, CachedClass::STRING, miss);
    let using_fpr = state.get_using_fpr(ir);
    ir.fpr_save(using_fpr);
    ir.inline(move |r#gen, _, _, _| {
        r#gen.emit_regexp_match_p(
            recv.id(),
            owner,
            timeout,
            verify,
            regexp_match_p_slow as *const () as u64,
        )
    });
    ir.fpr_restore(using_fpr);
    let error = ir.new_error_pure(state);
    ir.handle_error(error);
    state.def_reg2acc_class(ir, GP::Rax, site.dst, BOOL_CLASS);
    true
}

/// No Ruby re-entry: the operand was guarded to a plain String, there
/// is no position to coerce, and a /n warning was excluded at compile
/// time. A cold call still warms the normal JIT. A bail never retries it.
#[cfg(target_arch = "x86_64")]
extern "C" fn regexp_match_p_slow(
    vm: &mut Executor,
    globals: &mut Globals,
    recv: Value,
    subject: Value,
    result: i64,
) -> Option<Value> {
    let answer = if result == -2 {
        reg_match_p(vm, globals, recv, subject, None)
    } else {
        recv.as_regexp_inner()
            .finish_predicate(subject.as_rstring_inner().as_bytes(), result)
    };
    match answer {
        Ok(b) => Some(Value::bool(b)),
        Err(err) => {
            vm.set_error(err);
            None
        }
    }
}

///
/// ### Regexp#match?
/// - match?(str, pos = 0) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Regexp/i/match=3f.html]
#[monoruby_builtin]
fn match_(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    pos: Option<Value>,
) -> Result<Value> {
    Ok(Value::bool(reg_match_p(
        vm,
        globals,
        lfp.self_val(),
        arg0,
        pos,
    )?))
}

/// `rb_reg_match_p`: [`match_`]'s work, also `Array#grep`'s with a Regexp
/// pattern (#2142), so the two agree on a String in any encoding.
pub(crate) fn reg_match_p(
    vm: &mut Executor,
    globals: &mut Globals,
    self_: Value,
    subject: Value,
    pos: Option<Value>,
) -> Result<bool> {
    let regex = self_.is_regex().unwrap();
    let (arg0, pos) = match_args(vm, globals, &regex, subject, pos)?;
    if arg0.is_nil() {
        return Ok(false);
    }
    // A subject in a non-UTF-8 encoding Onigmo has a native codec for is
    // matched on its raw bytes, as `match` / `=~` do: read lossily, a
    // BINARY "\xC3" became U+FFFD and `/\xC3/n.match?` answered false.
    if let Some(rs) = arg0.is_rstring()
        && rs.code_range() != CodeRange::SevenBit
        && let Some(native_enc) = RegexpInner::onigmo_encoding_for(rs.encoding())
    {
        let byte_pos = if let Some(pos) = pos {
            match conv_index(pos, rs.char_length()) {
                Some(cp) => rs.iter_char_bytes().take(cp).map(|c| c.len()).sum(),
                None => return Ok(false),
            }
        } else {
            0
        };
        let bytes = arg0.as_rstring_inner().as_bytes();
        return regex.match_pred_bytes(bytes, native_enc, byte_pos);
    }
    // Borrow a valid-UTF-8 String subject in place, as `match` / `=~` do;
    // anything else goes through `subject_to_string`. This used to read the
    // subject as an identifier, interning every string ever asked about —
    // on railsbench the request id and the session cookie, forever.
    let given_owned: String;
    let given: &str = match arg0.is_rstring() {
        // Every non-7-bit String in a native encoding left above, so the
        // cached code range already says "UTF-8" for most subjects: a 7-bit
        // one, or a valid one tagged UTF-8. Scan only the rest.
        Some(rs) if is_utf8(&rs) => {
            // SAFETY: valid UTF-8, by the code range or the scan above.
            unsafe { std::str::from_utf8_unchecked(arg0.as_rstring_inner().as_bytes()) }
        }
        _ => {
            given_owned = subject_to_string(globals, arg0)?;
            &given_owned
        }
    };
    let char_pos = if let Some(pos) = pos {
        match conv_index(pos, given.chars().count()) {
            Some(pos) => pos,
            None => return Ok(false),
        }
    } else {
        0
    };
    // CRuby's `Regexp#match?` is documented as "doesn't update
    // `$~` and friends". Route through the predicate helper so we
    // skip the special-var save (`save_capture_special_variables`).
    let _ = vm;
    RegexpInner::match_pred(&regex, given, char_pos)
}

/// The subject of a match as an owned UTF-8 String, for the operands the
/// zero-copy path cannot borrow: a Symbol's name, or a String that is not
/// valid UTF-8, read lossily as before. Never interns — the subject is
/// arbitrary data, and a symbol is never collected.
/// `rb_reg_match`'s reading of a Symbol subject (`reg_operand`): the
/// String it names, in the symbol's own encoding — US-ASCII when 7-bit,
/// otherwise UTF-8 or whatever the String it was interned from carried
/// — which is what the MatchData's strings then carry. Anything else is
/// handed back as it is.
fn symbol_as_string(subject: Value) -> Value {
    match subject.try_symbol() {
        Some(sym) => Value::string_from_inner(super::symbol::symbol_string_inner(sym)),
        None => subject,
    }
}

/// `reg_operand(s, TRUE)`: the subject of `=~` / `match` / `match?` —
/// a Symbol as the String it names, a String (or nil, which every
/// caller answers without matching) as it is, and anything else by
/// `rb_str_to_str`: `to_str` through `rb_check_funcall`, or "no
/// implicit conversion of X into String".
fn reg_operand(vm: &mut Executor, globals: &mut Globals, subject: Value) -> Result<Value> {
    if subject.try_symbol().is_some() {
        return Ok(symbol_as_string(subject));
    }
    if subject.is_nil() || subject.is_rstring().is_some() {
        return Ok(subject);
    }
    Ok(subject.coerce_to_rstring(vm, globals)?.as_val())
}

/// Regexp#match and #match? convert the position first, even for nil.
/// Finish to_int before creating a temporary String or borrowing its bytes.
fn match_args(
    vm: &mut Executor,
    globals: &mut Globals,
    regex: &RegexpInner,
    subject: Value,
    pos: Option<Value>,
) -> Result<(Value, Option<i64>)> {
    let pos = pos.map(|p| p.num2long(vm, globals)).transpose()?;
    let subject = reg_operand(vm, globals, subject)?;
    if !subject.is_nil() {
        // This also checks for an invalid byte sequence before matching.
        prepare_subject_match(vm, globals, regex, subject)?;
    }
    Ok((subject, pos))
}

fn subject_to_string(store: &Store, subject: Value) -> Result<String> {
    if let Some(sym) = subject.try_symbol() {
        return Ok(sym.get_name());
    }
    if let Some(inner) = subject.is_rstring_inner() {
        return Ok(String::from_utf8_lossy(inner.as_bytes()).into_owned());
    }
    Err(MonorubyErr::is_not_symbol_nor_string(store, subject))
}

///
/// ### Regexp#match
///
/// - match(str, pos = 0) -> MatchData | nil
/// - [NOT SUPPORTED] match(str, pos = 0) {|m| ... } -> object | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Regexp/i/match=3f.html]
#[monoruby_builtin]
fn rmatch(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0_: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let regex = self_.as_regexp();
    let (arg0, arg1) = match_args(vm, globals, &regex, arg0_, arg1)?;
    // CRuby's `Regexp#match(nil)` clears `$~` and returns nil.
    if arg0.is_nil() {
        vm.clear_capture_special_variables();
        return Ok(Value::nil());
    }
    // Subject declared in a non-UTF-8 encoding Onigmo has a native
    // codec for: compile the source under that codec and match the
    // raw bytes, so char boundaries follow the subject's *declared*
    // encoding (e.g. `/./s` on Windows-31J "\xC3\xA9" matches one
    // byte, even though those bytes happen to be valid UTF-8 too).
    // Pure 7-bit content decodes identically either way; keep it on
    // the fast zero-copy UTF-8 path.
    if let Some(rs) = arg0.is_rstring()
        && rs.code_range() != CodeRange::SevenBit
        && let Some(native_enc) = RegexpInner::onigmo_encoding_for(rs.encoding())
    {
        let byte_pos = if let Some(pos) = arg1 {
            match match_start_char(pos, rs.char_length()) {
                // Convert char index -> byte offset by walking char
                // boundaries under the native encoding.
                Some(cp) => rs.iter_char_bytes().take(cp).map(|c| c.len()).sum(),
                None => return Ok(Value::nil()),
            }
        } else {
            0
        };
        let bytes = arg0.as_rstring_inner().as_bytes();
        let md = if let Some(captures) = regex.captures_bytes_from_pos(
            bytes,
            arg0,
            native_enc,
            byte_pos,
            vm,
            MatchOrigin::Regexp(self_),
        )? {
            Value::new_matchdata_bytes(&captures, arg0, regex)
        } else {
            Value::nil()
        };
        if !md.is_nil() {
            vm.set_backref(md);
        }
        if let Some(bh) = lfp.block() {
            if md.is_nil() {
                return Ok(Value::nil());
            }
            return vm.invoke_block_once(globals, bh, &[md]);
        }
        return Ok(md);
    }
    // Borrow the subject's bytes directly (and stash the Value for
    // the zero-copy MatchData snapshot) when it is a UTF-8 String;
    // non-UTF-8 subjects fall back to the owned conversion as before.
    let heystack_owned;
    let heystack: &str = match arg0.is_rstring() {
        Some(rs) if is_utf8(&rs) => {
            vm.set_match_haystack(arg0);
            // SAFETY: just validated as UTF-8.
            unsafe { std::str::from_utf8_unchecked(arg0.as_rstring_inner().as_bytes()) }
        }
        _ => {
            heystack_owned = subject_to_string(globals, arg0)?;
            &heystack_owned
        }
    };
    let char_pos = if let Some(pos) = arg1 {
        match match_start_char(pos, heystack.chars().count()) {
            Some(pos) => pos,
            // Out-of-range position ⇒ no match. CRuby returns
            // `nil` here (we used to return `false`, which mixed
            // poorly with downstream `nil`-checks).
            None => return Ok(Value::nil()),
        }
    } else {
        0
    };
    let byte_pos = match heystack.char_indices().nth(char_pos) {
        Some((pos, _)) => pos,
        None => heystack.len(),
    };
    let md = if let Some(captures) =
        regex.captures_from_pos(heystack, byte_pos, vm, MatchOrigin::Regexp(self_))?
    {
        // `captures_from_pos` has just saved this match as `$~` (with
        // the Regexp attached), and that object
        // *is* the result — `regexp.match(s).equal?($~)` holds in CRuby
        // — so hand it back rather than building a second MatchData
        // with a second haystack view. A builtin always runs inside a
        // Ruby frame, so the svar container the save went to exists.
        let _ = captures;
        vm.current_match_data()
            .expect("`$~` was saved by captures_from_pos")
    } else {
        Value::nil()
    };
    // `Regexp#match(str) { |m| … }` block form: yield the
    // MatchData (or skip the block when there's no match) and
    // return whatever the block returned. CRuby calls the block
    // with `nil` when the match fails — but it returns `nil` to
    // the caller without yielding, so a missing `m` doesn't
    // surface inside the block.
    if let Some(bh) = lfp.block() {
        if md.is_nil() {
            return Ok(Value::nil());
        }
        return vm.invoke_block_once(globals, bh, &[md]);
    }
    Ok(md)
}

///
/// ### Regexp.try_convert
/// - try_convert(obj) -> Regexp | nil
///
/// Returns the argument if it is already a Regexp; otherwise calls
/// `to_regexp` and returns the result if it's a Regexp. Returns nil
/// when no conversion is possible. Raises TypeError if `to_regexp`
/// is defined but returns a non-Regexp.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Regexp/s/try_convert.html]
#[monoruby_builtin]
fn regexp_try_convert(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    if arg.is_regex().is_some() {
        return Ok(arg);
    }
    if let Some(result) =
        crate::coerce::check_funcall(vm, globals, arg, IdentId::get_id("to_regexp"))?
    {
        if result.is_nil() {
            return Ok(Value::nil());
        }
        if result.is_regex().is_some() {
            return Ok(result);
        }
        return Err(MonorubyErr::typeerr(format!(
            "can't convert {} to Regexp ({}#to_regexp gives {})",
            arg.get_real_class_name(&globals.store),
            arg.get_real_class_name(&globals.store),
            result.get_real_class_name(&globals.store),
        ))
        .quoting_both(&globals.store, arg, result));
    }
    Ok(Value::nil())
}

///
/// ### Regexp.linear_time?
/// - linear_time?(re) -> bool
/// - linear_time?(string, options=0) -> bool
///
/// Whether a match of the pattern is bounded by the engine's match
/// cache, and so runs in time linear in the subject length however the
/// subject is chosen.
///
/// The answer comes from Onigmo, which walks the compiled program for
/// the constructs the cache cannot memoize across — back-references,
/// subexpression calls (`\g<...>`), the absent operator, a capture group
/// inside a look-around that compiles to a push, and nested repeats. It
/// is not a syntactic test on the source: `/.(?=(a))/` is false while
/// `/.(?<=(a))/` is true, which no reading of the source alone gives.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Regexp/s/linear_time=3f.html]
#[monoruby_builtin]
fn regexp_linear_time_p(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    // If a Regexp is given, options on the second arg are ignored by
    // CRuby (with a warning).
    if let Some(re) = arg.is_regex() {
        if arg1.is_some() {
            warn_flags_ignored(vm, globals);
        }
        re.check()?;
        return Ok(Value::bool(re.is_linear_time()));
    }
    // Otherwise, compile the source to validate the pattern. The
    // option arg may be Integer/String/nil/Boolean — we only need
    // it for error parity, so pass nil-equivalent through unchanged.
    let s = arg.coerce_to_string(vm, globals)?;
    let opt = if let Some(o) = arg1 {
        if o.is_nil() {
            0
        } else if let Some(i) = o.try_fixnum() {
            i as u32
        } else if let Some(s) = o.is_str() {
            parse_option_string(s.as_ref())?
        } else if o == Value::bool(true) {
            naraku_regex::ONIG_OPTION_IGNORECASE
        } else {
            0
        }
    } else {
        0
    };
    let re = RegexpInner::with_option(s, opt)?;
    Ok(Value::bool(re.is_linear_time()))
}

/// The `timeout:` keyword of `Regexp.new` / `Regexp#initialize`.
const TIMEOUT_KW: &str = "timeout";

// A regexp's own timeout lives on its `RegexpInner`, and the global one
// in `REGEXP_GLOBAL_TIMEOUT` beside it: the matcher is what consults
// them, and the matcher only ever holds a `RegexpInner`. Both are
// enforced now — the vendored Onigmo calls an embedder hook from inside
// its match loop (`CHECK_INTERRUPT_IN_MATCH_AT`, which a non-Ruby build
// used to compile away) and `onigmo-regex` turns that into a per-thread
// deadline (#1423).
use crate::value::rvalue::regexp::REGEXP_GLOBAL_TIMEOUT;

/// A timeout in seconds as the `u64` of nanoseconds CRuby keeps, which
/// is what makes its accessors quantize the way they do: a value below
/// one nanosecond becomes 0, which *is* the unset marker, so it reads
/// back as `nil`, and one past `u64::MAX` nanoseconds saturates at
/// about 18446744073.7 seconds. Rust's `as` does both on its own.
///
/// A NaN is the one value CRuby has no answer for: converting it to an
/// unsigned integer is undefined in C, and the platforms disagree —
/// glibc lands on `i64::MAX` (so `Regexp.timeout` reads back
/// 9223372036.854776) where macOS lands on zero (so it reads back
/// `nil`). Rust's saturating cast gives zero, which is the answer that
/// at least means something: no timeout.
fn timeout_nanos(sec: f64) -> u64 {
    (sec * 1_000_000_000f64) as u64
}

/// The Ruby value a stored nanosecond count reads back as.
fn timeout_value(nanos: u64) -> Value {
    if nanos == 0 {
        Value::nil()
    } else {
        Value::float(nanos as f64 / 1_000_000_000f64)
    }
}

/// Coerce and validate a timeout argument: `nil` clears, anything else
/// is coerced to a Float and must be positive. CRuby spells the
/// rejected value with `#to_s`, not `#inspect`.
fn timeout_arg(vm: &mut Executor, globals: &mut Globals, arg: Value) -> Result<u64> {
    if arg.is_nil() {
        return Ok(0);
    }
    let sec = arg.coerce_to_f64(vm, globals)?;
    if sec <= 0.0 {
        return Err(MonorubyErr::argumenterr(format!(
            "invalid timeout: {}",
            arg.to_s(&globals.store)
        )));
    }
    Ok(timeout_nanos(sec))
}

/// Record a `Regexp.new` `timeout:` on the freshly built regexp. A
/// timeout that quantized to nothing is no timeout, so nothing is
/// stored and `#timeout` answers nil — as it does in CRuby.
fn store_regexp_timeout(_globals: &mut Globals, mut regexp: Value, nanos: u64) -> Result<()> {
    if nanos != 0 {
        regexp.as_regexp_inner_mut().set_timeout_nanos(nanos);
    }
    Ok(())
}

///
/// ### Regexp#timeout
/// - timeout -> Float | nil
///
/// The timeout this regexp was built with (`Regexp.new(src, timeout:)`),
/// or `nil` when it has none of its own. It does *not* fall back to the
/// global `Regexp.timeout`, which is consulted separately at match time.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Regexp/i/timeout.html]
#[monoruby_builtin]
fn regexp_inst_timeout(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    lfp.self_val().as_regexp_inner().check()?;
    Ok(timeout_value(
        lfp.self_val().as_regexp_inner().timeout_nanos(),
    ))
}

///
/// ### Regexp.timeout
/// - timeout -> Float | nil
///
/// Returns the global timeout (a Float), or `nil` when unset.
#[monoruby_builtin]
fn regexp_timeout_get(
    _: &mut Executor,
    _: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    Ok(timeout_value(REGEXP_GLOBAL_TIMEOUT.with(|t| t.get())))
}

///
/// ### Regexp.timeout=
/// - timeout=(sec) -> sec
///
/// Stores the global timeout (`nil` clears it); zero or negative raises
/// `ArgumentError` and leaves the old value standing. Answers the
/// argument, not the stored value.
#[monoruby_builtin]
fn regexp_timeout_set(
    vm: &mut Executor,
    globals: &mut Globals,
    _: Lfp,
    _: BytecodePtr,
    arg: Value,
) -> Result<Value> {
    let nanos = timeout_arg(vm, globals, arg)?;
    REGEXP_GLOBAL_TIMEOUT.with(|t| t.set(nanos));
    Ok(arg)
}

///
/// ### Regexp#~
/// - ~ self -> Integer | nil
///
/// Sugar for `self =~ $_`.
#[monoruby_builtin]
fn regexp_tilde(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    // `$_` is frame-local; read it from the calling scope's LEP
    // (the `~` builtin's own native frame is skipped).
    let target = vm.get_last_read_line();
    if target.is_nil() {
        vm.clear_capture_special_variables();
        return Ok(Value::nil());
    }
    let self_ = lfp.self_val();
    let regex = self_.is_regex().unwrap();
    prepare_subject_match(vm, globals, &regex, target)?;
    let s = match target.is_str() {
        Some(s) => s.to_string(),
        None => return Ok(Value::nil()),
    };
    let res = match regex.find_one(vm, &s, MatchOrigin::Regexp(self_))? {
        Some(mat) => Value::integer(s[..mat.start].chars().count() as i64),
        None => Value::nil(),
    };
    Ok(res)
}

///
/// ### Regexp#casefold?
/// - casefold? -> bool
///
/// True if the IGNORECASE flag is set.
#[monoruby_builtin]
fn casefold_p(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let regex = self_.is_regex().unwrap();
    regex.check()?;
    let on = regex.option() & naraku_regex::ONIG_OPTION_IGNORECASE != 0;
    Ok(Value::bool(on))
}

///
/// ### Regexp#encoding
/// - encoding -> Encoding
///
/// Returns the source encoding of the Regexp. monoruby tracks two
/// classes (UTF-8 and ASCII); Onigmo's `ASCII` mode corresponds to
/// either US-ASCII (when the source has no non-ASCII bytes) or
/// ASCII-8BIT (when it does).
#[monoruby_builtin]
fn encoding(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let self_ = lfp.self_val();
    let regex = self_.is_regex().unwrap();
    let enc = regexp_encoding_value(globals, &regex);
    Ok(enc)
}

///
/// ### Regexp#fixed_encoding?
/// - fixed_encoding? -> bool
///
/// True if the regex has a fixed encoding (FIXEDENCODING option set,
/// or the source contains non-ASCII bytes that pin the encoding).
#[monoruby_builtin]
fn fixed_encoding_p(
    _: &mut Executor,
    _: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let regex = self_.is_regex().unwrap();
    Ok(Value::bool(regex.fixed_encoding()))
}

///
/// ### Regexp#named_captures
/// - named_captures -> Hash
///
/// Returns a Hash mapping each capture group name to an Array of
/// the indexes that name refers to (capture-name aliasing in Onigmo).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Regexp/i/named_captures.html]
#[monoruby_builtin]
fn named_captures(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    let self_ = lfp.self_val();
    let regex = self_.as_regexp_inner();
    regex.check()?;
    let mut map = RubyMap::default();
    for name in regex.unique_capture_names() {
        let members = regex.get_group_members(name);
        let arr = Value::array_from_iter(members.iter().map(|i| Value::integer(*i as i64)));
        // CRuby's `reg_named_captures_iter` keys the Hash by a plain
        // `rb_str_new`: the name's bytes as a BINARY String.
        let key = Value::string_from_inner(RStringInner::from_encoding(
            name,
            crate::value::Encoding::Ascii8,
        ));
        map.insert(key, arr, vm, globals)?;
    }
    Ok(Value::hash(map))
}

/// Resolve the `Encoding::<NAME>` Value for a `RegexpInner`.
/// Reads the declared (CRuby-visible) encoding `RegexpInner` set
/// at construction time — this honours `n`/`u`/`e`/`s` modifiers
/// and the source-string's own encoding tag, which the older
/// "infer from `OnigmoEncoding` + content scan" path couldn't
/// distinguish.
fn regexp_encoding_value(globals: &Globals, regex: &RegexpInner) -> Value {
    let enc_class = encoding::encoding_class(globals);
    // An allocated-but-uninitialized Regexp (`Regexp.allocate`) has no
    // source yet; CRuby reports its encoding as BINARY (ASCII-8BIT).
    let encoding = if regex.initialized() {
        regex.declared_encoding()
    } else {
        crate::value::Encoding::Ascii8
    };
    let const_name = encoding::encoding_constant_name(encoding);
    globals
        .store
        .get_constant_noautoload(enc_class, IdentId::get_id(const_name))
        .unwrap_or(Value::nil())
}

#[cfg(test)]
mod tests;
