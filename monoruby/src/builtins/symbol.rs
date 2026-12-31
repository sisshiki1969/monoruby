use super::*;
use crate::ast::CmpKind;
use jitgen::{AbstractState, JitContext};

//
// Symbol class
//

pub(super) fn init(globals: &mut Globals) {
    globals.define_builtin_class_under_obj("Symbol", SYMBOL_CLASS, None);
    globals.store[SYMBOL_CLASS].clear_alloc_func();
    globals.define_builtin_class_func(SYMBOL_CLASS, "all_symbols", all_symbols, 0);
    globals.define_builtin(SYMBOL_CLASS, builtin_sig("<=>", CMP_SIG));
    globals.define_builtin(
        SYMBOL_CLASS,
        builtin_sig("===", EQ_SIG).inline(inline_gen2!(symbol_eq)),
    );
    // No `Symbol#!=`, as in CRuby: `sym != x` is `BasicObject#!=`, whose
    // inline generator (`object_ne`) compares the two words while `==`
    // still resolves to this builtin.
    let eq_fid = globals.define_builtin(
        SYMBOL_CLASS,
        builtin_sig("==", EQ_SIG).inline(inline_gen2!(symbol_eq)),
    );
    globals.store.set_symbol_eq_fid(eq_fid);
    globals.define_builtin(
        SYMBOL_CLASS,
        builtin("to_s", sym_to_s, 0).inline(inline_gen2!(symbol_to_s_gen)),
    );
    globals.define_builtin(
        SYMBOL_CLASS,
        builtin("name", sym_name, 0).inline(inline_gen2!(symbol_name_gen)),
    );
    globals.define_builtin_func(SYMBOL_CLASS, "inspect", sym_inspect, 0);
    let to_proc_fid = globals.define_builtin_func(SYMBOL_CLASS, "to_proc", sym_to_proc, 0);
    globals.store.set_symbol_to_proc_fid(to_proc_fid);
    // Regexp-matching delegations. These are native (not the pure-Ruby
    // `to_s.=~` forms in builtins/symbol.rb) specifically so that `$~`
    // and the BACK_REF / NTH_REF family land on the *caller's* LEP.
    // `$~` is frame-local; a Ruby-level `def =~(o); to_s =~ o; end`
    // would set it on the Symbol method's own (discarded) frame, so the
    // caller would never see it (CRuby keeps these as C functions for
    // the same reason). `current_lep` skips native frames, so delegating
    // to the `String#…` builtin from here writes `$~` to the caller.
    globals.define_builtin(SYMBOL_CLASS, builtin_sig("=~", SYM_MATCH_OP_SIG));
    globals.define_builtin(
        SYMBOL_CLASS,
        builtin_sig("[]", SYM_AREF_SIG).aliases(&["slice"]),
    );
    globals.define_builtin(SYMBOL_CLASS, builtin_sig("match", SYM_MATCH_SIG));
    // The rest of the String-like methods. They are native for a
    // different reason: CRuby runs them on the Symbol's own name
    // (`rb_sym2str`), so a program that redefines `Symbol#to_s` does not
    // change what `:a.upcase` or `:a.size` answer (#1929) — which a
    // `to_s.upcase.to_sym` in Ruby cannot promise.
    globals.define_builtin(SYMBOL_CLASS, builtin_sig("match?", SYM_MATCH_P_SIG));
    globals.define_builtin(
        SYMBOL_CLASS,
        builtin("length", sym_length, 0).aliases(&["size"]),
    );
    globals.define_builtin_func(SYMBOL_CLASS, "empty?", sym_empty, 0);
    globals.define_builtin_func(SYMBOL_CLASS, "encoding", sym_encoding, 0);
    globals.define_builtin(SYMBOL_CLASS, builtin_sig("upcase", SYM_UPCASE_SIG));
    globals.define_builtin(SYMBOL_CLASS, builtin_sig("downcase", SYM_DOWNCASE_SIG));
    globals.define_builtin(SYMBOL_CLASS, builtin_sig("capitalize", SYM_CAPITALIZE_SIG));
    globals.define_builtin(SYMBOL_CLASS, builtin_sig("swapcase", SYM_SWAPCASE_SIG));
    globals.define_builtin(
        SYMBOL_CLASS,
        builtin("succ", sym_succ, 0).aliases(&["next"]),
    );
    globals.define_builtin(SYMBOL_CLASS, builtin_sig("casecmp", SYM_CASECMP_SIG));
    globals.define_builtin(SYMBOL_CLASS, builtin_sig("casecmp?", SYM_CASECMP_P_SIG));
    globals.define_builtin(SYMBOL_CLASS, builtin_sig("start_with?", SYM_START_WITH_SIG));
    globals.define_builtin(SYMBOL_CLASS, builtin_sig("end_with?", SYM_END_WITH_SIG));
    // Symbol.new is undefined (raises NoMethodError). Insert the undef
    // tombstone directly: `Class#new` is now the Ruby trampoline defined
    // later by startup.rb, so there is no `new` to look up yet — but the
    // tombstone must still shadow it once defined.
    let meta = globals.store.get_metaclass(SYMBOL_CLASS).id();
    globals
        .store
        .add_empty_method(meta, IdentId::NEW, Visibility::Undefined);
}

///
/// ### Symbol#to_s
///
/// - to_s -> String
///
/// Returns the name of the symbol as a string. ASCII-only symbols return a
/// US-ASCII encoded string. The returned String is "chilled": it behaves as
/// mutable but emits a one-shot deprecation warning on first mutation
/// (matching CRuby's `rb_sym_to_s`).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/to_s.html]
#[monoruby_builtin]
fn sym_to_s(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(runtime_symbol_to_string(globals, lfp.self_val(), None))
}

/// Also the JIT fallback for non-local IDs, long names and allocator refill.
pub(crate) extern "C" fn runtime_symbol_to_string(
    globals: &mut Globals,
    receiver: Value,
    local: Option<Value>,
) -> Value {
    let name = local.unwrap_or_else(|| symbol_name(globals, receiver.symbol_word().unwrap()));
    // A fresh String, sharing the frozen name until the first write.
    // string_copy_inner copies inline names and fstrings without room
    // for a C terminator, and records the GC root for shared buffers.
    chilled_string(crate::value::rvalue::string_copy_inner(name))
}

/// Allocation fallback used only by the JIT for inline-sized literals.
pub(crate) extern "C" fn symbol_to_string(receiver: Value) -> Value {
    chilled_string(symbol_string_inner(receiver.symbol_word().unwrap()))
}

#[inline]
fn chilled_string(inner: RStringInner) -> Value {
    let mut result = Value::string_from_inner(inner);
    result.set_chilled();
    result
}

fn symbol_to_s_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let site = &store[callid];
    if !site.is_simple() || site.pos_num != 0 || crate::value::debug_frozen_string_log() {
        return false;
    }
    // Short literals need no lookup. Long literals use the same
    // VM-local cache as a variable, including pre-registered names.
    if let Some(sym) = state.is_symbol_literal(site.recv)
        && let Some(data) = sym.with_symbol_bytes(|bytes, enc| {
            if bytes.len() > STRING_INLINE_CAP {
                return None;
            }
            RStringInner::from_encoding(bytes, enc).inline_copyable()
        })
    {
        let using_fpr = state.get_using_fpr(ir);
        ir.inline(move |r#gen, _, _, _| r#gen.emit_symbol_to_s(Value::symbol(sym), data, using_fpr));
        state.def_reg2acc_class(ir, GP::Rax, site.dst, STRING_CLASS);
    } else {
        inline_symbol_name(state, ir, site, true);
    }
    true
}

fn symbol_name_gen(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    _: &JitContext,
    store: &Store,
    callid: CallSiteId,
    _: Option<CachedClass>,
    _: Option<CachedClass>,
) -> bool {
    let site = &store[callid];
    if !site.is_simple() || site.pos_num != 0 {
        return false;
    }
    inline_symbol_name(state, ir, site, false);
    true
}

fn inline_symbol_name(state: &mut AbstractState, ir: &mut AsmIr, site: &CallSiteInfo, copy: bool) {
    state.load(ir, site.recv, GP::Rsi);
    let using_fpr = state.get_using_fpr(ir);
    ir.inline(move |r#gen, _, _, _| r#gen.emit_symbol_name(copy, using_fpr));
    state.def_reg2acc_class(ir, GP::Rax, site.dst, STRING_CLASS);
}

/// The String content of `Symbol#to_s`, without the object: the name's
/// bytes under the symbol's encoding.
pub(crate) fn symbol_string_inner(sym: IdentId) -> RStringInner {
    sym.with_symbol_bytes(RStringInner::from_encoding)
}

///
/// ### Symbol#name
///
/// - name -> String
///
/// Returns a frozen string corresponding to the symbol's name.
/// Returns the same object for the same symbol.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/name.html]
#[monoruby_builtin]
fn sym_name(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    Ok(runtime_symbol_name(globals, lfp.self_val()))
}

pub(crate) extern "C" fn runtime_symbol_name(globals: &mut Globals, receiver: Value) -> Value {
    symbol_name(globals, receiver.symbol_word().unwrap())
}

#[inline]
pub(crate) fn symbol_name(globals: &mut Globals, sym: IdentId) -> Value {
    if sym.high() {
        sym.runtime_name()
    } else {
        globals.symbol_names.get_or_insert(sym)
    }
}

///
/// ### Symbol#inspect
///
/// - inspect -> String
///
/// Returns a string representation of the symbol as a symbol literal.
/// Names that are not valid simple identifiers / operators / global-ivar-cvar
/// forms are wrapped in `:"..."` with string-style escaping.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/inspect.html]
#[monoruby_builtin]
fn sym_inspect(_: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let sym = lfp.self_val().symbol_word().unwrap();
    if let Some(inner) = crate::value::inspect_symbol_in_resenc(sym, &globals.store) {
        return Ok(Value::string_from_inner(inner));
    }
    let s = inspect_symbol(sym, globals.store.inspect_escape());
    // CRuby's `sym_inspect`: a name that needs no quoting is copied in
    // the symbol's own encoding (`:a.inspect` is US-ASCII whatever
    // `default_external` says, #1841); a quoted one is `String#inspect`'s
    // rendering, in the result encoding.
    if !s.starts_with(":\"") {
        let enc = symbol_string_inner(sym).encoding();
        return Ok(Value::string_from_inner(RStringInner::from_encoding(
            s.as_bytes(),
            enc,
        )));
    }
    Ok(crate::builtins::encoding::inspect_result(globals, s))
}

///
/// ### Symbol#to_proc
///
/// - to_proc -> Proc
///
/// Returns a Proc object whose parameters are `[[:req], [:rest]]` and whose
/// `source_location` is `nil`, matching CRuby's C-level implementation.
/// When invoked with `(recv, *args, &blk)`, it calls `recv.public_send(self,
/// *args, &blk)`.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/to_proc.html]
#[monoruby_builtin]
fn sym_to_proc(
    _: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    pc: BytecodePtr,
) -> Result<Value> {
    // One Proc per symbol, over that symbol's one frame: `to_proc` on a
    // symbol answers the same object every time, as CRuby's does.
    Ok(globals.symbol_proc(lfp.self_val().as_symbol(), pc))
}

/// The String methods a Symbol method of the same name runs on its name.
///
/// CRuby's `sym_upcase`, `sym_aref`, `sym_match`, … call the C functions
/// behind `String#upcase`, `#[]`, `#match` on `rb_sym2str(sym)`: neither
/// a redefined `Symbol#to_s` nor a redefined `String#upcase` is seen.
/// So the receiver is built from the name ([`symbol_string_inner`]), and
/// the method is String's builtin, by `FuncId`
/// ([`Store::symbol_string_method`]) rather than by a lookup.
#[derive(Clone, Copy)]
pub(crate) enum SymStr {
    MatchOp,
    Aref,
    Match,
    MatchP,
    Encoding,
    Upcase,
    Downcase,
    Capitalize,
    Swapcase,
    Succ,
    Casecmp,
    CasecmpP,
}

/// The names of [`SymStr`], in its order.
pub(crate) const SYMBOL_STRING_METHODS: [&str; 12] = [
    "=~",
    "[]",
    "match",
    "match?",
    "encoding",
    "upcase",
    "downcase",
    "capitalize",
    "swapcase",
    "succ",
    "casecmp",
    "casecmp?",
];

/// The String a Symbol method works on: the name, in the symbol's
/// encoding. What `Symbol#to_s` answers while nobody has redefined it,
/// less the chilled flag.
fn sym_string(sym: Value) -> Value {
    Value::string_from_inner(symbol_string_inner(sym.symbol_word().unwrap()))
}

/// Run String's builtin `which` on the name of `sym`.
fn sym_string_call(
    vm: &mut Executor,
    globals: &mut Globals,
    sym: Value,
    which: SymStr,
    args: &[Value],
    bh: Option<BlockHandler>,
) -> Result<Value> {
    let recv = sym_string(sym);
    let func_id = match globals.store.symbol_string_method(which) {
        Some(func_id) => func_id,
        // The core library is still loading: what the name resolves to
        // is the builtin.
        None => {
            let name = IdentId::get_id(SYMBOL_STRING_METHODS[which as usize]);
            vm.find_method(globals, recv, name, true)?
        }
    };
    vm.invoke_func_inner(globals, func_id, recv, args, bh, None)
}

/// [`sym_string_call`] for the methods that answer a Symbol: the String
/// result, interned (`rb_str_intern`).
fn sym_string_map(
    vm: &mut Executor,
    globals: &mut Globals,
    sym: Value,
    which: SymStr,
    args: &[Value],
) -> Result<Value> {
    let s = sym_string_call(vm, globals, sym, which, args, None)?;
    Ok(Value::symbol(crate::builtins::string::runtime_symbol(
        &globals.store,
        s.as_rstring_inner(),
    )?))
}

///
/// ### Symbol#=~
///
/// - self =~ other -> Integer | nil
///
/// `name =~ other`; native so `$~` is set on the caller.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/=3d=7e.html]
#[monoruby_builtin]
fn sym_match_op(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    sym_string_call(
        vm,
        globals,
        lfp.self_val(),
        SymStr::MatchOp,
        &[arg0],
        None,
    )
}

///
/// ### Symbol#[] / Symbol#slice
///
/// - self[*args] -> String | nil
///
/// `name[*args]`; native so a Regexp index sets `$~` on the caller.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/=5b=5d.html]
#[monoruby_builtin]
fn sym_aref(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    let mut args: Vec<Value> = vec![arg0];
    if let Some(a1) = arg1 {
        args.push(a1);
    }
    sym_string_call(vm, globals, lfp.self_val(), SymStr::Aref, &args, None)
}

///
/// ### Symbol#match
///
/// - match(pattern, pos = 0) -> MatchData | nil
/// - match(pattern, pos = 0) { |m| ... } -> object | nil
///
/// `name.match(...)`; native so `$~` is set on the caller.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/match.html]
#[monoruby_builtin]
fn sym_match(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    let mut args: Vec<Value> = vec![arg0];
    if let Some(pos) = arg1 {
        args.push(pos);
    }
    sym_string_call(
        vm,
        globals,
        lfp.self_val(),
        SymStr::Match,
        &args,
        lfp.block(),
    )
}

///
/// ### Symbol#match?
///
/// - match?(pattern, pos = 0) -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/match=3f.html]
#[monoruby_builtin]
fn sym_match_p(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
    arg1: Option<Value>,
) -> Result<Value> {
    let mut args: Vec<Value> = vec![arg0];
    if let Some(pos) = arg1 {
        args.push(pos);
    }
    sym_string_call(vm, globals, lfp.self_val(), SymStr::MatchP, &args, None)
}

///
/// ### Symbol#length
///
/// - length -> Integer
/// - size -> Integer
///
/// The number of characters of the name.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/length.html]
#[monoruby_builtin]
fn sym_length(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let inner = symbol_string_inner(lfp.self_val().symbol_word().unwrap());
    Ok(Value::integer(inner.char_length() as i64))
}

///
/// ### Symbol#empty?
///
/// - empty? -> bool
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/empty=3f.html]
#[monoruby_builtin]
fn sym_empty(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let empty = lfp
        .self_val()
        .symbol_word()
        .unwrap()
        .with_symbol_bytes(|bytes, _| bytes.is_empty());
    Ok(Value::bool(empty))
}

///
/// ### Symbol#encoding
///
/// - encoding -> Encoding
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/encoding.html]
#[monoruby_builtin]
fn sym_encoding(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
) -> Result<Value> {
    sym_string_call(vm, globals, lfp.self_val(), SymStr::Encoding, &[], None)
}

///
/// ### Symbol#upcase
///
/// - upcase(*options) -> Symbol
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/upcase.html]
#[monoruby_builtin]
fn sym_upcase(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    sym_string_map(vm, globals, lfp.self_val(), SymStr::Upcase, &args)
}

///
/// ### Symbol#downcase
///
/// - downcase(*options) -> Symbol
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/downcase.html]
#[monoruby_builtin]
fn sym_downcase(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    sym_string_map(vm, globals, lfp.self_val(), SymStr::Downcase, &args)
}

///
/// ### Symbol#capitalize
///
/// - capitalize(*options) -> Symbol
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/capitalize.html]
#[monoruby_builtin]
fn sym_capitalize(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    sym_string_map(vm, globals, lfp.self_val(), SymStr::Capitalize, &args)
}

///
/// ### Symbol#swapcase
///
/// - swapcase(*options) -> Symbol
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/swapcase.html]
#[monoruby_builtin]
fn sym_swapcase(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[rest] args: Array,
) -> Result<Value> {
    sym_string_map(vm, globals, lfp.self_val(), SymStr::Swapcase, &args)
}

///
/// ### Symbol#succ
///
/// - succ -> Symbol
/// - next -> Symbol
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/succ.html]
#[monoruby_builtin]
fn sym_succ(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    sym_string_map(vm, globals, lfp.self_val(), SymStr::Succ, &[])
}

///
/// ### Symbol#casecmp
///
/// - casecmp(other) -> -1 | 0 | 1 | nil
///
/// `nil` unless `other` is a Symbol.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/casecmp.html]
#[monoruby_builtin]
fn sym_casecmp(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    if arg0.symbol_word().is_none() {
        return Ok(Value::nil());
    }
    let other = sym_string(arg0);
    sym_string_call(vm, globals, lfp.self_val(), SymStr::Casecmp, &[other], None)
}

///
/// ### Symbol#casecmp?
///
/// - casecmp?(other) -> bool | nil
///
/// `nil` unless `other` is a Symbol.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/casecmp=3f.html]
#[monoruby_builtin]
fn sym_casecmp_p(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    arg0: Value,
) -> Result<Value> {
    if arg0.symbol_word().is_none() {
        return Ok(Value::nil());
    }
    let other = sym_string(arg0);
    sym_string_call(
        vm,
        globals,
        lfp.self_val(),
        SymStr::CasecmpP,
        &[other],
        None,
    )
}

///
/// ### Symbol#start_with?
///
/// - start_with?(*prefixes) -> bool
///
/// `to_s.start_with?(*prefixes)` run directly on the name's bytes (no
/// String, no rest Array); native so a Regexp prefix sets `$~` on the
/// caller.
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/start_with=3f.html]
#[monoruby_builtin]
fn sym_start_with(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] prefixes: &[Value],
) -> Result<Value> {
    let inner = symbol_string_inner(lfp.self_val().symbol_word().unwrap());
    crate::builtins::string::string_start_with(vm, globals, &inner, Value::nil(), prefixes)
}

///
/// ### Symbol#end_with?
///
/// - end_with?(*suffixes) -> bool
///
/// `to_s.end_with?(*suffixes)` run directly on the name's bytes. Hot in
/// Rails (`name.end_with?("=")` in attribute and option dispatch).
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/end_with=3f.html]
#[monoruby_builtin]
fn sym_end_with(
    vm: &mut Executor,
    globals: &mut Globals,
    lfp: Lfp,
    _: BytecodePtr,
    #[variadic] suffixes: &[Value],
) -> Result<Value> {
    let inner = symbol_string_inner(lfp.self_val().symbol_word().unwrap());
    crate::builtins::string::string_end_with(vm, globals, &inner, suffixes)
}

///
/// ### Symbol.all_symbols
///
/// - Symbol.all_symbols -> [Symbol]
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/s/all_symbols.html]
#[monoruby_builtin]
fn all_symbols(_: &mut Executor, _: &mut Globals, _lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let symbols: Vec<Value> = IdentId::all_symbols()
        .into_iter()
        .map(Value::symbol)
        .collect();
    Ok(Value::array_from_vec(symbols))
}

///
/// ### Symbol#<=>
///
/// - self <=> other -> -1 | 0 | 1 | nil
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/=3c=3d=3e.html]
#[monoruby_builtin]
fn cmp(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr, rhs: Value) -> Result<Value> {
    let lhs = lfp.self_val();
    match (lhs.symbol_word().unwrap(), rhs.symbol_word()) {
        (lhs, Some(rhs)) => Ok(Value::from_ord(lhs.compare(&rhs))),
        (_, None) => Ok(Value::nil()),
    }
}

///
/// ### Symbol#==
///
/// - self == other -> true | false
///
/// [https://docs.ruby-lang.org/ja/latest/method/Symbol/i/=3d=3d.html]
#[monoruby_builtin]
fn eq(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr, rhs: Value) -> Result<Value> {
    let lhs = lfp.self_val();
    match (lhs.symbol_word().unwrap(), rhs.symbol_word()) {
        (lhs, Some(rhs)) => Ok(Value::bool(lhs == rhs)),
        (_, None) => Ok(Value::bool(false)),
    }
}

///
/// JIT-inline `Symbol#==` / `#===`. A Symbol is an immediate and equal only
/// to itself, so the answer is a compare of the raw words, whatever the
/// argument is. `case sym when :a ...` tests each `when` this way; the
/// compare feeds the branch directly.
///
/// Also the inline form of every other `==` that is object identity
/// (`BasicObject#==` / `equal?`, `Module#==`).
///
pub(super) fn symbol_eq(
    state: &mut AbstractState,
    ir: &mut AsmIr,
    ctx: &JitContext,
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
        dst, recv, args, ..
    } = *callsite;
    if let (Some(lhs), Some(rhs)) = (state.is_symbol_literal(recv), state.is_symbol_literal(args)) {
        if let Some(dst) = dst {
            state.def_C(dst, Immediate::bool(lhs == rhs));
        }
        return true;
    }
    if let Some(dst) = ctx.wants_cond_flags(dst) {
        let flags = state.gen_identity_cmp_flags(ir, CmpKind::Eq, dst, recv, args);
        ctx.set_cond_flags(dst, flags);
        return true;
    }
    state.gen_identity_cmp(ir, CmpKind::Eq, dst, recv, args);
    true
}

#[cfg(test)]
mod tests;
