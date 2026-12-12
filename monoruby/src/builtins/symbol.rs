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
    globals.define_builtin_func(SYMBOL_CLASS, "<=>", cmp, 1);
    globals.define_builtin(
        SYMBOL_CLASS,
        builtin("===", eq, 1).inline(inline_gen2!(symbol_eq)),
    );
    // No `Symbol#!=`, as in CRuby: `sym != x` is `BasicObject#!=`, whose
    // inline generator (`object_ne`) compares the two words while `==`
    // still resolves to this builtin.
    let eq_fid = globals.define_builtin(
        SYMBOL_CLASS,
        builtin("==", eq, 1).inline(inline_gen2!(symbol_eq)),
    );
    globals.store.set_symbol_eq_fid(eq_fid);
    globals.define_builtin_func(SYMBOL_CLASS, "to_s", sym_to_s, 0);
    globals.define_builtin_func(SYMBOL_CLASS, "name", sym_name, 0);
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
    globals.define_builtin_func(SYMBOL_CLASS, "=~", sym_match_op, 1);
    globals.define_builtin(
        SYMBOL_CLASS,
        builtin("[]", sym_aref, 1).max(2).aliases(&["slice"]),
    );
    globals.define_builtin(SYMBOL_CLASS, builtin("match", sym_match, 1).max(2));
    // The rest of the String-like methods. They are native for a
    // different reason: CRuby runs them on the Symbol's own name
    // (`rb_sym2str`), so a program that redefines `Symbol#to_s` does not
    // change what `:a.upcase` or `:a.size` answer (#1929) — which a
    // `to_s.upcase.to_sym` in Ruby cannot promise.
    globals.define_builtin(SYMBOL_CLASS, builtin("match?", sym_match_p, 1).max(2));
    globals.define_builtin(
        SYMBOL_CLASS,
        builtin("length", sym_length, 0).aliases(&["size"]),
    );
    globals.define_builtin_func(SYMBOL_CLASS, "empty?", sym_empty, 0);
    globals.define_builtin_func(SYMBOL_CLASS, "encoding", sym_encoding, 0);
    globals.define_builtin(SYMBOL_CLASS, builtin("upcase", sym_upcase, 0).rest());
    globals.define_builtin(SYMBOL_CLASS, builtin("downcase", sym_downcase, 0).rest());
    globals.define_builtin(
        SYMBOL_CLASS,
        builtin("capitalize", sym_capitalize, 0).rest(),
    );
    globals.define_builtin(SYMBOL_CLASS, builtin("swapcase", sym_swapcase, 0).rest());
    globals.define_builtin(
        SYMBOL_CLASS,
        builtin("succ", sym_succ, 0).aliases(&["next"]),
    );
    globals.define_builtin_func(SYMBOL_CLASS, "casecmp", sym_casecmp, 1);
    globals.define_builtin_func(SYMBOL_CLASS, "casecmp?", sym_casecmp_p, 1);
    globals.define_builtin(
        SYMBOL_CLASS,
        builtin("start_with?", sym_start_with, 0).variadic(),
    );
    globals.define_builtin(
        SYMBOL_CLASS,
        builtin("end_with?", sym_end_with, 0).variadic(),
    );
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
fn sym_to_s(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let inner = symbol_string_inner(lfp.self_val().as_symbol());
    let mut result = Value::string_from_inner(inner);
    result.set_chilled();
    Ok(result)
}

/// The String content of `Symbol#to_s`, without the object: the name's
/// bytes under the symbol's encoding.
pub(crate) fn symbol_string_inner(sym: IdentId) -> RStringInner {
    // Borrow the name in place: cloning it cost a `String` malloc + free
    // on every `Symbol#to_s` on top of the result's own buffer.
    sym.with_ident_name(|ident_name, recorded| {
        let (bytes, default_enc) = match ident_name {
            IdentName::Utf8(s) => {
                let enc = if s.is_ascii() {
                    Encoding::UsAscii
                } else {
                    Encoding::UTF8
                };
                (s.as_bytes(), enc)
            }
            IdentName::Bytes(b) => (b.as_slice(), Encoding::Ascii8),
        };
        // A recorded source encoding (set by `String#to_sym` for
        // UTF-16/32 etc.) overrides the byte-derived default.
        let enc = recorded.unwrap_or(default_enc);
        RStringInner::from_encoding(bytes, enc)
    })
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
    let sym = lfp.self_val().as_symbol();
    if let Some(&v) = globals.symbol_names.get(&sym) {
        return Ok(v);
    }
    let ident_name = sym.get_ident_name_clone();
    let (bytes, default_enc) = match &ident_name {
        IdentName::Utf8(s) => {
            let enc = if s.is_ascii() {
                Encoding::UsAscii
            } else {
                Encoding::UTF8
            };
            (s.as_bytes(), enc)
        }
        IdentName::Bytes(b) => (b.as_slice(), Encoding::Ascii8),
    };
    let enc = sym.symbol_encoding().unwrap_or(default_enc);
    let inner = RStringInner::from_encoding(bytes, enc);
    let mut v = Value::string_from_inner(inner);
    // The symbol's own fstring (`rb_sym2str`): frozen, shared by every
    // `name` call, and without a singleton class.
    v.set_fstring();
    globals.symbol_names.insert(sym, v);
    Ok(v)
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
    let sym = lfp.self_val().as_symbol();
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
    Value::string_from_inner(symbol_string_inner(sym.as_symbol()))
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
    Ok(Value::symbol(crate::builtins::string::intern_string(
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
) -> Result<Value> {
    sym_string_call(
        vm,
        globals,
        lfp.self_val(),
        SymStr::MatchOp,
        &[lfp.arg(0)],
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
fn sym_aref(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let mut args: Vec<Value> = vec![lfp.arg(0)];
    if let Some(a1) = lfp.try_arg(1) {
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
fn sym_match(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let mut args: Vec<Value> = vec![lfp.arg(0)];
    if let Some(pos) = lfp.try_arg(1) {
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
) -> Result<Value> {
    let mut args: Vec<Value> = vec![lfp.arg(0)];
    if let Some(pos) = lfp.try_arg(1) {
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
    let inner = symbol_string_inner(lfp.self_val().as_symbol());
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
        .as_symbol()
        .with_ident_name(|name, _| match name {
            IdentName::Utf8(s) => s.is_empty(),
            IdentName::Bytes(b) => b.is_empty(),
        });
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
fn sym_upcase(vm: &mut Executor, globals: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let args = lfp.arg(0).as_array();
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
) -> Result<Value> {
    let args = lfp.arg(0).as_array();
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
) -> Result<Value> {
    let args = lfp.arg(0).as_array();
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
) -> Result<Value> {
    let args = lfp.arg(0).as_array();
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
) -> Result<Value> {
    if lfp.arg(0).try_symbol().is_none() {
        return Ok(Value::nil());
    }
    let other = sym_string(lfp.arg(0));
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
) -> Result<Value> {
    if lfp.arg(0).try_symbol().is_none() {
        return Ok(Value::nil());
    }
    let other = sym_string(lfp.arg(0));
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
) -> Result<Value> {
    let inner = symbol_string_inner(lfp.self_val().as_symbol());
    let args = lfp.variadic_args();
    crate::builtins::string::string_start_with(vm, globals, &inner, Value::nil(), &args)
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
) -> Result<Value> {
    let inner = symbol_string_inner(lfp.self_val().as_symbol());
    let args = lfp.variadic_args();
    crate::builtins::string::string_end_with(vm, globals, &inner, &args)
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
fn cmp(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let lhs = lfp.self_val();
    let rhs = lfp.arg(0);
    match (lhs.as_symbol(), rhs.try_symbol()) {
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
fn eq(_: &mut Executor, _: &mut Globals, lfp: Lfp, _: BytecodePtr) -> Result<Value> {
    let lhs = lfp.self_val();
    let rhs = lfp.arg(0);
    match (lhs.as_symbol(), rhs.try_symbol()) {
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
mod tests {
    use crate::tests::*;
    #[test]
    fn symbol_cmp() {
        run_binop_tests2(
            &[":aaa", ":xxx", ":妖精"],
            &["<=>", "===", "==", "!="],
            &[":aaa", ":xxx", "nil", "3"],
        );
    }

    /// CRuby defines no `Symbol#!=`: `sym != x` is `BasicObject#!=` (#1938).
    #[test]
    fn symbol_has_no_neq_of_its_own() {
        run_test_once(
            r##"
        [
          Symbol.instance_method(:!=).owner,
          :a.method(:!=).owner,
          Symbol.instance_methods(false).include?(:!=),
          Symbol.method_defined?(:!=),
        ]
        "##,
        );
    }

    /// `sym != x` at a site that has only seen Symbol receivers is a compare
    /// of the two words in JIT code (the default `!=`'s inline generator),
    /// fused into the branch of an `if`, whatever the argument is.
    #[test]
    fn symbol_neq_jit_inline() {
        run_test(
            r##"
        def ne(x, y) = [x != y, x != :a, :a != x, x.!=(y)]
        def br(x, y)
          if x != y then 1 else 2 end
        end
        def cnt(x, ys)
          n = 0
          ys.each { |y| n += 1 if x != y }
          n
        end
        def lit
          a = :a
          [a != :a, a != :b]
        end
        syms = [:a, :b, :c]
        others = [:a, :b, nil, 1, "a", 1.5, []]
        first = nil
        unstable = 0
        30.times do
          res = []
          syms.each { |x| others.each { |y| res << ne(x, y) << br(x, y) } }
          res << cnt(:a, others) << cnt(:b, syms) << lit
          first ||= res
          unstable += 1 unless res == first
        end
        [first, unstable]
        "##,
        );
    }

    /// `!=` is `!(a == b)`: a redefined `Symbol#==` changes its answer, at a
    /// site compiled before the redefinition and at one compiled under it,
    /// and a `Symbol#!=` defined later is called.
    #[test]
    fn symbol_neq_sees_redefined_eq() {
        run_test_once(
            r##"
        def ne(x, y) = x != y
        def br(x, y)
          if x != y then 1 else 2 end
        end
        res = []
        30.times { res << ne(:a, :a) << ne(:a, :b) << br(:a, :a) << br(:a, :b) }
        class Symbol
          alias_method :__sym_eq, :==
          def ==(o) = false
        end
        res << ne(:a, :a) << ne(:a, :b) << br(:a, :a) << br(:a, :b)
        def ne2(x, y) = x != y
        def br2(x, y)
          if x != y then 1 else 2 end
        end
        30.times { res << ne2(:a, :a) << ne2(:a, :b) << br2(:a, :a) << br2(:a, :b) }
        class Symbol
          alias_method :==, :__sym_eq
          remove_method :__sym_eq
        end
        30.times { res << ne(:a, :a) << ne2(:a, :a) << br(:a, :a) << br2(:a, :b) }
        class Symbol
          def !=(o) = :custom
        end
        res << ne(:a, :a) << ne2(:a, :b) << br(:a, :a) << br2(:a, :b)
        class Symbol
          remove_method :!=
        end
        30.times { res << ne(:a, :a) << ne2(:a, :b) << br(:a, :a) << br2(:a, :b) }
        res
        "##,
        );
    }

    /// A site that has seen receivers of many classes compares through the
    /// generic helper, which computes `!(a == b)` for the default `!=`: a
    /// redefined `Symbol#==` is seen there.
    #[test]
    fn symbol_neq_in_generic_comparison() {
        run_test_once(
            r##"
        def any_ne(a, b) = a != b
        vals = [nil, :a, :b, true, 1, 2.5, "a", [1], {}, 1..2, Object.new, 1r]
        r = []
        5.times { vals.each { |y| vals.each { |x| r << any_ne(x, y) } } }
        class Symbol
          alias_method :__sym_eq, :==
          def ==(o) = false
        end
        res = [any_ne(:a, :a), any_ne(:a, :b), any_ne(:a, 1)]
        class Symbol
          alias_method :==, :__sym_eq
          remove_method :__sym_eq
        end
        r << res << any_ne(:a, :a) << any_ne(:a, :b)
        r
        "##,
        );
    }

    /// `Symbol#==` / `#===` are an identity compare in JIT code, fused
    /// into the branch of a `case` / `if`.
    #[test]
    fn symbol_eq_jit_inline() {
        run_test(
            r##"
        def kind(x)
          case x
          when :a then 1
          when :b then 2
          else 3
          end
        end
        def eq(x, y) = [x == y, x === y, x == :a, :a == x, (x == y) ? 1 : 0]
        res = []
        30.times do
          res << [kind(:a), kind(:b), kind(:c), kind(1), kind(nil), kind("a")]
          res << eq(:a, :a) + eq(:a, :b) + eq(:a, 1) + eq(:a, nil)
        end
        res
        "##,
        );
    }

    #[test]
    fn symbol_eq_redefined_after_jit() {
        run_test_once(
            r##"
        def kind(x)
          case x
          when :a then 1
          else 2
          end
        end
        def eq(x) = x == :b
        res = []
        30.times { res << kind(:a) << kind(:z) << eq(:b) << eq(:c) }
        class Symbol
          def ===(other) = true
          def ==(other) = :redefined
        end
        res << kind(:a) << kind(:z) << eq(:b) << eq(:c)
        res
        "##,
        );
    }

    #[test]
    fn symbol_match() {
        run_tests(&[
            r#":hello.match?(/ell/)"#,
            r#":hello.match?(/xyz/)"#,
            r#":hello.match?(/\A[a-z]+\z/)"#,
        ]);
    }

    #[test]
    fn symbol_methods() {
        run_tests(&[
            r#":hello.upcase"#,
            r#":hello.downcase"#,
            r#":hello.capitalize"#,
            r#":hElLo.swapcase"#,
            r#":hello.size"#,
            r#":hello.length"#,
            r#":hello.empty?"#,
            r#":"".empty?"#,
            r#":hello.start_with?("he")"#,
            r#":hello.end_with?("lo")"#,
            r#":hello.succ"#,
            r#":hello.next"#,
            r#":hello.id2name"#,
            r#":hello.name"#,
            r#":hello.name.frozen?"#,
            r#":hello.intern"#,
            r#":hello.to_sym"#,
            r#":hello =~ /ell/"#,
            r#":hello[1]"#,
            r#":hello[1,3]"#,
            r#":abc.casecmp(:ABC)"#,
            r#":abc.casecmp(:abd)"#,
            r#":abc.casecmp?(:ABC)"#,
            r#":abc.casecmp("abc")"#,
        ]);
    }

    #[test]
    fn symbol_all_symbols() {
        run_tests(&[
            r#"Symbol.all_symbols.is_a?(Array)"#,
            r#"Symbol.all_symbols.all? { |s| s.is_a?(Symbol) }"#,
            r#"Symbol.all_symbols.include?(:to_s)"#,
        ]);
    }

    #[test]
    fn symbol_to_proc() {
        run_tests(&[
            r#":to_i.to_proc.call("42")"#,
            r#":to_i.to_proc["ff", 16]"#,
            r#"(1..3).collect(&:to_s)"#,
        ]);
    }

    #[test]
    fn symbol_to_s_encoding() {
        run_tests(&[
            r#":hello.to_s.encoding.to_s"#,
            r#":"日本語".to_s.encoding.to_s"#,
        ]);
    }

    #[test]
    fn symbol_match_with_matchdata() {
        run_tests(&[
            r#":hello.match(/ell/).class"#,
            r#":hello.match(/ell/)[0]"#,
            r#":hello.match(/xyz/)"#,
        ]);
    }

    #[test]
    fn the_empty_method_name_is_just_undefined() {
        // The Enumerator adapters and the Proc bodies are entered by
        // FuncId and are not methods of Object, so `send("")` finds
        // nothing rather than one of them (#1621).
        crate::tests::run_test_once(
            r##"
            r = [(Object.new.send("") rescue $!.class), (:"".to_proc.call(Struct.new(:x).new(1)) rescue $!.class),
                 Object.new.respond_to?(""), Object.instance_methods.include?(:""), Object.new.methods.include?(:"")]
            r << [1,2].each.with_index(1).to_a << [1,2].each.with_object([]) { |x, m| m << x * 2 }
            r << ->(a,b,c){a+b+c}.curry[1][2][3] << %w[a b].map(&:upcase) << [1,2].map(&1.method(:+))
            e = Enumerator.new { |y| y << 1; y.yield 2, 3 }; r << e.to_a << e.next
            def mm(*a, **k, &b) = [a, k, b&.call]
            r << method(:mm).to_proc.call(1, k: 2) { 3 } << "ab".each_char.with_index(10).to_a
            "##,
        );
    }

    #[test]
    fn symbol_to_proc_via_define_method() {
        // Regression: `define_method` wrapping a Symbol#to_proc must
        // resolve the symbol from the proc's outer_lfp, not from the
        // method receiver which is not a Symbol.
        run_test(
            r#"
            symbol_proc = :+.to_proc
            klass = Class.new { define_method :foo, &symbol_proc }
            klass.new.foo(1, 2)
            "#,
        );
    }

    #[test]
    fn symbol_to_proc_public_send() {
        // to_proc should use public_send and forward blocks
        run_tests(&[
            r#"[1, 2, 3].map(&:to_s)"#,
            r#"["a", "b", "c"].map(&:upcase)"#,
        ]);
    }

    #[test]
    fn symbol_comparable() {
        // Comparable methods derived from <=>
        run_tests(&[
            r#":abc < :abd"#,
            r#":abd > :abc"#,
            r#":abc >= :abc"#,
            r#":abc <= :abc"#,
            r#":bbb.between?(:aaa, :ccc)"#,
            r#":aaa.between?(:bbb, :ccc)"#,
            r#":ddd.clamp(:bbb, :ccc)"#,
            r#":aaa.clamp(:bbb, :ccc)"#,
            r#":bbb.clamp(:aaa, :ccc)"#,
        ]);
    }

    #[test]
    fn symbol_name_identity() {
        // Symbol#name returns the same frozen String object each time
        run_tests(&[
            r#":hello.name.equal?(:hello.name)"#,
            r#":hello.name.frozen?"#,
            r#":world.name.equal?(:world.name)"#,
        ]);
    }

    #[test]
    fn symbol_new_error() {
        // Symbol.new raises NoMethodError, Symbol.allocate raises TypeError
        run_test_error(r#"Symbol.new"#);
        run_test_error(r#"Symbol.allocate"#);
    }

    #[test]
    fn symbol_global_var_literal() {
        run_tests(&[
            // :$name symbol literals
            r#":$ruby"#,
            r#":$0"#,
            r#":$~"#,
            r#":$&"#,
            r#":$'"#,
            r#":$+"#,
            // :$-w style
            r#":$-w"#,
            // :@name and :@@name
            r#":@ruby"#,
            r#":@@ruby"#,
        ]);
    }

    #[test]
    fn symbol_binary() {
        // Binary (ASCII-8BIT) string can be converted to symbol and back
        run_tests(&[
            r#""\xC3".b.to_sym.to_s.encoding.to_s"#,
            r#""\xC3".b.to_sym.to_s == "\xC3".b"#,
            r#""\xC3".b.to_sym == "\xC3".b.to_sym"#,
        ]);
        // Binary and UTF-8 symbols with same bytes are distinct
        run_test_no_result_check(r#""\xC3\xA3".to_sym != "\xC3\xA3".b.to_sym"#);
    }

    #[test]
    fn symbol_inspect_unquoted() {
        run_tests(&[
            // Plain identifiers
            r#":hello.inspect"#,
            r#":Fred.inspect"#,
            r#":_abc.inspect"#,
            r#":fred?.inspect"#,
            r#":fred!.inspect"#,
            r#":BAD!.inspect"#,
            r#":_BAD!.inspect"#,
            // Global / ivar / cvar
            r#":$ruby.inspect"#,
            r#":@ruby.inspect"#,
            r#":@@ruby.inspect"#,
            r#":$-w.inspect"#,
            // Special single-char globals
            r#":$+.inspect"#,
            r#":$~.inspect"#,
            r#":$?.inspect"#,
            r#":$!.inspect"#,
            // $digits
            r#":$0.inspect"#,
            r#":$1234.inspect"#,
            // Operators
            r#":+.inspect"#,
            r#":-.inspect"#,
            r#":*.inspect"#,
            r#":**.inspect"#,
            r#":+@.inspect"#,
            r#":-@.inspect"#,
            r#":<=>.inspect"#,
            r#":==.inspect"#,
            r#":===.inspect"#,
            r#":=~.inspect"#,
            r#":[].inspect"#,
            r#":[]=.inspect"#,
            r#":"<<".inspect"#,
            r#":">>".inspect"#,
            // Non-ASCII letters are valid identifier chars
            r#":"ê".inspect"#,
            r#":"日本語".inspect"#,
        ]);
    }

    #[test]
    fn symbol_inspect_quoted() {
        run_tests(&[
            // $ followed by non-simple content
            r#":"$ruby!".inspect"#,
            r#":"@ruby!".inspect"#,
            r#":"@@ruby!".inspect"#,
            r#":"$-ww".inspect"#,
            r#":"$".inspect"#,
            // Non-identifier, non-operator sequences
            r#":"foo bar".inspect"#,
            r#":"9".inspect"#,
            r#":"*foo".inspect"#,
            r#":"foo ".inspect"#,
            r#":" foo".inspect"#,
            r#":" ".inspect"#,
            r#":"&&".inspect"#,
            r#":"||".inspect"#,
            r#":"|||".inspect"#,
            r#":"++".inspect"#,
            r#":":".inspect"#,
            r#":"::".inspect"#,
            r#":",".inspect"#,
            r#":".".inspect"#,
            r#":"..".inspect"#,
            r#":"...".inspect"#,
            r#":";".inspect"#,
            r#":"=".inspect"#,
            r#":"=>".inspect"#,
            r#":"?".inspect"#,
            r#":"@".inspect"#,
            // Escaped characters inside quoted form
            r#":"\"".inspect"#,
            r#":"\"\"".inspect"#,
            r#":"'".inspect"#,
            // Binary symbol gets quoted with escape
            r#""foo\xA4".b.to_sym.inspect"#,
        ]);
    }

    #[test]
    fn symbol_to_proc_metadata() {
        run_tests(&[
            // Arity is -2 (one required + rest)
            r#":to_i.to_proc.arity"#,
            // Parameters is [[:req], [:rest]] with no names (native builtin body)
            r#":to_i.to_proc.parameters"#,
            // Source location is nil (not an ISeq)
            r#":to_i.to_proc.source_location"#,
            // It is a lambda
            r#":to_i.to_proc.lambda?"#,
            // It is a Proc
            r#":to_i.to_proc.is_a?(Proc)"#,
        ]);
    }

    #[test]
    fn symbol_to_proc_block_forwarding() {
        // A block passed to Proc#call on a Symbol-derived proc must be
        // forwarded to the underlying method.
        run_test(
            r#"
            klass = Class.new do
              def m
                yield
              end
            end
            :m.to_proc.call(klass.new) { :value }
            "#,
        );
    }

    #[test]
    fn symbol_to_proc_no_receiver_raises() {
        // Proc#call with no receiver argument raises ArgumentError.
        run_test_error(r#":object_id.to_proc.call"#);
    }

    /// A `yield` to `&:sym` calls the named method straight from the
    /// yielding frame, with no frame for the block between — as CRuby's
    /// `vm_yield_with_symbol` does — so a backtrace shows none, and every
    /// argument shape the yield can take reaches the method as its
    /// arguments: the receiver first, then the rest, splats expanded,
    /// keywords as keywords, a single Array left whole. Each yielder is
    /// called enough to be JIT-compiled, so the VM's `vm_yield` and the
    /// JIT's generic `Yield` are both exercised.
    #[test]
    fn symbol_to_proc_yield_pushes_no_frame() {
        run_test(
            r##"
        class C
          def m = caller(0).first(2).map { |l| l[/in '(.*)'/, 1] }
          def kw(x, k: 0) = [self.class, x, k]
          def mm = :mm
          private def priv = :priv
          protected def pro = :pro
          def method_missing(name, *a) = name == :ghost ? [:ghost, a] : super
          def respond_to_missing?(name, priv = false) = name == :ghost || super
          # `&:sym` calls as `public_send`: a protected method is refused
          # even from inside its own class, where `self.pro` is allowed —
          # and a refusal from here must not be what a later call from
          # outside gets either way (the resolution is cached per class).
          def from_inside
            [(tap(&:pro) rescue $!.class), self.pro, ([self].map(&:pro) rescue $!.class)]
          end
        end
        def y1; yield C.new; end
        def y2; yield C.new, 1; end
        def y_splat; yield(*[C.new, 2]); end
        def y_ary; yield [C.new, 3]; end
        def y_kw; yield C.new, 4, k: 5; end
        def y_kw_splat(h); yield C.new, 6, **h; end
        def y_kw_only; yield k: 8; end
        def y_none; yield; end
        def t
          yield
        rescue => e
          "#{e.class}: #{e.message}"
        end
        res = []
        30.times do
          r = []
          r << y1(&:m)
          r << y2(&:kw)
          r << y_splat(&:kw)
          r << t { y_ary(&:kw) }
          r << y_kw(&:kw)
          r << y_kw_splat({k: 7}, &:kw)
          r << y_kw_splat({}, &:kw)
          r << y_kw_only(&:to_s)
          r << y_kw_only(&:itself)
          r << t { y_none(&:m) }
          r << t { y1(&:priv) }
          r << C.new.from_inside
          r << t { y1(&:pro) }
          r << t { [C.new].map(&:pro) }
          r << y1(&:mm)
          r << y2(&:ghost)
          r << t { y1(&:nope) }
          pr = :m.to_proc
          r << y1(&pr)
          res = r
        end
        res
        "##,
        );
    }

    #[test]
    fn symbol_to_s_chilled_basics() {
        run_tests(&[
            // Symbol#to_s returns a mutable string (chilled, not frozen).
            r#":hello.to_s.frozen?"#,
            // dup clears the chilled bit so mutation is silent.
            r#"s = :hello.to_s.dup; s << "X"; s"#,
            // Each call returns a fresh string instance.
            r#":hello.to_s.equal?(:hello.to_s)"#,
            // Mutation succeeds (warning or not) and the string changes.
            r#"
            Warning[:deprecated] = false
            s = :bad!.to_s
            s.upcase!
            s
            "#,
        ]);
    }

    #[test]
    fn symbol_to_s_chilled_dup_silent() {
        // With Warning[:deprecated]=true and a StringIO'd $stderr, dup'd
        // chilled strings must not emit a warning on mutation.
        run_test_once(
            r#"
            require 'stringio'
            old_stderr = $stderr
            old_dep = Warning[:deprecated]
            begin
              $stderr = StringIO.new
              Warning[:deprecated] = true
              :hello.to_s.dup << "X"
              $stderr.string
            ensure
              $stderr = old_stderr
              Warning[:deprecated] = old_dep
            end
            "#,
        );
    }

    #[test]
    fn symbol_to_s_chilled_suppressed() {
        // Warning[:deprecated]=false suppresses the mutation warning.
        run_test_once(
            r#"
            require 'stringio'
            old_stderr = $stderr
            old_dep = Warning[:deprecated]
            begin
              $stderr = StringIO.new
              Warning[:deprecated] = false
              :bad!.to_s.upcase!
              $stderr.string
            ensure
              $stderr = old_stderr
              Warning[:deprecated] = old_dep
            end
            "#,
        );
    }

    #[test]
    fn symbol_end_with_encoding_compat() {
        // PR #361: encoding incompatibility raises Encoding::CompatibilityError.
        // `String#encode(Encoding::EUC_JP)` updates the encoding tag, so the
        // pat ends up incompatible with a UTF-8 hash key/string and a
        // CompatibilityError surfaces from Symbol#end_with?.
        run_test(
            r#"
            pat = "ア".encode(Encoding::EUC_JP)
            begin
              "あれ".to_sym.end_with?(pat)
              :no_error
            rescue Encoding::CompatibilityError
              :ok
            end
            "#,
        );
    }

    #[test]
    fn symbol_preserves_source_encoding() {
        // `String#to_sym` records a non-default source encoding
        // (UTF-16/32) so Symbol#{to_s,name,encoding,inspect,end_with?}
        // round-trip it. ASCII / UTF-8 keep the default derivation.
        run_tests(&[
            r#""foo".encode("UTF-16LE").to_sym.encoding.name"#,
            r#""foo".encode("UTF-16LE").to_sym.inspect"#,
            r#""foo".encode("UTF-16LE").to_sym.to_s.encoding.name"#,
            r#""foo".encode("UTF-16LE").to_sym.name.encoding.name"#,
            r#""abç".encode("UTF-16BE").to_sym.inspect"#,
            r#""x".encode("UTF-32LE").to_sym.encoding.name"#,
            r#"s = "\xd8\x00\xdc\x00".dup.force_encoding("UTF-16BE").to_sym
               s.end_with?("\xdc\x00".dup.force_encoding("UTF-16BE"))"#,
            r#""abcd".encode("UTF-16BE").to_sym.end_with?("cd".encode("UTF-16BE"))"#,
            // ASCII / UTF-8 unchanged
            r#""abc".to_sym.encoding.name"#,
            r#":café.encoding.name"#,
        ]);
    }

    #[test]
    fn chilled_symbol_to_s_mutation_reinterns_by_encoding() {
        // Mutating a `Symbol#to_s` chilled string emits the
        // "will be frozen" deprecation (gated on Warning[:deprecated])
        // after re-interning the symbol. Exercises all three
        // re-intern branches of `emit_chilled_string_mutation_warning`
        // (ASCII via get_id, non-ASCII-compat via get_id_from_bytes,
        // binary bytes via the Ascii8 fallback). Execute-only: the
        // message text/stream differs from CRuby's, so no comparison.
        run_test_no_result_check(
            r#"
            Warning[:deprecated] = true
            cap = Object.new
            def cap.write(*a) (@b ||= +""); @b << a.join; end
            def cap.b; @b || ""; end
            old = $stderr
            $stderr = cap
            begin
              a = :hello.to_s;                       a << "x"
              b = "foo".encode("UTF-16LE").to_sym.to_s; b.upcase!
              c = "\xA9".b.to_sym.to_s;              c << "z"
            ensure
              $stderr = old
            end
            msg = cap.b
            raise "ascii branch"   unless msg.include?("string returned by :hello.to_s")
            raise "utf16 branch"   unless msg.include?(%q{:"foo".to_s})
            raise "binary branch"  unless msg.include?(%q{:"\xA9".to_s})
            :ok
            "#,
        );
    }

    #[test]
    fn symbol_per_bytes_encoding_identity() {
        // Symbols are interned per (bytes, encoding): same bytes under
        // different (ASCII-incompatible / non-UTF-8) encodings are
        // distinct symbols; ASCII content in an ASCII-compatible
        // encoding collapses to the US-ASCII symbol.
        run_tests(&[
            r#""あ".encode("UTF-16LE").to_sym == "あ".encode("UTF-16BE").to_sym"#,
            r#""あ".encode("UTF-16LE").to_sym.equal?("あ".encode("UTF-16LE").to_sym)"#,
            r#"["abcd".force_encoding("UTF-7").to_sym.inspect,
               "abcd".force_encoding("CP50221").to_sym.inspect,
               "abcd".force_encoding("UTF-7").to_sym ==
                 "abcd".force_encoding("CP50221").to_sym]"#,
            r#""a".force_encoding("KOI8-R").to_sym == :a"#,
            r#""a".force_encoding("UTF-7").to_sym == :a"#,
            r#""foo".encode("UTF-16LE").to_sym == :foo"#,
            r#":café.encoding.name"#,
            r#":foo == :foo"#,
            r#":hello.upcase"#,
        ]);
    }
}
