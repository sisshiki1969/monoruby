use super::*;

/// The compile failure of `capi_regex`: unreachable from an
/// extension (the pattern was compiled by monoruby before it is
/// re-targeted at a codec `check_match_encoding` allowed), so the
/// message path is exercised here.
#[test]
fn capi_regex_reports_onig_new_failure() {
    let err = capi_regex((b"(".as_slice(), 0, naraku_regex::OnigmoEncoding::UTF8)).unwrap_err();
    assert_eq!(err.message(), "end pattern with unmatched parenthesis");
    let ok = capi_regex((b"a+".as_slice(), 0, naraku_regex::OnigmoEncoding::UTF8)).unwrap();
    assert!(!ok.is_null());
    // Cached: the same key answers the same `regex_t`.
    assert_eq!(
        ok,
        capi_regex((b"a+".as_slice(), 0, naraku_regex::OnigmoEncoding::UTF8)).unwrap()
    );
}

/// The thread-local front of `capi_regex` empties itself once it
/// holds 256 patterns, and still answers afterwards.
#[test]
fn capi_regex_recent_cache_wraps() {
    let pats: Vec<Vec<u8>> = (0..300).map(|i| format!("p{i}x+").into_bytes()).collect();
    for p in &pats {
        assert!(
            !capi_regex((p.as_slice(), 0, naraku_regex::OnigmoEncoding::UTF8))
                .unwrap()
                .is_null()
        );
    }
    let first = capi_regex((pats[0].as_slice(), 0, naraku_regex::OnigmoEncoding::UTF8)).unwrap();
    assert_eq!(
        first,
        capi_regex((pats[0].as_slice(), 0, naraku_regex::OnigmoEncoding::UTF8)).unwrap()
    );
}

/// One interpreter claiming the same C-API extension twice gets the
/// same mapping (and the extra `dlopen` reference is dropped); another
/// interpreter gets a mapping of its own.
#[test]
fn capi_instances_per_owner() {
    use std::os::unix::ffi::OsStrExt;
    let Some(path) = find_extension("stringio") else {
        eprintln!("skipped: stringio.so is not installed");
        return;
    };
    let open = || {
        let c = std::ffi::CString::new(path.as_os_str().as_bytes()).unwrap();
        // SAFETY: plain libc call with a valid C string.
        let h = unsafe { libc::dlopen(c.as_ptr(), libc::RTLD_NOW | libc::RTLD_LOCAL) };
        assert!(!h.is_null(), "{}", dlerror());
        h
    };
    let (me, other) = (u64::MAX - 1, u64::MAX - 2);
    let a = claim_capi_instance(&path, open(), me).unwrap();
    let b = claim_capi_instance(&path, open(), me).unwrap();
    assert_eq!(a, b);
    let c = claim_capi_instance(&path, open(), other).unwrap();
    assert_ne!(a, c);
    assert_eq!(c, claim_capi_instance(&path, open(), other).unwrap());
}

/// `enc_define_dummy` and `enc_alias` (`rb_define_dummy_encoding`,
/// `rb_enc_alias`), and `str_set_enc` on a Regexp.
#[test]
fn abi_encodings() {
    let mut globals = Globals::new_test();
    let res = globals
        .run(
            r#"$capi_keep = [/re/.dup, /re/]"#,
            std::path::Path::new("."),
        )
        .unwrap();
    let mut vm = Executor::init(&mut globals, "abi_encodings").unwrap();
    let items: Vec<Value> = res.as_array_inner().iter().copied().collect();
    let (re, frozen) = (items[0], items[1]);
    let mut ctx = make_ctx(&mut vm, &mut globals, None, None);
    let ctx = &mut ctx as *mut MrContext;
    // SAFETY: a live context over this test's interpreter; every
    // value is rooted by `$capi_keep`.
    unsafe {
        let failed = |ctx: *mut MrContext| {
            let (vm, _) = parts(ctx);
            assert!(vm.has_error());
            vm.take_error();
        };
        // The new encoding is the last of `Encoding.list`.
        let n = mr_enc_define_dummy(ctx, c"ABI-DUMMY".as_ptr());
        assert_eq!(n as usize, parts(ctx).1.encoding_list().len() - 1);
        let dummy = Encoding::try_from_str("abi-dummy").unwrap();
        assert_eq!(dummy.name(), "ABI-DUMMY");
        assert!(!dummy.is_ascii_compatible());
        assert_eq!(mr_enc_define_dummy(ctx, c"abi-dummy".as_ptr()), -1);
        failed(ctx);
        assert_eq!(mr_enc_define_dummy(ctx, c"\xff".as_ptr()), -1);
        failed(ctx);
        // An alias answers the index of what it names.
        assert_eq!(
            mr_enc_alias(ctx, c"ABI-ALIAS".as_ptr(), c"ABI-DUMMY".as_ptr()),
            n
        );
        assert_eq!(
            mr_enc_alias(ctx, c"ABI-ALIAS2".as_ptr(), c"NO-SUCH".as_ptr()),
            -1
        );
        assert!(!parts(ctx).0.has_error());
        assert_eq!(
            mr_enc_alias(ctx, c"abi-alias".as_ptr(), c"UTF-8".as_ptr()),
            -2
        );
        failed(ctx);
        assert_eq!(mr_enc_alias(ctx, c"\xff".as_ptr(), c"UTF-8".as_ptr()), -2);
        failed(ctx);
        // A Regexp takes an encoding; a frozen one refuses it.
        assert_eq!(mr_str_set_enc(ctx, re.id(), c"ASCII-8BIT".as_ptr()), 0);
        assert_eq!(re.as_regexp_inner().declared_encoding(), Encoding::Ascii8);
        assert_eq!(
            mr_str_set_enc(ctx, re.id(), c"NO-SUCH-ENCODING".as_ptr()),
            -2
        );
        assert_eq!(mr_str_set_enc(ctx, frozen.id(), c"UTF-8".as_ptr()), -1);
        failed(ctx);
        // The 256th encoding is the last.
        let mut i = 0;
        loop {
            let name = std::ffi::CString::new(format!("ABI-MANY-{i}")).unwrap();
            if mr_enc_define_dummy(ctx, name.as_ptr()) < 0 {
                break;
            }
            i += 1;
        }
        failed(ctx);
        assert_eq!(parts(ctx).1.encoding_list().len(), 256);
    }
}

/// The table's String / call / global entries on the inputs the
/// layer screens out before calling them (a non-String, an unknown
/// encoding name, a frozen receiver, `MR_NO_SYM`, keywords that are
/// not a Hash), and the subclass / shared-buffer cases.
#[test]
fn abi_entry_edges() {
    let mut globals = Globals::new_test();
    let res = globals
            .run(
                r#"class CapiStr < String; end
                   $capi_keep = [CapiStr.new("ab"), "x" * 100, :sym, "fz".freeze,
                                 ->(*a, **k) { raise "boom" if k[:boom]; [a, k] }, { boom: true }]"#,
                std::path::Path::new("."),
            )
            .unwrap();
    let mut vm = Executor::init(&mut globals, "abi_entry_edges").unwrap();
    let items: Vec<Value> = res.as_array_inner().iter().copied().collect();
    let (sub, long, sym, frozen, lam, boom) =
        (items[0], items[1], items[2], items[3], items[4], items[5]);
    let mut ctx = make_ctx(&mut vm, &mut globals, None, None);
    let ctx = &mut ctx as *mut MrContext;
    // SAFETY: a live context over this test's interpreter; every
    // value is rooted by `$capi_keep`.
    unsafe {
        let failed = |ctx: *mut MrContext| {
            let (vm, _) = parts(ctx);
            assert!(vm.has_error());
            vm.take_error();
        };
        assert_eq!(mr_str_coderange(ctx, sym.id()), -1);
        failed(ctx);
        assert_eq!(mr_str_capacity(ctx, sym.id()), -1);
        failed(ctx);
        assert!(mr_str_enc_name(ctx, sym.id()).is_null());
        failed(ctx);
        assert_eq!(mr_str_subseq(ctx, sym.id(), 0, 1), MR_UNDEF);
        failed(ctx);
        assert_eq!(mr_str_dup(ctx, sym.id()), MR_UNDEF);
        failed(ctx);
        assert_eq!(mr_str_set_enc(ctx, sym.id(), c"UTF-8".as_ptr()), -1);
        failed(ctx);
        assert_eq!(
            mr_str_set_enc(ctx, long.id(), c"NO-SUCH-ENCODING".as_ptr()),
            -2
        );
        assert_eq!(mr_str_set_enc(ctx, frozen.id(), c"US-ASCII".as_ptr()), -1);
        failed(ctx);
        // A subclass instance goes through `dup`, keeping its class.
        let d = Value::from_u64(mr_str_dup(ctx, sub.id()));
        assert_eq!(d.class(), sub.class());
        assert_eq!(d.as_rstring_inner().to_str().unwrap(), "ab");
        // A slice viewing the long string's buffer holds its own length.
        let slice = mr_str_subseq(ctx, long.id(), 1, 90);
        assert!(mr_str_capacity(ctx, slice) >= 90);
        assert!(mr_str_capacity(ctx, long.id()) >= 100);
        // funcall_kw
        let call = IdentId::get_id("call").get() as MrSym;
        assert_eq!(
            mr_funcall_kw(ctx, lam.id(), MR_NO_SYM, 0, std::ptr::null(), MR_UNDEF, 1),
            MR_UNDEF
        );
        failed(ctx);
        assert_eq!(
            mr_funcall_kw(ctx, MR_UNDEF, call, 0, std::ptr::null(), MR_UNDEF, 1),
            MR_UNDEF
        );
        // Keywords asked for, but the last argument is not a Hash.
        let one = [Value::i32(1).id()];
        let r = Value::from_u64(mr_funcall_kw(
            ctx,
            lam.id(),
            call,
            1,
            one.as_ptr(),
            MR_UNDEF,
            1,
        ));
        assert_eq!(r.as_array_inner().len(), 2);
        let args = [Value::i32(1).id(), boom.id()];
        assert_eq!(
            mr_funcall_kw(ctx, lam.id(), call, 2, args.as_ptr(), MR_UNDEF, 1),
            MR_UNDEF
        );
        failed(ctx);
        // Globals: a plain one, and one whose setter refuses.
        assert_eq!(
            mr_gvar_set(ctx, c"$capi_abi_gv".as_ptr(), Value::i32(5).id()),
            0
        );
        assert_eq!(
            Value::from_u64(mr_gvar_get(ctx, c"$capi_abi_gv".as_ptr())).try_fixnum(),
            Some(5)
        );
        assert_eq!(mr_gvar_set(ctx, c"$$".as_ptr(), Value::i32(5).id()), -1);
        failed(ctx);
        assert_eq!(mr_gvar_set(ctx, c"$capi_abi_gv".as_ptr(), MR_UNDEF), -1);
        // Only `$` names are global variables: the interpreter's own
        // entries of the table (`/errinfo`, the `$!` save) are not
        // read, written or hooked from here.
        parts(ctx).0.set_errinfo(long);
        assert_eq!(mr_gvar_get(ctx, c"/errinfo".as_ptr()), Value::nil().id());
        assert_eq!(
            mr_gvar_set(ctx, c"/errinfo".as_ptr(), Value::i32(5).id()),
            -1
        );
        failed(ctx);
        let internal = IdentId::get_id("/errinfo").get() as MrSym;
        mr_gvar_hook(ctx, internal, std::ptr::null_mut(), None, None);
        failed(ctx);
        assert_eq!(mr_gvar_get(ctx, c"$!".as_ptr()), long.id());
    }
}

#[test]
fn enc_codepoint_edges() {
    let bytes = "\u{3042}".as_bytes();
    let p = bytes.as_ptr();
    // SAFETY: `p..p+n` is inside `bytes`; the context is unused.
    unsafe {
        let e = p.add(bytes.len());
        let ctx = std::ptr::null_mut();
        let mut len = 0;
        assert_eq!(
            mr_enc_codepoint(ctx, c"UTF-8".as_ptr(), p, e, &mut len),
            0x3042
        );
        assert_eq!(len, 3);
        assert_eq!(mr_enc_codepoint(ctx, c"UTF-8".as_ptr(), p, p, &mut len), -1);
        assert_eq!(
            mr_enc_codepoint(ctx, c"UTF-8".as_ptr(), p, p.add(2), &mut len),
            -1
        );
        assert_eq!(
            mr_enc_codepoint(ctx, c"UTF-8".as_ptr(), p.add(1), e, &mut len),
            -1
        );
        // A byte per character where monoruby has no decoder.
        assert_eq!(
            mr_enc_codepoint(
                ctx,
                c"NO-SUCH-ENCODING".as_ptr(),
                p,
                e,
                std::ptr::null_mut()
            ),
            0xe3
        );
        assert_eq!(
            mr_enc_codepoint(ctx, c"ASCII-8BIT".as_ptr(), p.add(1), e, &mut len),
            0x81
        );
        assert_eq!(len, 1);
    }
}

#[test]
fn enc_precise_mbclen_edges() {
    let bytes = "\u{3042}".as_bytes();
    let p = bytes.as_ptr();
    // SAFETY: `p..p+n` is inside `bytes`; the context is unused.
    unsafe {
        let e = p.add(bytes.len());
        let ctx = std::ptr::null_mut();
        assert_eq!(mr_enc_precise_mbclen(ctx, c"UTF-8".as_ptr(), p, e), 3);
        // A truncated character wants more bytes; an empty range too.
        assert_eq!(
            mr_enc_precise_mbclen(ctx, c"UTF-8".as_ptr(), p, p.add(1)),
            -2
        );
        assert_eq!(mr_enc_precise_mbclen(ctx, c"UTF-8".as_ptr(), p, p), -2);
        // A high byte alone is invalid in UTF-8 and one character in BINARY.
        assert_eq!(
            mr_enc_precise_mbclen(ctx, c"UTF-8".as_ptr(), p.add(1), e),
            -1
        );
        assert_eq!(
            mr_enc_precise_mbclen(ctx, c"ASCII-8BIT".as_ptr(), p.add(1), e),
            1
        );
        // An encoding name monoruby does not know counts bytes.
        assert_eq!(
            mr_enc_precise_mbclen(ctx, c"NO-SUCH-ENCODING".as_ptr(), p, e),
            1
        );
    }
}

/// The `rb_io_t` / `rb_str_modify` / `rb_obj_class` entries on what
/// the layer screens out (a non-IO, a non-String, `MR_UNDEF`), and
/// `io_update` on a closed IO with no descriptor and with
/// `FMODE_BINMODE` set by the extension.
#[test]
fn abi_io_entry_edges() {
    let mut globals = Globals::new_test();
    let res = globals
        .run(
            r#"r, w = IO.pipe
                   c, _ = IO.pipe
                   c.close
                   $capi_io_keep = [r, w, c, :sym]"#,
            std::path::Path::new("."),
        )
        .unwrap();
    let mut vm = Executor::init(&mut globals, "abi_io_entry_edges").unwrap();
    let items: Vec<Value> = res.as_array_inner().iter().copied().collect();
    let (r, w, closed, sym) = (items[0], items[1], items[2], items[3]);
    let mut ctx = make_ctx(&mut vm, &mut globals, None, None);
    let ctx = &mut ctx as *mut MrContext;
    // SAFETY: a live context over this test's interpreter; every
    // value is rooted by `$capi_io_keep`.
    unsafe {
        let failed = |ctx: *mut MrContext| {
            let (vm, _) = parts(ctx);
            assert!(vm.has_error());
            vm.take_error();
        };
        let mut st = MrIoState {
            fd: 0,
            mode: 0,
            rbuf: std::ptr::null(),
            rbuf_len: 0,
        };
        assert_eq!(mr_io_state(ctx, sym.id(), &mut st), -1);
        failed(ctx);
        assert_eq!(mr_io_update(ctx, sym.id(), 3, FMODE_READABLE, 0), -1);
        failed(ctx);
        assert_eq!(mr_str_modify(ctx, sym.id()), -1);
        failed(ctx);
        assert_eq!(mr_obj_class(ctx, MR_UNDEF), MR_UNDEF);
        // The read end: readable, not yet binmode.
        assert_eq!(mr_io_state(ctx, r.id(), &mut st), 0);
        assert!(st.fd >= 0);
        assert_eq!(
            st.mode & (FMODE_READABLE | FMODE_WRITABLE | FMODE_BINMODE),
            FMODE_READABLE
        );
        // `fptr->mode |= FMODE_BINMODE` reaches the IO.
        assert_eq!(
            mr_io_update(ctx, r.id(), st.fd, st.mode | FMODE_BINMODE, 0),
            0
        );
        assert!(r.as_io_inner().binmode());
        assert_eq!(mr_io_state(ctx, w.id(), &mut st), 0);
        assert_eq!(st.mode & (FMODE_READABLE | FMODE_WRITABLE), FMODE_WRITABLE);
        // A closed IO stays closed when the extension sets no fd.
        assert_eq!(mr_io_state(ctx, closed.id(), &mut st), 0);
        assert_eq!(st.fd, -1);
        assert_eq!(mr_io_update(ctx, closed.id(), -1, 0, 0), 0);
        assert!(closed.as_io_inner().is_closed());
        assert_eq!(
            Value::from_u64(mr_obj_class(ctx, r.id())).as_class_id(),
            IO_CLASS
        );
    }
}

/// `obj_respond_to` (`rb_obj_respond_to`): the builtin `respond_to?`
/// answered from the method table and `respond_to_missing?`, a
/// `respond_to?` of the program's own called with CRuby's arguments,
/// and the three ways it reports -1.
#[test]
fn abi_obj_respond_to() {
    let mut globals = Globals::new_test();
    let res = globals
            .run(
                r#"class RtPlain
                     def pub = 1
                     private def priv = 2
                     def respond_to_missing?(name, all) = name == :ghost || (all && name == :deep)
                   end
                   class RtOwn
                     def respond_to?(name, all = false) = name == :mine || (all && name == :deep)
                   end
                   class RtOne; def respond_to?(name) = name == :mine; end
                   class RtThree; def respond_to?(a, b, c) = true; end
                   class RtRaise; def respond_to_missing?(name, all) = raise("no"); end
                   $capi_rt_keep = [RtPlain.new, RtOwn.new, RtOne.new, RtThree.new, RtRaise.new, BasicObject.new]"#,
                std::path::Path::new("."),
            )
            .unwrap();
    let mut vm = Executor::init(&mut globals, "abi_obj_respond_to").unwrap();
    let items: Vec<Value> = res.as_array_inner().iter().copied().collect();
    let (plain, own, one, three, raising, bare) =
        (items[0], items[1], items[2], items[3], items[4], items[5]);
    let mut ctx = make_ctx(&mut vm, &mut globals, None, None);
    let ctx = &mut ctx as *mut MrContext;
    let sym = |name: &str| IdentId::get_id(name).get();
    // SAFETY: a live context over this test's interpreter; every
    // value is rooted by `$capi_rt_keep`.
    unsafe {
        let ask = |v: Value, name: &str, all: c_int| mr_obj_respond_to(ctx, v.id(), sym(name), all);
        let failed = |ctx: *mut MrContext| {
            let (vm, _) = parts(ctx);
            assert!(vm.has_error());
            vm.take_error();
        };
        // The builtin: public methods, private ones only when asked,
        // then `respond_to_missing?(name, all)`.
        assert_eq!(
            [
                ask(plain, "pub", 0),
                ask(plain, "priv", 0),
                ask(plain, "priv", 1)
            ],
            [1, 0, 1]
        );
        assert_eq!(
            [
                ask(plain, "ghost", 0),
                ask(plain, "deep", 0),
                ask(plain, "deep", 1)
            ],
            [1, 0, 1]
        );
        assert_eq!([ask(plain, "to_s", 0), ask(plain, "nope", 1)], [1, 0]);
        // A BasicObject has no `respond_to?` at all: the same answer.
        assert_eq!([ask(bare, "__id__", 0), ask(bare, "inspect", 1)], [1, 0]);
        // The program's own: `all` reaches it only when asked for…
        assert_eq!(
            [
                ask(own, "mine", 0),
                ask(own, "deep", 0),
                ask(own, "deep", 1),
                ask(own, "to_s", 1)
            ],
            [1, 0, 1, 0]
        );
        // …and never when it takes one parameter.
        assert_eq!([ask(one, "mine", 1), ask(one, "to_s", 0)], [1, 0]);
        // No name, no method.
        assert_eq!(mr_obj_respond_to(ctx, plain.id(), MR_NO_SYM, 1), 0);
        // -1: a pending error handed back in, a `respond_to?` that
        // cannot be asked with two arguments, a raising
        // `respond_to_missing?`.
        assert_eq!(mr_obj_respond_to(ctx, MR_UNDEF, sym("to_s"), 0), -1);
        assert_eq!(ask(three, "x", 1), -1);
        failed(ctx);
        assert_eq!(ask(raising, "x", 0), -1);
        failed(ctx);
        assert_eq!(ask(raising, "to_s", 0), 1);
    }
}

/// `bytes_new_uninit` (`rb_str_new(NULL, len)`): `len` bytes with
/// room for the terminator, so `RSTRING_PTR` (`str_rptr`) neither
/// moves nor grows the buffer; a short one is zeroed.
#[test]
fn abi_bytes_new_uninit() {
    let mut globals = Globals::new_test();
    let mut vm = Executor::init(&mut globals, "abi_bytes_new_uninit").unwrap();
    let mut ctx = make_ctx(&mut vm, &mut globals, None, None);
    let ctx = &mut ctx as *mut MrContext;
    // SAFETY: a live context over this test's interpreter; no
    // safepoint runs between creating a value and reading it.
    unsafe {
        for len in [0usize, 10, 63, 64, 1024, 65536] {
            let s = val(mr_bytes_new_uninit(ctx, len)).unwrap();
            assert_eq!(s.as_rstring_inner().len(), len);
            assert_eq!(s.as_rstring_inner().encoding(), Encoding::Ascii8);
            if len < 64 {
                assert!(s.as_rstring_inner().as_bytes().iter().all(|&b| b == 0));
            }
            let before = s.as_rstring_inner().as_bytes().as_ptr();
            let mut n = 0;
            let p = mr_str_rptr(ctx, s.id(), &mut n);
            assert_eq!(n, len);
            if len > 32 {
                assert_eq!(
                    p as *const u8, before,
                    "RSTRING_PTR moved the {len}-byte buffer"
                );
            }
            assert_eq!(*p.add(len), 0);
        }
    }
}

/// `ary_new_from_values` builds the Array in one call, and refuses
/// `MR_UNDEF` among the elements; `str_new` tags its bytes UTF-8
/// when they are valid UTF-8 and ASCII-8BIT otherwise.
#[test]
fn abi_ary_new_from_values_str_new() {
    let mut globals = Globals::new_test();
    let mut vm = Executor::init(&mut globals, "abi_ary_new_from_values").unwrap();
    let mut ctx = make_ctx(&mut vm, &mut globals, None, None);
    let ctx = &mut ctx as *mut MrContext;
    // SAFETY: a live context over this test's interpreter; no
    // safepoint runs between creating a value and reading it.
    unsafe {
        let empty = val(mr_ary_new_from_values(ctx, std::ptr::null(), 0)).unwrap();
        assert_eq!(empty.as_array().len(), 0);
        for n in [1usize, 5, 6, 40] {
            let vals: Vec<MrValue> = (0..n).map(|i| Value::i32(i as i32).id()).collect();
            let a = val(mr_ary_new_from_values(ctx, vals.as_ptr(), n)).unwrap();
            let a = a.as_array();
            assert_eq!(a.len(), n);
            for (i, v) in a.iter().enumerate() {
                assert_eq!(v.try_fixnum(), Some(i as i64));
            }
        }
        let bad = [Value::nil().id(), MR_UNDEF];
        assert_eq!(mr_ary_new_from_values(ctx, bad.as_ptr(), 2), MR_UNDEF);
        let vm = &mut *((*ctx).vm as *mut Executor);
        assert!(vm.has_error());
        vm.take_error();

        for (bytes, enc) in [
            (&b"abc"[..], Encoding::UTF8),
            ("caf\u{e9}".as_bytes(), Encoding::UTF8),
            (&b"\xff\x00"[..], Encoding::Ascii8),
        ] {
            let s = val(mr_str_new(ctx, bytes.as_ptr(), bytes.len())).unwrap();
            assert_eq!(s.as_rstring_inner().as_bytes(), bytes);
            assert_eq!(s.as_rstring_inner().encoding(), enc);
        }
    }
}

/// `hash_aref`, `ivar_get_sym` / `ivar_set_sym` and `str_append`:
/// what `rb_hash_aref`, `rb_ivar_get` / `rb_ivar_set` and
/// `rb_str_buf_append` answer without a dispatch, and how each
/// reports an error.
#[test]
fn abi_hash_aref_ivar_sym_str_append() {
    let mut globals = Globals::new_test();
    let res = globals
        .run(
            r#"class HaDef < Hash; def default(k = nil) = [:mine, k]; end
                   class HaIdx < Hash; def [](k) = :overridden; end
                   idx = HaIdx.new; idx[:a] = 1
                   $capi_ha_keep = [{a: 1}, Hash.new(5), Hash.new { |h, k| h[k] = k.to_s * 2 },
                                    HaDef.new, idx, Hash.new { raise "dp" }, Object.new,
                                    +"ab", "fz".freeze, +"\u00e9", "\xff".b, 1]"#,
            std::path::Path::new("."),
        )
        .unwrap();
    let mut vm = Executor::init(&mut globals, "abi_hash_aref_ivar_sym_str_append").unwrap();
    let v: Vec<Value> = res.as_array_inner().iter().copied().collect();
    let mut ctx = make_ctx(&mut vm, &mut globals, None, None);
    let ctx = &mut ctx as *mut MrContext;
    let sym = |name: &str| IdentId::get_id(name).get();
    let key = |name: &str| Value::symbol_from_str(name).id();
    // SAFETY: a live context over this test's interpreter; every
    // value is rooted by `$capi_ha_keep`.
    unsafe {
        let failed = |ctx: *mut MrContext| {
            let (vm, _) = parts(ctx);
            assert!(vm.has_error());
            vm.take_error();
        };
        let int = |r: MrValue| Value::from_u64(r).try_fixnum();
        let inspect = |r: MrValue| {
            let (_, globals) = parts(ctx);
            Value::from_u64(r).inspect(&globals.store)
        };
        // A hit, a miss with no default, the default value, the
        // default proc (which stores), a redefined `default`, and a
        // redefined `[]` that is not dispatched.
        assert_eq!(int(mr_hash_aref(ctx, v[0].id(), key("a"))), Some(1));
        assert!(Value::from_u64(mr_hash_aref(ctx, v[0].id(), key("zz"))).is_nil());
        assert_eq!(int(mr_hash_aref(ctx, v[1].id(), key("zz"))), Some(5));
        assert_eq!(inspect(mr_hash_aref(ctx, v[2].id(), key("ab"))), "\"abab\"");
        assert_eq!(inspect(v[2].id()), "{ab: \"abab\"}");
        assert_eq!(
            inspect(mr_hash_aref(ctx, v[3].id(), key("q"))),
            "[:mine, :q]"
        );
        assert_eq!(int(mr_hash_aref(ctx, v[4].id(), key("a"))), Some(1));
        assert!(Value::from_u64(mr_hash_aref(ctx, v[4].id(), key("zz"))).is_nil());
        // A raising default proc, a non-Hash, no value at all.
        assert_eq!(mr_hash_aref(ctx, v[5].id(), key("x")), MR_UNDEF);
        failed(ctx);
        assert_eq!(mr_hash_aref(ctx, v[6].id(), key("x")), MR_UNDEF);
        failed(ctx);
        assert_eq!(mr_hash_aref(ctx, MR_UNDEF, key("x")), MR_UNDEF);

        // Instance variables by symbol, a hidden ('/') one included.
        let obj = v[6].id();
        assert_eq!(
            mr_ivar_set_sym(ctx, obj, sym("@vis"), Value::i32(7).id()),
            0
        );
        assert_eq!(
            mr_ivar_set_sym(ctx, obj, sym("/hid"), Value::i32(8).id()),
            0
        );
        assert_eq!(int(mr_ivar_get_sym(ctx, obj, sym("@vis"))), Some(7));
        assert_eq!(int(mr_ivar_get_sym(ctx, obj, sym("/hid"))), Some(8));
        assert!(Value::from_u64(mr_ivar_get_sym(ctx, obj, sym("@none"))).is_nil());
        assert!(Value::from_u64(mr_ivar_get_sym(ctx, obj, MR_NO_SYM)).is_nil());
        assert_eq!(mr_ivar_get_sym(ctx, MR_UNDEF, sym("@vis")), MR_UNDEF);
        assert_eq!(mr_ivar_set_sym(ctx, MR_UNDEF, sym("@vis"), obj), -1);
        assert_eq!(mr_ivar_set_sym(ctx, obj, MR_NO_SYM, obj), -1);
        failed(ctx);
        // A frozen receiver.
        assert_eq!(mr_ivar_set_sym(ctx, v[8].id(), sym("@x"), obj), -1);
        failed(ctx);

        // String#<< with a String: same encoding, the receiver itself,
        // then a frozen receiver, incompatible encodings and non-Strings.
        assert_eq!(mr_str_append(ctx, v[7].id(), v[7].id()), 0);
        assert_eq!(inspect(v[7].id()), "\"abab\"");
        assert_eq!(mr_str_append(ctx, v[8].id(), v[7].id()), -1);
        failed(ctx);
        assert_eq!(mr_str_append(ctx, v[9].id(), v[10].id()), -1);
        failed(ctx);
        assert_eq!(mr_str_append(ctx, v[11].id(), v[7].id()), -1);
        failed(ctx);
        assert_eq!(mr_str_append(ctx, v[7].id(), v[11].id()), -1);
        failed(ctx);
    }
}

/// `class_set_alloc`'s flags one at a time, as the layer never passes
/// them (it always pairs `MR_ALLOC_DATA` / `MR_ALLOC_DEFINE` with
/// `MR_ALLOC_NATIVE`), and `error_take` with nothing pending.
#[test]
fn abi_class_set_alloc_flags() {
    let mut globals = Globals::new_test();
    let res = globals
        .run(
            r#"$capi_keep = [Class.new, Class.new]"#,
            std::path::Path::new("."),
        )
        .unwrap();
    let mut vm = Executor::init(&mut globals, "abi_class_set_alloc_flags").unwrap();
    let items: Vec<Value> = res.as_array_inner().iter().copied().collect();
    let (plain, undef) = (items[0], items[1]);
    let mut ctx = make_ctx(&mut vm, &mut globals, None, None);
    let ctx = &mut ctx as *mut MrContext;
    // SAFETY: a live context over this test's interpreter; every value
    // is rooted by `$capi_keep`.
    unsafe {
        assert_eq!(mr_error_take(ctx), MR_UNDEF);
        fn store<'a>(ctx: *mut MrContext) -> &'a Store {
            // SAFETY: as above.
            unsafe { &parts(ctx).1.store }
        }
        // `MR_ALLOC_DATA` alone: the default allocator goes, the layout
        // stays (`rb_data_object_check`); a second time finds none.
        let id = plain.as_class_id();
        assert_eq!(mr_class_set_alloc(ctx, plain.id(), MR_ALLOC_DATA), 1);
        assert!(store(ctx)[id].alloc_func().is_none());
        assert_eq!(store(ctx)[id].instance_ty(), Some(ObjTy::OBJECT));
        assert_eq!(mr_class_set_alloc(ctx, plain.id(), MR_ALLOC_DATA), 0);
        // `Object` keeps its allocator.
        let object = store(ctx).object_class().as_val();
        assert_eq!(mr_class_set_alloc(ctx, object.id(), MR_ALLOC_DATA), 0);
        assert!(store(ctx)[OBJECT_CLASS].alloc_func().is_some());
        // An undefined allocator stays undefined through `MR_ALLOC_NATIVE`
        // and comes back with `MR_ALLOC_DEFINE`.
        let id = undef.as_class_id();
        assert_eq!(mr_class_set_alloc(ctx, undef.id(), MR_ALLOC_UNDEF), 0);
        assert_eq!(mr_class_set_alloc(ctx, undef.id(), MR_ALLOC_NATIVE), 0);
        assert_eq!(store(ctx)[id].instance_ty(), Some(ObjTy::NATIVE));
        assert!(store(ctx)[id].alloc_func().is_none());
        assert_eq!(
            mr_class_set_alloc(ctx, undef.id(), MR_ALLOC_NATIVE | MR_ALLOC_DEFINE),
            0
        );
        assert!(store(ctx)[id].alloc_func().is_some());
    }
}

/// The entries that do in Rust what a CRuby C API function does without
/// a method call (`int_pack_le` … `obj_alloc`, `call_builtin`): the
/// inputs the layer screens out before calling them (`MR_UNDEF`, a
/// receiver of the wrong type, `n == 0`) and the errors a callback
/// raises from inside them (`<=>`, `hash`).
#[test]
fn abi_builtin_entry_edges() {
    let mut globals = Globals::new_test();
    let res = globals
        .run(
            r#"class CapiBad; def <=>(o) = raise("cmp"); def hash = raise("hash"); end
               class CapiKw; def foo(**k) = k; end
               $capi_keep = [{ a: 1 }, [1], /(a)/.match("a"), "12", :sym, CapiBad.new,
                             CapiKw.new, { x: 2 }, CapiKw]"#,
            std::path::Path::new("."),
        )
        .unwrap();
    let mut vm = Executor::init(&mut globals, "abi_builtin_entry_edges").unwrap();
    let items: Vec<Value> = res.as_array_inner().iter().copied().collect();
    let (hash, ary, md, str, sym, bad) =
        (items[0], items[1], items[2], items[3], items[4], items[5]);
    let (kw_obj, kw, kw_class) = (items[6], items[7], items[8]);
    let mut ctx = make_ctx(&mut vm, &mut globals, None, None);
    let ctx = &mut ctx as *mut MrContext;
    // SAFETY: a live context over this test's interpreter; every value
    // is rooted by `$capi_keep`.
    unsafe {
        let failed = |ctx: *mut MrContext, msg: &str| {
            let (vm, _) = parts(ctx);
            let err = vm.take_error();
            assert_eq!(err.message(), msg);
        };
        let mut buf = [0u8; 8];
        let p = buf.as_mut_ptr();
        // `int_pack_le` / `int_abs_bit_length`.
        assert_eq!(mr_int_pack_le(ctx, Value::i32(1).id(), p, 0, 0), 2);
        assert_eq!(mr_int_pack_le(ctx, MR_UNDEF, p, 8, 0), c_int::MIN);
        assert_eq!(mr_int_pack_le(ctx, sym.id(), p, 8, 0), c_int::MIN);
        failed(ctx, "Integer expected");
        assert_eq!(mr_int_abs_bit_length(ctx, MR_UNDEF), -1);
        assert_eq!(mr_int_abs_bit_length(ctx, sym.id()), -1);
        failed(ctx, "Integer expected");
        // `range_new`: `<=>` raises.
        assert_eq!(mr_range_new(ctx, MR_UNDEF, MR_UNDEF, 0), MR_UNDEF);
        assert_eq!(mr_range_new(ctx, bad.id(), bad.id(), 0), MR_UNDEF);
        failed(ctx, "cmp");
        // `hash_fetch` / `hash_aset` / `hash_size` / `hash_delete`.
        assert_eq!(mr_hash_fetch(ctx, MR_UNDEF, sym.id()), MR_UNDEF);
        assert_eq!(mr_hash_fetch(ctx, ary.id(), sym.id()), MR_UNDEF);
        failed(ctx, "Hash expected");
        assert_eq!(mr_hash_fetch(ctx, hash.id(), bad.id()), MR_UNDEF);
        failed(ctx, "hash");
        assert_eq!(mr_hash_aset(ctx, MR_UNDEF, sym.id(), sym.id()), -1);
        assert_eq!(mr_hash_aset(ctx, ary.id(), sym.id(), sym.id()), -1);
        failed(ctx, "Hash expected");
        assert_eq!(mr_hash_size(ctx, MR_UNDEF), -1);
        assert_eq!(mr_hash_size(ctx, ary.id()), -1);
        failed(ctx, "Hash expected");
        let mut found = 0;
        assert_eq!(
            mr_hash_delete(ctx, MR_UNDEF, sym.id(), &mut found),
            MR_UNDEF
        );
        assert_eq!(
            mr_hash_delete(ctx, ary.id(), sym.id(), &mut found),
            MR_UNDEF
        );
        failed(ctx, "wrong argument type Array (expected Hash)");
        assert_eq!(
            mr_hash_delete(ctx, hash.id(), bad.id(), &mut found),
            MR_UNDEF
        );
        failed(ctx, "hash");
        // `ary_store`.
        assert_eq!(mr_ary_store(ctx, MR_UNDEF, 0, sym.id()), -1);
        assert_eq!(mr_ary_store(ctx, hash.id(), 0, sym.id()), -1);
        failed(ctx, "Array expected");
        // `match_nth`.
        assert_eq!(mr_match_nth(ctx, MR_UNDEF, 0), MR_UNDEF);
        assert_eq!(mr_match_nth(ctx, Value::nil().id(), 0), Value::nil().id());
        assert_eq!(mr_match_nth(ctx, str.id(), 0), MR_UNDEF);
        failed(ctx, "wrong argument type String (expected MatchData)");
        assert_ne!(mr_match_nth(ctx, md.id(), 1), MR_UNDEF);
        // `str_to_inum`.
        assert_eq!(mr_str_to_inum(ctx, MR_UNDEF, 10, 0), MR_UNDEF);
        assert_eq!(mr_str_to_inum(ctx, sym.id(), 10, 0), MR_UNDEF);
        failed(ctx, "wrong argument type Symbol (expected String)");
        // `time_new` past what a Time holds.
        assert_eq!(mr_time_new(ctx, i64::MAX, 0), MR_UNDEF);
        failed(ctx, "time out of range");
        // `obj_alloc`.
        assert_eq!(mr_obj_alloc(ctx, MR_UNDEF), MR_UNDEF);
        // `call_builtin`: no receiver; a method the program defined is
        // no builtin, so it is called, keywords and all.
        let foo = IdentId::get_id("foo").get() as MrSym;
        let k = [kw.id()];
        assert_eq!(
            mr_call_builtin(
                ctx,
                kw_class.id(),
                foo,
                MR_UNDEF,
                0,
                std::ptr::null(),
                MR_UNDEF,
                0
            ),
            MR_UNDEF
        );
        let r = mr_call_builtin(
            ctx,
            kw_class.id(),
            foo,
            kw_obj.id(),
            1,
            k.as_ptr(),
            MR_UNDEF,
            1,
        );
        assert_eq!(Value::from_u64(r).as_hash().len(), 1);
    }
}

/// The pc a native function gets: the call site's from bytecode, and
/// `BytecodePtr::no_call_site` when Rust enters it (it was whatever the
/// register held, 0 included, for which `mr_block_to_proc` raises).
#[test]
fn a_native_entered_from_rust_has_no_call_site() {
    thread_local! {
        static SEEN: std::cell::RefCell<Vec<BytecodePtr>> = const { std::cell::RefCell::new(vec![]) };
    }
    #[monoruby_builtin]
    fn record_pc(_: &mut Executor, _: &mut Globals, _: Lfp, pc: BytecodePtr) -> Result<Value> {
        SEEN.with(|seen| seen.borrow_mut().push(pc));
        Ok(Value::nil())
    }
    let mut globals = Globals::new_test();
    globals.define_builtin(
        OBJECT_CLASS,
        crate::globals::builtin("record_pc", record_pc, 0)
            .rest()
            .kw_rest(),
    );
    globals.define_builtin(
        OBJECT_CLASS,
        crate::globals::builtin("record_pc1", record_pc, 1),
    );
    let mut seen = |code: &str| {
        globals.run(code, std::path::Path::new(".")).unwrap();
        SEEN.with(|seen| std::mem::take(&mut *seen.borrow_mut()))
    };
    let none = BytecodePtr::no_call_site();
    let direct = seen("record_pc; record_pc(1, a: 2); record_pc1(1)");
    assert_eq!(3, direct.len());
    assert!(direct.iter().all(|pc| *pc != none));
    // A method invoker, with and without arguments to rearrange, a block
    // invoker, and a Fiber's.
    let from_rust = seen(
        r#"
        o = Object.new
        [:record_pc, :record_pc1].each { |m| Object.instance_method(m).bind_call(o, 1) }
        Object.instance_method(:record_pc).bind_call(o, 1, a: 2)
        o.method(:record_pc1).to_proc.call(1)
        Hash.new(&o.method(:record_pc))[1]
        Fiber.new(&o.method(:record_pc1)).resume(1)
        "#,
    );
    assert_eq!(6, from_rust.len());
    assert!(from_rust.iter().all(|pc| *pc == none), "{from_rust:?}");
}
