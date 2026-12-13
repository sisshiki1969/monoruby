use super::*;

fn rep_of(h: &HashmapInner) -> u8 {
    h.flags & REP_MASK
}

/// The query-side `Equivalent` impls over the `Option`-keyed boxed
/// maps: a bare query equals a live (`Some`) key iff it eqls the inner
/// key, and never equals a dead (`None`) one. The `None` arms are
/// unreachable through lookups in practice — the index table drops
/// dead entries — so they are pinned here directly.
#[test]
fn option_key_equivalence() {
    use rubymap::Equivalent;
    let mut globals = Globals::new_test();
    let mut executor = Executor::default();
    let (e, g) = (&mut executor, &mut globals);
    let five = Value::integer(5);
    assert!(five.equivalent(&Some(Value::integer(5)), e, g).unwrap());
    assert!(!five.equivalent(&Some(Value::integer(7)), e, g).unwrap());
    assert!(!five.equivalent(&None, e, g).unwrap());
    let ik = IdentKey(five);
    assert!(ik.equivalent(&Some(IdentKey(five)), e, g).unwrap());
    assert!(
        !ik.equivalent(&Some(IdentKey(Value::integer(7))), e, g)
            .unwrap()
    );
    assert!(!ik.equivalent(&None, e, g).unwrap());
}

#[test]
fn hash0() {
    let mut globals = Globals::new_test();
    let mut executor = Executor::default();
    let mut map = HashmapInner::default();
    map.insert(
        Value::integer(5),
        Value::float(12.0),
        &mut executor,
        &mut globals,
    )
    .unwrap();
    map.insert(
        Value::integer(5),
        Value::float(5.7),
        &mut executor,
        &mut globals,
    )
    .unwrap();
    map.insert(
        Value::integer(7),
        Value::float(42.5),
        &mut executor,
        &mut globals,
    )
    .unwrap();
    assert_eq!(
        Some(Value::float(5.7)),
        map.get(Value::integer(5), &mut executor, &mut globals)
            .unwrap()
    );
    assert_eq!(vec![Value::integer(5), Value::integer(7)], map.keys());
    assert_eq!(vec![Value::float(5.7), Value::float(42.5)], map.values());
    assert_eq!(2, map.len())
}

/// Exercise the inline representation end to end: stay inline for
/// three packed-key pairs, promote on the 4th pair and on a heap
/// key, and keep every operation's result identical across the
/// transition.
#[test]
fn hash_inline() {
    let mut globals = Globals::new_test();
    let e = &mut Executor::default();
    let g = &mut globals;

    let mut h = HashmapInner::default();
    assert!(h.is_empty());
    assert_eq!(0, rep_of(&h));

    // fill the three inline slots
    h.insert(Value::integer(1), Value::integer(10), e, g)
        .unwrap();
    h.insert(Value::integer(2), Value::integer(20), e, g)
        .unwrap();
    h.insert(Value::integer(3), Value::integer(30), e, g)
        .unwrap();
    assert_eq!(3, rep_of(&h));
    assert_eq!(3, h.len());
    // in-place update does not promote
    h.insert(Value::integer(2), Value::integer(21), e, g)
        .unwrap();
    assert_eq!(3, rep_of(&h));
    assert_eq!(
        Some(Value::integer(21)),
        h.get(Value::integer(2), e, g).unwrap()
    );
    assert_eq!(None, h.get(Value::integer(9), e, g).unwrap());
    // a heap probe misses without promoting
    assert_eq!(None, h.get(Value::string_from_str("k"), e, g).unwrap());
    assert!(h.contains_key(Value::integer(1), e, g).unwrap());
    assert!(!h.contains_key(Value::string_from_str("k"), e, g).unwrap());

    // remove keeps order and reopens an inline slot
    assert_eq!(
        Some(Value::integer(10)),
        h.remove(Value::integer(1), e, g).unwrap()
    );
    assert_eq!(2, h.len());
    assert_eq!(None, h.remove(Value::integer(1), e, g).unwrap());
    h.insert(Value::integer(1), Value::integer(10), e, g)
        .unwrap();
    assert_eq!(
        vec![Value::integer(2), Value::integer(3), Value::integer(1)],
        h.keys()
    );

    // 4th pair promotes to the boxed map with entries preserved
    h.insert(Value::integer(4), Value::integer(40), e, g)
        .unwrap();
    assert_eq!(REP_BOXED, rep_of(&h));
    assert_eq!(4, h.len());
    assert_eq!(
        vec![
            Value::integer(2),
            Value::integer(3),
            Value::integer(1),
            Value::integer(4)
        ],
        h.keys()
    );
    assert_eq!(
        Some(Value::integer(21)),
        h.get(Value::integer(2), e, g).unwrap()
    );

    // a heap (String) key promotes even when a slot is free
    let mut h2 = HashmapInner::default();
    h2.insert(Value::string_from_str("a"), Value::integer(1), e, g)
        .unwrap();
    assert_eq!(REP_BOXED, rep_of(&h2));
    assert_eq!(
        Some(Value::integer(1)),
        h2.get(Value::string_from_str("a"), e, g).unwrap()
    );

    // inline and boxed hashes with the same entries are eql and hash
    // equal
    let mut inline = HashmapInner::default();
    inline
        .insert(Value::integer(1), Value::integer(10), e, g)
        .unwrap();
    let mut boxed = HashmapInner::default();
    boxed
        .insert(Value::integer(1), Value::integer(10), e, g)
        .unwrap();
    for i in 8..11 {
        boxed
            .insert(Value::integer(i), Value::integer(i), e, g)
            .unwrap();
    }
    assert_eq!(REP_BOXED, rep_of(&boxed));
    for i in 8..11 {
        boxed.remove(Value::integer(i), e, g).unwrap();
    }
    assert!(inline.eql(&boxed, e, g).unwrap());
    assert!(boxed.eql(&inline, e, g).unwrap());

    // shift walks the inline pairs in insertion order
    let mut s = HashmapInner::default();
    s.insert(Value::symbol_from_str("x"), Value::integer(1), e, g)
        .unwrap();
    s.insert(Value::symbol_from_str("y"), Value::integer(2), e, g)
        .unwrap();
    assert_eq!(
        Some((Value::symbol_from_str("x"), Value::integer(1))),
        s.shift(e, g).unwrap()
    );
    assert_eq!(
        Some((Value::symbol_from_str("y"), Value::integer(2))),
        s.shift(e, g).unwrap()
    );
    assert_eq!(None, s.shift(e, g).unwrap());

    // clear returns a boxed, default-less hash to the inline form
    let mut c = HashmapInner::default();
    for i in 0..5 {
        c.insert(Value::integer(i), Value::integer(i), e, g)
            .unwrap();
    }
    assert_eq!(REP_BOXED, rep_of(&c));
    c.clear().unwrap();
    assert_eq!(0, rep_of(&c));
    assert!(c.is_empty());
    c.insert(Value::integer(1), Value::integer(1), e, g)
        .unwrap();
    assert_eq!(1, rep_of(&c));

    // compare_by_identity promotes an inline hash to an ident map
    let mut ident = HashmapInner::default();
    ident
        .insert(Value::integer(1), Value::integer(10), e, g)
        .unwrap();
    ident.compare_by_identity(e, g).unwrap();
    assert!(ident.is_compare_by_identity());
    assert_eq!(
        Some(Value::integer(10)),
        ident.get(Value::integer(1), e, g).unwrap()
    );
    // ... and clear keeps the identity mode
    ident.clear().unwrap();
    assert!(ident.is_compare_by_identity());
    // switching an empty hash's mode goes both ways
    ident.set_compare_by_identity_empty(false).unwrap();
    assert!(!ident.is_compare_by_identity());
    assert_eq!(0, rep_of(&ident));
    ident.set_compare_by_identity_empty(true).unwrap();
    assert!(ident.is_compare_by_identity());

    // clone of an inline hash stays inline and is independent
    let mut orig = HashmapInner::default();
    orig.insert(Value::integer(1), Value::integer(10), e, g)
        .unwrap();
    let mut copy = orig.clone();
    assert_eq!(1, rep_of(&copy));
    copy.insert(Value::integer(2), Value::integer(20), e, g)
        .unwrap();
    assert_eq!(1, orig.len());
    assert_eq!(2, copy.len());

    // HashmapInner::new converts a small packed-key map to inline
    let mut small = RubyMap::default();
    small
        .insert(Value::integer(1), Value::integer(10), e, g)
        .unwrap();
    let conv = HashmapInner::new(small);
    assert_eq!(1, rep_of(&conv));
    assert_eq!(1, conv.len());
    let mut with_heap_key = RubyMap::default();
    with_heap_key
        .insert(Value::string_from_str("a"), Value::integer(1), e, g)
        .unwrap();
    let conv = HashmapInner::new(with_heap_key);
    assert_eq!(REP_BOXED, rep_of(&conv));
    assert_eq!(1, conv.len());
}

/// The identity-keyed arms, the default plumbing (a default forces
/// the boxed form), and the iteration guard across representations.
#[test]
fn hash_ident_and_defaults() {
    let mut globals = Globals::new_test();
    let e = &mut Executor::default();
    let g = &mut globals;

    // identity-keyed: full method surface
    let mut h = HashmapInner::default();
    h.insert(Value::integer(1), Value::integer(10), e, g)
        .unwrap();
    h.compare_by_identity(e, g).unwrap();
    h.insert(Value::integer(2), Value::integer(20), e, g)
        .unwrap();
    assert!(h.contains_key(Value::integer(1), e, g).unwrap());
    assert!(!h.contains_key(Value::integer(3), e, g).unwrap());
    assert_eq!(2, h.len());
    assert_eq!(vec![Value::integer(1), Value::integer(2)], h.keys());
    assert_eq!(vec![Value::integer(10), Value::integer(20)], h.values());
    assert_eq!(
        Some((Value::integer(1), Value::integer(10))),
        h.shift(e, g).unwrap()
    );
    assert_eq!(
        Some(Value::integer(20)),
        h.remove(Value::integer(2), e, g).unwrap()
    );
    assert_eq!(None, h.remove(Value::integer(2), e, g).unwrap());

    // ident-vs-ident eql, ident-vs-eql-keyed is always false, and
    // the ident ruby_hash arm digests by id
    let mut i1 = HashmapInner::default();
    i1.compare_by_identity(e, g).unwrap();
    i1.insert(Value::integer(1), Value::integer(10), e, g)
        .unwrap();
    let i2 = i1.clone();
    assert!(i2.is_compare_by_identity());
    assert!(i1.eql(&i2, e, g).unwrap());
    let mut plain = HashmapInner::default();
    plain
        .insert(Value::integer(1), Value::integer(10), e, g)
        .unwrap();
    assert!(!i1.eql(&plain, e, g).unwrap());
    assert!(!plain.eql(&i1, e, g).unwrap());

    // eql: length mismatch and value mismatch
    let mut short = HashmapInner::default();
    short
        .insert(Value::integer(1), Value::integer(10), e, g)
        .unwrap();
    let mut long = short.clone();
    long.insert(Value::integer(2), Value::integer(20), e, g)
        .unwrap();
    assert!(!short.eql(&long, e, g).unwrap());
    let mut diff = HashmapInner::default();
    diff.insert(Value::integer(1), Value::integer(99), e, g)
        .unwrap();
    assert!(!short.eql(&diff, e, g).unwrap());

    // an emptied boxed map can switch to identity mode
    let mut m = RubyMap::default();
    m.insert(Value::string_from_str("k"), Value::integer(1), e, g)
        .unwrap();
    let mut boxed = HashmapInner::new(m);
    boxed.remove(Value::string_from_str("k"), e, g).unwrap();
    boxed.set_compare_by_identity_empty(true).unwrap();
    assert!(boxed.is_compare_by_identity());
    // Map-arm shift
    let mut m2 = RubyMap::default();
    m2.insert(Value::string_from_str("k"), Value::integer(1), e, g)
        .unwrap();
    let mut boxed2 = HashmapInner::new(m2);
    let (sk, sv) = boxed2.shift(e, g).unwrap().unwrap();
    assert_eq!(Value::integer(1), sv);
    assert!(sk.eql(&Value::string_from_str("k"), e, g).unwrap());

    // defaults: nil normalizes to no box; a real default forces the
    // boxed representation and round-trips
    let mut d = HashmapInner::default();
    assert_eq!(Some(Value::nil()), d.defalut_value());
    assert_eq!(None, d.as_ref().default_value());
    d.insert(Value::integer(1), Value::integer(2), e, g)
        .unwrap();
    assert_eq!(1, rep_of(&d));
    d.as_mut().set_defalut_value(Value::nil(), e, g).unwrap();
    assert_eq!(1, rep_of(&d)); // nil default keeps it inline
    d.as_mut()
        .set_defalut_value(Value::integer(42), e, g)
        .unwrap();
    assert_eq!(REP_BOXED, rep_of(&d)); // a real default boxes
    assert_eq!(Some(Value::integer(42)), d.defalut_value());
    assert_eq!(Some(Value::integer(42)), d.as_ref().default_value());
    assert_eq!(
        Some(Value::integer(2)),
        d.get(Value::integer(1), e, g).unwrap()
    );
    d.as_mut().set_defalut_value(Value::nil(), e, g).unwrap();
    assert_eq!(Some(Value::nil()), d.defalut_value());
    assert!(d.as_ref().defalut_proc().is_none());
    let dm = HashmapInner::new_with_default(RubyMap::default(), Value::integer(7));
    assert_eq!(REP_BOXED, rep_of(&dm));
    assert_eq!(Some(Value::integer(7)), dm.defalut_value());

    // r2k flag travels in the flags byte and is dropped by clone
    let mut r = HashmapInner::default();
    r.set_ruby2_keywords_flag();
    assert!(r.as_ref().ruby2_keywords_flag());
    assert!(!r.clone().as_ref().ruby2_keywords_flag());
    r.as_mut().unset_ruby2_keywords_flag();
    assert!(!r.as_ref().ruby2_keywords_flag());

    // iteration guard: inline bits count up and down, and inserting
    // a new key mid-iteration fails while updating an existing one
    // succeeds
    let mut it = HashmapInner::default();
    it.insert(Value::integer(1), Value::integer(1), e, g)
        .unwrap();
    {
        let r = it.as_ref();
        let _g1 = r.iter_guard();
        let _g2 = r.iter_guard();
        assert!(r.check_iter().is_err());
    }
    assert!(it.as_ref().check_iter().is_ok());
    {
        let r = it.as_ref();
        let _g1 = r.iter_guard();
        // 3 real guards + 1 saturated no-op guard
        let _g2 = r.iter_guard();
        let _g3 = r.iter_guard();
        let _g4 = r.iter_guard();
    }
    assert!(it.as_ref().check_iter().is_ok());
    // (promotion while a guard is live — `h.each { h.default = x }` —
    // needs two aliases of the same cell and is covered by the
    // Ruby-level test `hash_default_set_during_iteration`.)
    it.as_mut()
        .set_defalut_value(Value::integer(5), e, g)
        .unwrap();
    assert_eq!(REP_BOXED, rep_of(&it));
    assert_eq!(
        Some(Value::integer(1)),
        it.get(Value::integer(1), e, g).unwrap()
    );
    assert!(it.as_ref().check_iter().is_ok());

    // Debug walks the pairs
    let mut dbg = HashmapInner::default();
    dbg.insert(Value::integer(1), Value::integer(2), e, g)
        .unwrap();
    assert!(!format!("{dbg:?}").is_empty());
}

/// Identity-keyed hashes use the inline representation too: the mode
/// bit lives in the flags byte, id probing accepts heap keys, and
/// the boxed transitions preserve the mode in both directions.
#[test]
fn hash_ident_inline() {
    let mut globals = Globals::new_test();
    let e = &mut Executor::default();
    let g = &mut globals;

    // compare_by_identity on a populated inline hash stays inline
    let mut h = HashmapInner::default();
    h.insert(Value::integer(1), Value::integer(10), e, g)
        .unwrap();
    h.compare_by_identity(e, g).unwrap();
    assert!(h.is_compare_by_identity());
    assert!(rep_of(&h) != REP_BOXED);

    // heap keys go inline under identity mode; same-content distinct
    // strings are distinct keys, and re-probing with the same object
    // hits
    let s1 = Value::string_from_str("key");
    let s2 = Value::string_from_str("key");
    h.insert(s1, Value::integer(100), e, g).unwrap();
    assert!(rep_of(&h) != REP_BOXED);
    assert_eq!(2, h.len());
    assert_eq!(Some(Value::integer(100)), h.get(s1, e, g).unwrap());
    assert_eq!(None, h.get(s2, e, g).unwrap());
    assert!(h.contains_key(s1, e, g).unwrap());
    assert!(!h.contains_key(s2, e, g).unwrap());
    assert_eq!(Some(Value::integer(100)), h.remove(s1, e, g).unwrap());
    h.insert(s1, Value::integer(100), e, g).unwrap();

    // the 4th pair promotes to the boxed IdentMap with identical
    // behavior
    h.insert(s2, Value::integer(200), e, g).unwrap();
    h.insert(Value::integer(9), Value::integer(90), e, g)
        .unwrap();
    assert_eq!(REP_BOXED, rep_of(&h));
    assert!(h.is_compare_by_identity());
    assert_eq!(4, h.len());
    assert_eq!(Some(Value::integer(100)), h.get(s1, e, g).unwrap());
    assert_eq!(Some(Value::integer(200)), h.get(s2, e, g).unwrap());

    // clear demotes a default-less boxed ident hash back to inline,
    // keeping the mode
    h.clear().unwrap();
    assert!(rep_of(&h) != REP_BOXED);
    assert!(h.is_compare_by_identity());
    h.insert(s1, Value::integer(1), e, g).unwrap();
    assert!(rep_of(&h) != REP_BOXED);

    // inline-ident and boxed-ident with the same entries are eql and
    // digest alike; ident never equals eql?-keyed
    let mut inline_i = HashmapInner::default();
    inline_i.compare_by_identity(e, g).unwrap();
    inline_i.insert(s1, Value::integer(1), e, g).unwrap();
    let mut boxed_i = HashmapInner::default();
    boxed_i.compare_by_identity(e, g).unwrap();
    boxed_i.insert(s1, Value::integer(1), e, g).unwrap();
    for i in 0..3 {
        boxed_i
            .insert(Value::integer(i), Value::integer(i), e, g)
            .unwrap();
    }
    assert_eq!(REP_BOXED, rep_of(&boxed_i));
    for i in 0..3 {
        boxed_i.remove(Value::integer(i), e, g).unwrap();
    }
    assert!(inline_i.eql(&boxed_i, e, g).unwrap());
    assert!(boxed_i.eql(&inline_i, e, g).unwrap());

    // clone keeps the identity mode (and the inline representation)
    let copy = inline_i.clone();
    assert!(copy.is_compare_by_identity());
    assert!(rep_of(&copy) != REP_BOXED);
    assert_eq!(Some(Value::integer(1)), copy.get(s1, e, g).unwrap());

    // a default still forces boxing, into an IdentMap
    let mut di = HashmapInner::default();
    di.compare_by_identity(e, g).unwrap();
    di.insert(s1, Value::integer(1), e, g).unwrap();
    di.as_mut()
        .set_defalut_value(Value::integer(7), e, g)
        .unwrap();
    assert_eq!(REP_BOXED, rep_of(&di));
    assert!(di.is_compare_by_identity());
    assert_eq!(Some(Value::integer(1)), di.get(s1, e, g).unwrap());
    assert_eq!(Some(Value::integer(7)), di.defalut_value());

    // shift preserves insertion order across the mode
    let mut sh = HashmapInner::default();
    sh.compare_by_identity(e, g).unwrap();
    sh.insert(s1, Value::integer(1), e, g).unwrap();
    sh.insert(s2, Value::integer(2), e, g).unwrap();
    let (k, v) = sh.shift(e, g).unwrap().unwrap();
    assert_eq!((s1.id(), Value::integer(1)), (k.id(), v));
    let (k, v) = sh.shift(e, g).unwrap().unwrap();
    assert_eq!((s2.id(), Value::integer(2)), (k.id(), v));
}

///
/// Read entry `i` of `v` exactly the way JIT-generated code does:
/// through the layout constants alone, never through the Rust API.
///
unsafe fn raw_entry_at(v: Value, i: usize) -> Option<(Value, Value)> {
    unsafe {
        let p = v.rvalue() as *const RValue as *const u8;
        let rep = p.add(RVALUE_OFFSET_TY + 1).read() & HASH_REP_MASK;
        if rep != HASH_REP_BOXED {
            // Inline: the representation bits double as the length.
            if i >= rep as usize {
                return None;
            }
            let pair = p.add(HASH_INLINE_PAIRS_OFFSET + i * HASH_INLINE_PAIR_STRIDE);
            return Some((
                pair.add(HASH_INLINE_KEY_OFFSET).cast::<Value>().read(),
                pair.add(HASH_INLINE_VALUE_OFFSET).cast::<Value>().read(),
            ));
        }
        let lay = hash_entries_layout().unwrap();
        let map = p.add(HASH_CONTENT_MAP_OFFSET).cast::<*const u8>().read();
        if i >= map.add(lay.len_offset).cast::<usize>().read() {
            return None;
        }
        let entry = map
            .add(lay.ptr_offset)
            .cast::<*const u8>()
            .read()
            .add(i * lay.bucket_size);
        Some((
            entry.add(lay.key_offset).cast::<Value>().read(),
            entry.add(lay.value_offset).cast::<Value>().read(),
        ))
    }
}

/// The offsets the machine-code intrinsics bake in must agree with
/// `entry_at` for both representations, across the inline→boxed
/// promotion. Every offset involved is chosen by the compiler — the
/// tuple's field order, the bucket's field order under `Value`'s
/// niche, the `Vec` word order — so a layout change has to fail here
/// rather than turn into wrong loads inside generated code.
#[test]
fn jit_layout_matches_entry_at() {
    let mut globals = Globals::new_test();
    let e = &mut Executor::default();
    let g = &mut globals;
    assert!(
        hash_entries_layout().is_some(),
        "the boxed forms must share one entry layout for the JIT to skip the tag check"
    );
    for n in [0usize, 1, 2, 3, 4, 10, 64] {
        let mut inner = HashmapInner::default();
        for i in 0..n {
            inner
                .insert(
                    Value::integer(i as i64),
                    Value::integer(i as i64 * 7 + 1),
                    e,
                    g,
                )
                .unwrap();
        }
        let v = Value::hash_from_inner(inner);
        let h = v.as_hash();
        assert_eq!(h.len(), n, "n={n}");
        // Past the end too: the intrinsics answer nil rather than trap.
        for i in 0..n + 2 {
            assert_eq!(unsafe { raw_entry_at(v, i) }, h.entry_at(i), "n={n} i={i}");
        }
    }
}

/// The identity-keyed forms are keyed by `IdentKey`, so this pins the
/// assumption that they share the `Value`-keyed layout.
#[test]
fn jit_layout_matches_entry_at_compare_by_identity() {
    let mut globals = Globals::new_test();
    let e = &mut Executor::default();
    let g = &mut globals;
    for n in [1usize, 3, 4, 10] {
        let mut inner = HashmapInner::default();
        inner.set_compare_by_identity_empty(true).unwrap();
        for i in 0..n {
            inner
                .insert(
                    Value::integer(i as i64),
                    Value::integer(i as i64 + 100),
                    e,
                    g,
                )
                .unwrap();
        }
        let v = Value::hash_from_inner(inner);
        let h = v.as_hash();
        assert_eq!(h.len(), n, "n={n}");
        for i in 0..n + 2 {
            assert_eq!(unsafe { raw_entry_at(v, i) }, h.entry_at(i), "n={n} i={i}");
        }
    }
}

/// Read `compare_by_identity?` the way generated code does.
unsafe fn raw_compare_by_identity(v: Value) -> bool {
    unsafe {
        let p = v.rvalue() as *const RValue as *const u8;
        let flags = p.add(RVALUE_OFFSET_TY + 1).read();
        if flags & HASH_REP_MASK != HASH_REP_BOXED {
            flags & HASH_INLINE_IDENT_BIT != 0
        } else {
            p.add(HASH_CONTENT_OFFSET).cast::<usize>().read() == HASH_CONTENT_TAG_IDENT
        }
    }
}

/// Read `default` (`want_proc == false`) or `default_proc` the way
/// generated code does. An inline hash never carries a default, and a
/// mismatched discriminant answers nil — exactly what the builtins do
/// via `unwrap_or_default`.
unsafe fn raw_default(v: Value, want_proc: bool) -> Value {
    unsafe {
        let p = v.rvalue() as *const RValue as *const u8;
        if p.add(RVALUE_OFFSET_TY + 1).read() & HASH_REP_MASK != HASH_REP_BOXED {
            return Value::nil();
        }
        let d = p.add(HASH_DEFAULT_OFFSET).cast::<*const u8>().read();
        if d.is_null() {
            return Value::nil();
        }
        let want = if want_proc {
            HASH_DEFAULT_TAG_PROC
        } else {
            HASH_DEFAULT_TAG_VALUE
        };
        if d.cast::<usize>().read() != want {
            return Value::nil();
        }
        d.add(HASH_DEFAULT_PAYLOAD_OFFSET).cast::<Value>().read()
    }
}

/// The identity flag has two homes — a `ty_flags` bit while inline, the
/// `HashContent` discriminant once boxed — so check both sides of the
/// promotion against the safe API.
#[test]
fn jit_layout_matches_compare_by_identity() {
    let mut globals = Globals::new_test();
    let e = &mut Executor::default();
    let g = &mut globals;
    for ident in [false, true] {
        for n in [0usize, 1, 3, 4, 10] {
            let mut inner = HashmapInner::default();
            inner.set_compare_by_identity_empty(ident).unwrap();
            for i in 0..n {
                inner
                    .insert(Value::integer(i as i64), Value::integer(i as i64), e, g)
                    .unwrap();
            }
            let v = Value::hash_from_inner(inner);
            assert_eq!(
                unsafe { raw_compare_by_identity(v) },
                v.as_hash().is_compare_by_identity(),
                "ident={ident} n={n}"
            );
        }
    }
}

/// `Hash#default` / `#default_proc` read the same `Option<Box<..>>` slot
/// and differ only in which discriminant they accept, so both are pinned
/// here for the no-default and value-default cases. The default-proc case
/// needs a real `Proc` and is covered from Ruby
/// (`builtins::hash::tests::hash_default_accessors_jit`).
#[test]
fn jit_layout_matches_default() {
    let mut globals = Globals::new_test();
    let g = &mut globals;
    let _ = &g;

    // No default: nil from both, in either representation.
    for n in [0usize, 4] {
        let mut inner = HashmapInner::default();
        let e = &mut Executor::default();
        for i in 0..n {
            inner
                .insert(Value::integer(i as i64), Value::integer(i as i64), e, g)
                .unwrap();
        }
        let v = Value::hash_from_inner(inner);
        assert!(unsafe { raw_default(v, false) }.is_nil(), "n={n}");
        assert!(unsafe { raw_default(v, true) }.is_nil(), "n={n}");
    }

    // Value default: `default` returns it, `default_proc` stays nil.
    let d = Value::integer(42);
    let inner = HashmapInner::new_with_default(RubyMap::new(), d);
    let v = Value::hash_from_inner(inner);
    assert_eq!(unsafe { raw_default(v, false) }, d);
    assert_eq!(
        unsafe { raw_default(v, false) },
        v.as_hash().default_value().unwrap()
    );
    assert!(unsafe { raw_default(v, true) }.is_nil());
}
