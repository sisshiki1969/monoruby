//! The fstring table.
//!
//! CRuby keeps one String per content (`rb_fstring`): `-str`, a frozen
//! string literal, `Symbol#name`, `Module#name`, and the copy a Hash
//! makes of an unfrozen String key (`rb_hash_key_str`) all answer it, so
//! `h.keys[0].equal?(-"k")`. This is that table: content (bytes and
//! encoding) → the fstring of that content.
//!
//! The table is *weak*: the collector does not trace it. An entry is
//! found by content while its String is alive and taken out when the
//! String's cell is freed (`RValue::release_owned`, the way CRuby's
//! `rb_str_free` deletes from its table). Whoever wants an fstring to
//! stay has to hold it like any other object: a literal is held by the
//! bytecode that names it (`Store::push_literal`), a name by its Symbol
//! (`Globals::symbol_names`) or its class, while what a program
//! makes as it runs — `-str`, a Hash key, a key of a JSON object — goes
//! when the program lets go of it. (Such Strings were rooted by a pool
//! of their own once, and a process that parsed JSON keyed by ids grew
//! for as long as it ran: #3063.)
//!
//! An entry may name a String nothing references any more. Until a
//! collection finds it dead, handing it out again is sound: an fstring
//! is a bare frozen String, with nothing behind it to trace. Once a
//! collection has found it dead it must not be: the sweep is lazy
//! (`Allocator::lazy_sweep_step`), so Ruby code runs between the mark
//! that condemned the String and the sweep that frees it, and a String
//! handed out in between would be freed under its new holder. Such an
//! entry is treated as absent (`alloc::is_unswept_garbage`), and an
//! entry for a new String goes in next to it; `forget` removes only the
//! entry naming the cell it is given, so the sweep that frees the old
//! String leaves the new one alone.
//!
//! `forget` finds the entry by hashing the String's content, so an
//! fstring this table holds must own its bytes: a view's root may be
//! freed earlier in the same sweep, and the content `forget` would hash
//! is then gone, leaving an entry for a freed cell (#2559). The Strings
//! made here are copied out of a view (`RStringInner::fstring_copy`), and
//! `string_substring` never turns an fstring into a view.
//!
//! A sweep can run inside any allocation, and so drop an fstring (and
//! call `forget`) there: nothing may allocate while it holds the table's
//! borrow.
//!
//! An entry keeps the 64-bit hash of its content, computed once per
//! operation and never again. Two contents with one hash are two
//! entries, told apart by comparing the contents.

use super::*;
use crate::vm::FSTRINGS;
use hashbrown::HashTable;
use std::convert::Infallible;
use std::hash::{Hash, Hasher};

/// The hash of the content and the fstring of that content, as a raw
/// cell (not a root).
type Entry = (u64, Value);

/// The live fstrings, by content.
#[derive(Default)]
pub(crate) struct FstringTable {
    table: HashTable<Entry, (), (), Infallible>,
}

fn content_hash(bytes: &[u8], enc: Encoding) -> u64 {
    let mut hasher = fxhash::FxHasher::default();
    hasher.write(bytes);
    enc.hash(&mut hasher);
    // The table takes its bucket from the low bits and its tag from the
    // high ones; Fx leaves the low ones the weaker.
    let h = hasher.finish();
    h ^ (h >> 32)
}

#[inline]
fn has_content(v: Value, bytes: &[u8], enc: Encoding) -> bool {
    let s = v.as_rstring_inner();
    s.encoding() == enc && s.as_bytes() == bytes
}

/// Whether the table's entry `v` is garbage a lazy sweep has yet to
/// free: such an entry is no longer there.
fn is_dead(v: Value) -> bool {
    crate::alloc::is_unswept_garbage(v.rvalue())
}

#[inline]
fn lookup(hash: u64, bytes: &[u8], enc: Encoding) -> Option<Value> {
    FSTRINGS.with_borrow(|t| {
        let Ok(found) = t.table.find(
            hash,
            |(h, v), _, _| Ok(*h == hash && !is_dead(*v) && has_content(*v, bytes, enc)),
            &mut (),
            &mut (),
        );
        found.map(|(_, v)| *v)
    })
}

/// Enter `v`, whose content `lookup` has not found.
fn insert(hash: u64, v: Value) {
    debug_assert!(v.rvalue().is_fstr());
    debug_assert!(!v.as_rstring_inner().is_shared(), "an fstring must own its bytes");
    FSTRINGS.with_borrow_mut(|t| {
        t.table.insert_unique(hash, (hash, v), |(h, _)| *h);
    });
}

/// The fstring of `(bytes, enc)`: the one that is alive, or the String
/// `make` answers — a frozen bare String of that content with the
/// fstring bit set — which becomes it.
///
/// `make` runs outside the table's borrow: it allocates, and an
/// allocation may sweep, which drops dead fstrings and so calls `forget`
/// on the table. A sweep only takes entries out, so what `lookup` did not
/// find is still not there afterwards.
pub(crate) fn intern(bytes: &[u8], enc: Encoding, make: impl FnOnce() -> Value) -> Value {
    let hash = content_hash(bytes, enc);
    if let Some(v) = lookup(hash, bytes, enc) {
        return v;
    }
    let v = make();
    insert(hash, v);
    v
}

/// The fstring of `(bytes, enc)` (`rb_fstring_new`), made if there is
/// none. Nothing but the caller holds it.
pub(crate) fn fstr(bytes: &[u8], enc: Encoding) -> Value {
    intern(bytes, enc, || {
        // With a spare byte, so that its substrings can share its buffer
        // (`RStringInner::fstring_copy`).
        let inner = RStringInner::from_encoding_scanned(bytes, enc).fstring_copy();
        let mut v = Value::string_from_inner(inner);
        v.set_fstring();
        v
    })
}

/// The fstring of the content of `s`, a frozen, bare String: when there
/// is none yet, `s` itself becomes it instead of a copy, as CRuby's
/// `rb_fstring` registers an already frozen receiver.
pub(crate) fn register(mut s: Value) -> Value {
    debug_assert!(s.is_frozen());
    let inner = s.as_rstring_inner();
    let hash = content_hash(inner.as_bytes(), inner.encoding());
    if let Some(v) = lookup(hash, inner.as_bytes(), inner.encoding()) {
        return v;
    }
    // An fstring owns its bytes (#2559): a view is made independent
    // first, as CRuby's `str_make_independent`.
    s.as_rstring_inner_mut().detach();
    s.set_fstring();
    insert(hash, s);
    s
}

/// `cell`, an fstring, is being freed: it stops being findable. During
/// the interpreter's teardown there is no table left to update.
pub(crate) fn forget(cell: &RValue) {
    // SAFETY: the caller hands in a String cell.
    let s = unsafe { cell.as_rstring() };
    let hash = content_hash(s.as_bytes(), s.encoding());
    let _ = FSTRINGS.try_with(|t| {
        let mut t = t.borrow_mut();
        let Ok(found) = t.table.find_entry(
            hash,
            |(_, v), _, _| Ok(std::ptr::eq(v.rvalue(), cell)),
            &mut (),
            &mut (),
        );
        if let Ok(entry) = found {
            entry.remove();
        }
    });
}

/// How many Strings the table holds, for the tests.
#[cfg(test)]
pub(crate) fn len() -> usize {
    FSTRINGS.with_borrow(|t| t.table.len())
}

#[cfg(test)]
mod tests {
    use crate::tests::*;
    use crate::value::Encoding;

    #[test]
    fn key_copies_leave_the_table_when_they_are_collected() {
        // Each test runs on a thread, and so an interpreter, of its own.
        let before = super::len();
        let res = run_test_no_result_check(
            r##"
            h = {}
            20_000.times { |i| h["fstring-table-key-#{i}"] = i }
            # A second Hash asks for the same contents and adds nothing.
            g = {}
            20_000.times { |i| g["fstring-table-key-#{i}"] = i }
            h.keys[123].equal?(g.keys[123]) && h.keys[7].equal?(-"fstring-table-key-7")
            "##,
        );
        assert!(res.as_bool());
        // The 20,000 keys, once, and the frozen literals of the builtins.
        let held = super::len() - before;
        assert!((20_000..23_000).contains(&held), "held {held}");
        // Nothing references the Hashes of the run above any more; what
        // stays is the literals of the interpreter that runs this.
        run_test_no_result_check("GC.start; GC.start; nil");
        let left = super::len().saturating_sub(before);
        assert!(left < 3_000, "{left} of {held} entries survived");
    }

    #[test]
    fn a_key_copy_is_not_turned_into_a_view() {
        // #2559: a key copy of 128 bytes has no spare byte in its buffer.
        // The `$~` snapshot a block `gsub` takes used to move that buffer
        // to a hidden root and make the fstring a view of it; when both
        // died in one collection and the root was swept first, the
        // fstring's entry outlived its cell.
        run_test_once(
            r##"
            res = []
            6.times do |round|
              h = {}
              500.times { |i| h[format("%-128s", "key-#{round}-#{i}")] = i }
              h.each_key { |key| key.gsub(/k/) { "K" } }
              k = h.keys[0]
              res << k.equal?(-format("%-128s", "key-#{round}-0")) << k[1, 60]
              h = k = nil
              GC.start
              g = {}
              500.times { |i| g[format("%-128s", "key-#{round}-#{i}")] = i }
              res << g.size
            end
            res
            "##,
        );
    }

    #[test]
    fn a_key_that_is_a_view_gets_a_copy_of_its_own() {
        // #2559: a key that is itself a view (a long substring) used to
        // give a key copy viewing the same root.
        run_test_once(
            r##"
            res = []
            6.times do |round|
              h = {}
              500.times { |i| h[format("%-300s", "key-#{round}-#{i}")[0, 100]] = i }
              h = nil
              GC.start
              g = {}
              500.times { |i| g[format("%-100s", "key-#{round}-#{i}")] = i }
              res << g.size << g.keys[3].frozen?
            end
            res
            "##,
        );
    }

    #[test]
    fn uminus_of_a_frozen_view_is_itself() {
        // `-str` registers a frozen bare String as it is, made independent
        // of its root first (`str_make_independent`).
        run_test_once(
            r##"
            big = "v" * 300 + "tail"
            s = big[100, 120].freeze
            t = -s
            [t.equal?(s), (-(("v" * 20) + ("v" * 100))).equal?(t), t[3, 50]]
            "##,
        );
    }

    #[test]
    fn run_time_fstrings_are_collected() {
        // #3063: `-str`, the keys of a parsed JSON object and what
        // `Marshal.load(freeze: true)` answers were rooted for good.
        let before = super::len();
        let res = run_test_no_result_check(
            r##"
            require "json"
            n = 5_000
            a = Array.new(n) { |i| -"run-time-#{i}" }
            b = Array.new(n) { |i| "run-time-frozen-#{i}".freeze.then { |s| -s } }
            c = Array.new(n) { |i| JSON.parse(%({"run-time-json-#{i}": 1})) }
            d = Marshal.load(Marshal.dump(Array.new(n) { |i| "run-time-marshal-#{i}" }), freeze: true)
            [
              a[7].equal?(-"run-time-7"),
              b[7].equal?(-"run-time-frozen-7"),
              c[7].keys[0].equal?(-"run-time-json-7"),
              d[7].equal?(-"run-time-marshal-7"),
            ].all?
            "##,
        );
        assert!(res.as_bool());
        let held = super::len() - before;
        assert!(held >= 20_000, "held {held}");
        run_test_no_result_check("GC.start; GC.start; nil");
        let left = super::len().saturating_sub(before);
        assert!(left < 3_000, "{left} of {held} entries survived");
    }

    #[test]
    fn literals_are_held_by_the_bytecode() {
        // The table does not keep a literal alive, so every place that
        // names one has to: each of these is evaluated before and after
        // a collection, between which nothing else references it, and
        // the cells a wrongly freed one would leave are used again.
        run_test_once(
            r##"
            src = <<~'RUBY'
              # frozen_string_literal: true
              def lit_plain = "lit-held-plain"
              def lit_bytes = "lit-held-ÿ"
              def lit_array = ["lit-held-elem", 1]
              def lit_hash = { "lit-held-key" => "lit-held-value" }
              def lit_hash_dyn(x) = { "lit-held-dynkey" => x }
              def lit_interp(x) = "lit-held-head#{x}lit-held-tail"
            RUBY
            eval(src)
            eval(<<~'RUBY')
              def lit_freeze = "lit-held-freeze".freeze
              def lit_when(x)
                case x
                when "lit-held-when" then 1
                when Integer then 2
                end
              end
            RUBY
            subject = ["lit-held", "when"].join("-")
            all = -> {
              [
                lit_plain, lit_bytes, lit_array, lit_hash, lit_hash_dyn(1), lit_interp(2),
                lit_freeze, lit_when(subject), lit_when(3),
              ]
            }
            res = []
            res << all.()
            ids = [lit_plain, lit_freeze, lit_array[0], lit_hash.keys[0], lit_hash_dyn(1).keys[0]].map(&:object_id)
            3.times do |round|
              GC.start
              junk = Array.new(20_000) { |i| -"lit-junk-#{round}-#{i}" }
              res << all.() << junk.size
              junk = nil
            end
            res << (ids == [lit_plain, lit_freeze, lit_array[0], lit_hash.keys[0], lit_hash_dyn(1).keys[0]].map(&:object_id))
            res << lit_plain.equal?(-["lit-held", "plain"].join("-"))
            res
            "##,
        );
    }

    #[test]
    fn contents_with_one_hash_are_two_fstrings() {
        // Two 16-byte contents that Fx, a word at a time, hashes alike:
        // the second word makes up for the difference in the first.
        const K: u64 = 0x517c_c1b7_2722_0a95;
        let content = |w1: u64| {
            let w2 = w1.wrapping_mul(K).rotate_left(5) ^ 0x0123_4567_89ab_cdef;
            [w1.to_le_bytes(), w2.to_le_bytes()].concat()
        };
        let (a, b) = (content(1), content(2));
        assert_ne!(a, b);
        let enc = Encoding::Ascii8;
        assert_eq!(super::content_hash(&a, enc), super::content_hash(&b, enc));
        // Each is told from the other by its bytes, and is found again.
        run_test_once(
            r##"
            content = ->(w1) {
              h = (w1 * 0x517cc1b727220a95) & 0xffff_ffff_ffff_ffff
              [w1, (((h << 5) | (h >> 59)) & 0xffff_ffff_ffff_ffff) ^ 0x0123456789abcdef].pack("Q<2")
            }
            res = []
            3.times do
              x, y, z = [1, 2, 3].map { |i| -content.(i) }
              res << [x, y, z] << [x, y, z].each_with_index.map { |s, i| s.equal?(-content.(i + 1)) }
              x = nil
              GC.start
              res << y.equal?(-content.(2)) << z.equal?(-content.(3)) << (-content.(1) == content.(1))
              y = z = nil
              GC.start
            end
            res
            "##,
        );
    }

    #[test]
    fn names_are_the_fstrings_of_their_content() {
        // #3064: `Symbol#name` and `Module#name` answer the table's
        // String, whichever of the two is made first.
        run_test_with_prelude(
            r##"
            us = "US-ASCII"
            anon = Class.new
            anon.const_set(:Inner, Class.new)
            temp = Class.new
            temp.set_temporary_name("fake<name>")
            [
              :fstring_name_a.name.equal?(-"fstring_name_a".encode(us)),
              (first = -"fstring_name_b".encode(us); :fstring_name_b.name.equal?(first)),
              :"fstring_é".name.equal?(-"fstring_é"),
              :"fstring_é".name.equal?(-"fstring_é".b),
              :+.name.equal?(-"+".encode(us)),
              "\xff\xfe".b.to_sym.name.equal?(-"\xff\xfe".b),
              Comparable.name.equal?(-"Comparable".encode(us)),
              FstringOuter::Inner.name.equal?(-"FstringOuter::Inner".encode(us)),
              FstringOuter.name.equal?(:FstringOuter.name),
              FstringOuter::Été.name.equal?(-"FstringOuter::Été"),
              anon::Inner.name.equal?(-(+anon::Inner.name)),
              # The one name that is no fstring.
              temp.name.equal?(-(+temp.name)),
              temp.name.equal?(temp.name),
              temp.name.frozen?,
              temp.name.singleton_class.frozen?,
              (:fstring_name_a.name.singleton_class rescue $!.class.to_s),
            ]
            "##,
            r##"
            module FstringOuter
              class Inner; end
              class Été; end
            end
            "##,
        );
    }

    #[test]
    fn names_are_held_by_their_symbol_and_class() {
        run_test_with_prelude(
            r##"
            GC.start
            100.times { |i| -"name-held-filler-#{i}" }
            GC.start
            [
              $name_ids == [:name_held_sym.name.object_id, NameHeldClass.name.object_id],
              :name_held_sym.name,
              NameHeldClass.name,
              :name_held_sym.name.equal?(-"name_held_sym".encode("US-ASCII")),
              NameHeldClass.name.equal?(-"NameHeldClass".encode("US-ASCII")),
            ]
            "##,
            r##"
            class NameHeldClass; end
            $name_ids = [:name_held_sym.name.object_id, NameHeldClass.name.object_id]
            "##,
        );
    }
}
