//! Each process fstring is a frozen RValue outside the arena, with a
//! precomputed coderange and no outgoing GC edges. Ruby uses its address
//! directly. Major collections trace these leaves in a per-VM side table.
//! A cell lives until every VM releases it, or forever once a permanent ID pins it.
//! A pre-frozen receiver registered by unary minus keeps its own identity
//! within that VM. Only these arena strings participate in lazy sweeping.

use super::*;
use crate::fork::ForkableRwLock;
use hashbrown::HashTable;
use std::convert::Infallible;
use std::hash::{Hash, Hasher};

static POOL: ForkableRwLock<FstringTable> = ForkableRwLock::new(FstringTable::default);
pub(crate) type ForkLock = crate::fork::ForkGuard<FstringTable>;

pub(crate) fn prepare_fork() -> ForkLock {
    POOL.prepare_fork()
}

fn vm_id() -> usize {
    crate::vm::vm() as *const _ as usize
}

struct Entry {
    hash: u64,
    canonical: Value,
    permanent: bool,
    // The identifier table owns a reference until every VM has dropped
    // this immediate symbol, independently of String references.
    dynamic: Option<IdentId>,
    handles: smallvec::SmallVec<[(usize, Value); 1]>,
}

impl Drop for Entry {
    fn drop(&mut self) {
        // SAFETY: created by Box::into_raw in entry(). The last VM has
        // released the cell. Pinned entries are never removed. RValue's union
        // needs its active field dropped explicitly, without calling forget.
        unsafe {
            let mut cell = Box::from_raw(self.canonical.id() as *mut RValue);
            ManuallyDrop::drop(&mut cell.kind.string);
        }
    }
}

#[derive(Default)]
pub(crate) struct FstringTable {
    table: HashTable<Entry, (), (), Infallible>,
}

impl FstringTable {
    fn entry(&mut self, hash: u64, bytes: &[u8], enc: Encoding) -> &mut Entry {
        let Ok(found) = self.table.find_entry(
            hash,
            |e, _, _| Ok(e.hash == hash && has_content(e.canonical, bytes, enc)),
            &mut (),
            &mut (),
        );
        match found {
            Ok(e) => e.into_mut(),
            Err(_) => {
                let inner = RStringInner::fstring_from_bytes(bytes, enc, enc.classify(bytes));
                let mut cell = Box::new(RValue::new_string_from_inner(inner));
                cell.set_fstr();
                cell.header.set_age(AGE_MAX);
                cell.set_old();
                let entry = Entry {
                    hash,
                    canonical: Value::from_ptr(Box::into_raw(cell)),
                    permanent: false,
                    dynamic: None,
                    handles: Default::default(),
                };
                self.table.insert_unique(hash, entry, |e| e.hash).into_mut()
            }
        }
    }
}

/// The identifier table borrows bytes for reverse lookup. Pinned cells
/// never move or disappear. Only expose read-only operations on them:
/// even frozen Ruby objects normally have mutable metadata.
#[repr(transparent)]
#[derive(Copy, Clone)]
pub(crate) struct Pinned(Value);

impl Pinned {
    pub(crate) fn bytes(self) -> &'static [u8] {
        // SAFETY: the pool permanently owns this immutable cell and buffer.
        let cell = unsafe { &*(self.0.id() as *const RValue) };
        unsafe { cell.as_rstring() }.as_bytes()
    }

    pub(crate) fn encoding(self) -> Encoding {
        self.0.as_rstring_inner().encoding()
    }

    #[cfg(test)]
    pub(crate) fn id(self) -> u64 {
        self.0.id()
    }
}

pub(crate) fn pin(bytes: &[u8], enc: Encoding) -> Pinned {
    let mut pool = POOL.write().unwrap();
    let entry = pool.entry(content_hash(bytes, enc), bytes, enc);
    entry.permanent = true;
    Pinned(entry.canonical)
}

// Called only with the identifier lock held. Lock order is ID -> POOL.
pub(crate) fn dynamic(
    bytes: &[u8],
    enc: Encoding,
    hash: u64,
    candidate: IdentId,
) -> (IdentId, Value, Value) {
    let mut pool = POOL.write().unwrap();
    let entry = pool.entry(hash, bytes, enc);
    let id = *entry.dynamic.get_or_insert(candidate);
    // Establish the VM's handle while the bucket is already in hand.
    // Symbol#name can then return it directly, including on the first call.
    (id, entry.canonical, expose(entry, None))
}

pub(crate) fn dynamic_id(bytes: &[u8], enc: Encoding) -> Option<IdentId> {
    let hash = content_hash(bytes, enc);
    let pool = POOL.read().unwrap();
    let Ok(found) = pool.table.find(
        hash,
        |e, _, _| Ok(e.hash == hash && has_content(e.canonical, bytes, enc)),
        &mut (),
        &mut (),
    );
    found?.dynamic
}

pub(crate) fn detach_symbol(id: IdentId, v: Value) {
    let inner = v.as_rstring_inner();
    let hash = content_hash(inner.as_bytes(), inner.encoding());
    let mut pool = POOL.write().unwrap();
    let Ok(found) =
        pool.table
            .find_entry(hash, |e, _, _| Ok(e.dynamic == Some(id)), &mut (), &mut ());
    let mut slot = found.ok().expect("symbol owns its fstring");
    let e = slot.get_mut();
    e.dynamic = None;
    if !e.permanent && e.handles.is_empty() {
        slot.remove();
    }
}

pub(crate) fn remove_vm(vm: &crate::vm::Vm) {
    retain_vms(|id| id != vm as *const _ as usize);
}

pub(crate) fn after_fork() {
    let current = vm_id();
    retain_vms(|id| id == current);
}

fn retain_vms(keep: impl Fn(usize) -> bool) {
    POOL.write().unwrap().table.retain(|entry| {
        entry.handles.retain(|(id, _)| keep(*id));
        entry.permanent || entry.dynamic.is_some() || !entry.handles.is_empty()
    });
}

pub(crate) fn content_hash(bytes: &[u8], enc: Encoding) -> u64 {
    let mut hasher = fxhash::FxHasher::default();
    hasher.write(bytes);
    enc.hash(&mut hasher);
    // The table takes its bucket from the low bits and its tag from the
    // high ones; Fx leaves the low ones the weaker.
    let h = hasher.finish();
    h ^ (h >> 32)
}

#[inline]
pub(crate) fn has_content(v: Value, bytes: &[u8], enc: Encoding) -> bool {
    let s = v.as_rstring_inner();
    s.encoding() == enc && s.as_bytes() == bytes
}

#[derive(Default)]
pub(crate) struct Local {
    // canonical address -> the frozen receiver of unary minus in this VM.
    registered: fxhash::FxHashMap<u64, Value>,
    // Foreign code may write through a pointer. Never expose the shared
    // buffer, even to nominally read-only calls. Keep each address stable.
    buffers: fxhash::FxHashMap<u64, Box<[u8]>>,
}

pub(crate) fn native_ptr(v: Value) -> *mut u8 {
    debug_assert!(v.is_process_string());
    crate::vm::STRING_STATE.with_borrow_mut(|local| {
        local
            .buffers
            .entry(v.id())
            .or_insert_with(|| {
                let bytes = v.as_rstring_inner().as_bytes();
                let mut buf = vec![0; bytes.len().max(23) + 4];
                buf[..bytes.len()].copy_from_slice(bytes);
                buf.into_boxed_slice()
            })
            .as_mut_ptr()
    })
}

fn registered(canonical: Value) -> Option<Value> {
    crate::vm::STRING_STATE.with_borrow(|local| {
        local
            .registered
            .get(&canonical.id())
            .copied()
            .filter(|v| !crate::alloc::is_unswept_garbage(v.rvalue()))
    })
}

/// Pinned names need neither a pool lookup nor a VM-specific String.
pub(crate) fn symbol_name(sym: IdentId) -> Value {
    let v = sym.canonical_name().0;
    if let Some(receiver) = registered(v) {
        return receiver;
    }
    crate::alloc::ALLOC.with_borrow_mut(|a| a.expose_permanent(v));
    v
}

pub(crate) fn fstr(bytes: &[u8], enc: Encoding) -> Value {
    intern(bytes, enc, None)
}

pub(crate) fn register(s: Value) -> Value {
    if s.rvalue().is_fstr() {
        return s;
    }
    let inner = s.as_rstring_inner();
    intern(inner.as_bytes(), inner.encoding(), Some(s))
}

fn intern(bytes: &[u8], enc: Encoding, receiver: Option<Value>) -> Value {
    let hash = content_hash(bytes, enc);
    let mut pool = POOL.write().unwrap();
    expose(pool.entry(hash, bytes, enc), receiver)
}

fn expose(e: &mut Entry, receiver: Option<Value>) -> Value {
    let vm = vm_id();
    let v = e.canonical;
    if let Some(s) = registered(v) {
        return s;
    }
    crate::alloc::ALLOC.with_borrow_mut(|a| {
        if a.has_fstring(v) {
            return v;
        }
        if let Some(mut s) = receiver {
            // A view's root might otherwise be swept before forget (#2559).
            s.as_rstring_inner_mut().detach();
            s.set_fstring();
            crate::vm::STRING_STATE.with_borrow_mut(|local| {
                local.registered.insert(v.id(), s);
            });
            e.handles.push((vm, s));
            return s;
        }
        if e.permanent {
            a.expose_permanent(v);
        } else {
            e.handles.push((vm, v));
            a.expose_fstring(v);
        }
        v
    })
}

/// Remove the reference of a VM that no longer reaches a shared cell.
pub(crate) fn release(addr: usize) {
    crate::vm::STRING_STATE.with_borrow_mut(|local| {
        local.buffers.remove(&(addr as u64));
    });
    let v = Value::from_u64(addr as u64);
    let inner = v.as_rstring_inner();
    remove_handle(
        vm_id(),
        v.id(),
        content_hash(inner.as_bytes(), inner.encoding()),
    );
}

/// Only arena-allocated registered receivers pass through lazy sweep.
pub(crate) fn forget(cell: &RValue) {
    let Some(vm) = crate::vm::vm_try() else {
        return;
    };
    // SAFETY: the caller hands in a String cell.
    let s = unsafe { cell.as_rstring() };
    remove_handle(
        vm as *const _ as usize,
        cell as *const _ as u64,
        content_hash(s.as_bytes(), s.encoding()),
    );
}

fn remove_handle(vm: usize, addr: u64, hash: u64) {
    let mut pool = POOL.write().unwrap();
    let Ok(found) = pool.table.find_entry(
        hash,
        |e, _, _| {
            Ok(e.hash == hash
                && (e.canonical.id() == addr
                    || e.handles.iter().any(|(id, v)| *id == vm && v.id() == addr)))
        },
        &mut (),
        &mut (),
    );
    if let Ok(mut slot) = found {
        let e = slot.get_mut();
        if addr != e.canonical.id() {
            crate::vm::STRING_STATE.with_borrow_mut(|local| {
                if local
                    .registered
                    .get(&e.canonical.id())
                    .is_some_and(|v| v.id() == addr)
                {
                    local.registered.remove(&e.canonical.id());
                }
            });
        }
        e.handles.retain(|(id, v)| *id != vm || v.id() != addr);
        if !e.permanent && e.dynamic.is_none() && e.handles.is_empty() {
            slot.remove();
        }
    }
}

#[cfg(test)]
fn len() -> usize {
    let vm = vm_id();
    POOL.read()
        .unwrap()
        .table
        .iter()
        .map(|e| e.handles.iter().filter(|(id, _)| *id == vm).count())
        .sum()
}

#[cfg(test)]
mod tests {
    use crate::tests::*;
    use crate::value::Encoding;

    fn canonical(bytes: &[u8], enc: Encoding) -> Option<u64> {
        let hash = super::content_hash(bytes, enc);
        let pool = super::POOL.read().unwrap();
        let Ok(found) = pool.table.find(
            hash,
            |e, _, _| Ok(e.hash == hash && super::has_content(e.canonical, bytes, enc)),
            &mut (),
            &mut (),
        );
        found.map(|e| e.canonical.id())
    }

    #[test]
    fn registered_dynamic_name_survives_minor_gc() {
        let result = run_test_no_result_check(
            r##"
            def register_name(i)
              str = -("minor_sym_#{i}".encode("US-ASCII").freeze)
              [str.to_sym, str.object_id]
            end
            pairs = Array.new(128) { |i| register_name(i) }
            GC.start(full_mark: false, immediate_sweep: true)
            pairs.each_with_index.all? { |(sym, id), i|
              sym.name.object_id == id && "minor_sym_#{i}".to_sym.equal?(sym)
            }
            "##,
        );
        assert!(result.as_bool());
    }

    #[test]
    fn dynamic_symbol_lasts_until_last_vm_exits() {
        let bytes = b"__temporary_symbol_two_vm_9321__";
        let enc = Encoding::UsAscii;
        let (tx, rx) = std::sync::mpsc::channel();
        let (done, wait) = std::sync::mpsc::channel();
        let first = std::thread::spawn(move || {
            let id = crate::IdentId::runtime(bytes, enc, false).unwrap();
            tx.send((id, id.runtime_name().id())).unwrap();
            wait.recv().unwrap();
            assert_eq!(super::dynamic_id(bytes, enc), Some(id));
        });
        let (id, name) = rx.recv().unwrap();
        std::thread::spawn(move || {
            let other = crate::IdentId::runtime(bytes, enc, false).unwrap();
            assert_eq!(id, other);
            assert_eq!(name, other.runtime_name().id());
        })
        .join()
        .unwrap();
        done.send(()).unwrap();
        first.join().unwrap();
        assert_eq!(super::dynamic_id(bytes, enc), None);
        assert_eq!(canonical(bytes, enc), None);
    }

    #[test]
    fn dynamic_symbol_and_string_have_independent_lifetimes() {
        let res = run_test_no_result_check(
            r##"
            def discarded_symbol(text)
              sym = text.intern
              [sym.object_id, sym.name]
            end
            text = "transient_symbol_#{1738}"
            id, name = discarded_symbol(text)
            GC.start
            GC.start
            fresh = text.to_sym
            fresh.object_id != id && fresh.name.equal?(name)
        "##,
        );
        assert!(res.as_bool());
    }

    #[test]
    fn promotion_preserves_id_after_last_owner_exits() {
        let text = "__dynamic_promotion_2317__";
        let id = std::thread::spawn(move || {
            let id = crate::IdentId::runtime(text.as_bytes(), Encoding::UsAscii, false).unwrap();
            assert!(id.high());
            assert_eq!(crate::IdentId::get_id(text), id);
            id
        })
        .join()
        .unwrap();
        assert_eq!(crate::IdentId::try_get_id(text), Some(id));
        assert_eq!(super::dynamic_id(text.as_bytes(), Encoding::UsAscii), None);
        assert_eq!(
            canonical(text.as_bytes(), Encoding::UsAscii),
            Some(id.canonical_name().id())
        );
    }

    #[test]
    fn process_strings_are_shared_and_released_at_last_vm_exit() {
        let bytes = b"__fstring_two_vms_teardown_1071__";
        let enc = Encoding::UsAscii;
        let (tx, rx) = std::sync::mpsc::channel();
        let (done, wait) = std::sync::mpsc::channel();
        let first = std::thread::spawn(move || {
            let v = super::fstr(bytes, enc);
            tx.send((v.id(), canonical(bytes, enc).unwrap())).unwrap();
            wait.recv().unwrap();
            assert_eq!(v.id(), super::fstr(bytes, enc).id());
        });
        let (handle, shared) = rx.recv().unwrap();
        std::thread::spawn(move || {
            let v = super::fstr(bytes, enc);
            assert_eq!(v.id(), handle);
            assert_eq!(v.id(), shared);
            assert_eq!(canonical(bytes, enc), Some(shared));
        })
        .join()
        .unwrap();
        assert_eq!(canonical(bytes, enc), Some(shared));
        done.send(()).unwrap();
        first.join().unwrap();
        assert_eq!(canonical(bytes, enc), None);
    }

    #[test]
    fn native_buffer_cannot_modify_shared_bytes() {
        let v = super::fstr(b"native_buffer_probe", Encoding::UsAscii);
        let ptr = super::native_ptr(v);
        // SAFETY: the VM owns this private, non-empty, NUL-terminated buffer.
        unsafe { *ptr = b'X' };
        assert_eq!(v.as_rstring_inner().as_bytes(), b"native_buffer_probe");
        assert_eq!(super::native_ptr(v), ptr);
    }

    #[test]
    fn interning_pins_the_existing_process_string() {
        let name = "__fstring_promoted_to_symbol_1071__";
        let enc = Encoding::UsAscii;
        let shared = std::thread::spawn(move || {
            let v = super::fstr(name.as_bytes(), enc);
            let before = canonical(name.as_bytes(), enc).unwrap();
            let id = crate::IdentId::get_id(name);
            assert_eq!(id.canonical_name().id(), before);
            assert_eq!(v.id(), before);
            assert_eq!(super::symbol_name(id).id(), v.id());
            before
        })
        .join()
        .unwrap();
        assert_eq!(canonical(name.as_bytes(), enc), Some(shared));
        assert_eq!(crate::IdentId::get_id(name).canonical_name().id(), shared);
    }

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
