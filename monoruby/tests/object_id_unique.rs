//! `#object_id` is a number issued by its first call, never given to a
//! second object (#3061), and what resolves or shows one.

extern crate monoruby;
use monoruby::tests::*;

/// Ids of dead objects do not come back: monoruby's were addresses, and
/// a reused cell answered the id of the object before it.
#[test]
fn ids_are_not_reused_after_a_collection() {
    run_test_once(
        r##"
        def ids(n) = Array.new(n) { Object.new.object_id }
        a = ids(1000)
        GC.start
        b = ids(2000)
        GC.start(full_mark: false)
        c = Array.new(1000) { |i| "s#{i}".object_id }
        all = a + b + c
        [all.uniq.size, all.all? { |i| i % 8 == 0 && i >= 8 }, all.sort == all]
        "##,
    );
}

/// The id stays with the object through collections and mutation, and
/// also through the JIT's inline form and `__id__`.
#[test]
fn ids_are_stable() {
    run_test(
        r##"
        def oid(o) = o.object_id
        objs = [Object.new, "str", "lit".freeze, [1], {a: 1}, 2**70, 1e300, String, Kernel, (1..2), proc {}, 1, nil, true, 1.5]
        ids = objs.map { |o| oid(o) }
        objs[1] << "x" * 100
        objs[3].concat([1] * 100)
        objs[0].instance_variable_set(:@a, 1)
        objs[0].singleton_class
        objs[3].freeze
        GC.start
        [objs.map { |o| oid(o) } == ids, objs.map(&:__id__) == ids, ids.uniq.size,
         BasicObject.new.__id__ % 8, ids.last(4)]
        "##,
    );
}

/// A copy is another object, whichever way it is made.
#[test]
fn copies_have_their_own_ids() {
    run_test(
        r##"
        res = [Object.new, "str", "fstr".freeze, [1, 2], {a: 1}, Struct.new(:a).new(1), Class.new].map do |o|
          id = o.object_id
          [o.dup.object_id == id, o.clone.object_id == id, o.object_id == id]
        end
        mk = ->() { "literal" }
        a = mk.()
        a.object_id
        res << (mk.().object_id == a.object_id)
        res
        "##,
    );
}

/// `_id2ref` finds the live object an id was issued to, a BasicObject
/// too, and tells an id that was issued from one that was not.
#[test]
fn id2ref_of_issued_and_unissued_ids() {
    run_test_once(
        r##"
        def t
          yield
        rescue RangeError => e
          [e.class, e.message[/(is|bignum) .*/]]
        end
        o = Object.new
        b = BasicObject.new
        res = [ObjectSpace._id2ref(o.object_id).equal?(o), b.equal?(ObjectSpace._id2ref(b.__id__))]
        def dead(n) = Array.new(n) { Object.new.object_id }
        ids = dead(500)
        GC.start
        dead(500)
        kinds = ids.map { |i| (t { ObjectSpace._id2ref(i) }).then { |r| r.is_a?(Array) ? r[1] : :found } }
        res << kinds.include?("is a recycled object") << kinds.include?("is not an id value")
        last = Object.new.object_id
        [last + 8, last + 800, 2**62, 2**64 - 8, 2**70, -8, -2**63, -2**63 - 1, -2**64].each do |i|
          res << t { ObjectSpace._id2ref(i) }
        end
        res
        "##,
    );
}

/// Asking for an id that belongs to nobody gives no object one.
#[test]
fn id2ref_issues_no_ids() {
    run_test_once(
        r##"
        a = Object.new.object_id
        begin; ObjectSpace._id2ref(a + 8000); rescue RangeError; end
        Object.new.object_id - a
        "##,
    );
}

/// A finalizer is handed the id its object had, or one issued for it.
#[test]
fn finalizers_get_the_issued_id() {
    run_test_once(
        r##"
        $got = []
        def fin = proc { |id| $got << id }
        def make(ask)
          Array.new(100) do
            o = Object.new
            id = o.object_id if ask
            ObjectSpace.define_finalizer(o, fin)
            id
          end
        end
        def rounds = 5.times { Array.new(200) { Object.new }; GC.start; Array.new(10) { |i| i.to_s } }
        ids = make(true)
        rounds
        a = [($got - ids).size, $got.size > 90]
        $got.clear
        make(false)
        rounds
        a + [($got & ids).size, $got.uniq.size == $got.size, $got.size > 90]
        "##,
    );
}

/// The addresses that `inspect` shows are still addresses: they do not
/// follow the id, and the one of a Thread is that of `Kernel#to_s`' kind.
#[test]
fn thread_inspect_shows_an_address() {
    run_test_once(
        r##"
        t = Thread.new { }
        t.join
        a = t.to_s[/0x\h{16}/]
        t.object_id
        [a == t.inspect[/0x\h{16}/], a.hex > 1 << 20, a.hex == t.object_id << 1]
        "##,
    );
}

/// The table goes with the process: a fork keeps the ids and issues on.
#[test]
fn ids_after_a_fork() {
    run_test_once(
        r##"
        o = Object.new
        id = o.object_id
        r, w = IO.pipe
        pid = fork { r.close; w << [o.object_id == id, Object.new.object_id > id].inspect; w.close; exit!(0) }
        w.close
        Process.wait(pid)
        r.read
        "##,
    );
}
