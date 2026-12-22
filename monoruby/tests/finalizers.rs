//! `ObjectSpace.define_finalizer` finalizers at process exit: their
//! order, which copies of an object inherit them, and what a finalizer
//! may do to the table while it runs (#2641, #2663). Spawns the real
//! binary, because the in-process harness never runs the exit sequence.
//! CRuby 4.0.9 prints exactly the expected string for each script.

use std::process::Command;

fn run(script: &str) -> String {
    let out = Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .env_remove("RUBYOPT")
        .env_remove("RUBYLIB")
        .args(["--disable=gems", "-e", script])
        .output()
        .expect("spawn monoruby");
    assert!(
        out.status.success(),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    String::from_utf8_lossy(&out.stdout).into_owned()
}

/// Object by object, in the order the objects were first given a
/// finalizer, and each object's finalizers in the order they were
/// defined; a copy is a later object with its original's finalizers.
#[test]
fn finalizers_run_in_definition_order() {
    let script = r##"
        a = Object.new; b = Object.new; c = Object.new
        ObjectSpace.define_finalizer(a, proc { print "a1 " })
        ObjectSpace.define_finalizer(b, proc { print "b1 " })
        ObjectSpace.define_finalizer(a, proc { print "a2 " })
        ObjectSpace.define_finalizer(c, proc { print "c1 " })
        ObjectSpace.define_finalizer(b, proc { print "b2 " })
        d = a.dup
        e = b.clone
        ObjectSpace.define_finalizer(d, proc { print "d1 " })
        $keep = [a, b, c, d, e]
    "##;
    assert_eq!(run(script), "a1 a2 b1 b2 c1 a1 a2 d1 b1 b2 ");
}

/// A finalizer changes the table while the exit walk is under way: what
/// it defines for an object whose turn is still to come runs in that
/// turn, an object it undefines does not run, and what it defines for a
/// new object, or for one defined again after an undefine, runs after
/// everything that was there. An exception stops only its own finalizer.
#[test]
fn finalizers_defined_and_undefined_during_the_exit_walk() {
    let script = r##"
        a = Object.new; b = Object.new; c = Object.new
        ObjectSpace.define_finalizer(a, proc {
          print "a "
          $n = Object.new
          ObjectSpace.define_finalizer($n, proc { print "n " })
          ObjectSpace.define_finalizer($c, proc { print "c2 " })
        })
        ObjectSpace.define_finalizer(b, proc { print "b " })
        ObjectSpace.define_finalizer(c, proc { print "c " })
        ObjectSpace.undefine_finalizer(b)
        ObjectSpace.define_finalizer(b, proc { print "b' " })
        $c = c
        $keep = [a, b, c]
    "##;
    assert_eq!(run(script), "a c c2 b' n ");

    let script = r##"
        $VERBOSE = nil
        a = Object.new; b = Object.new; c = Object.new
        ObjectSpace.define_finalizer(a, proc {
          print "a "
          ObjectSpace.undefine_finalizer($c)
          ObjectSpace.undefine_finalizer($b)
          ObjectSpace.define_finalizer($b, proc { print "b2 " })
        })
        ObjectSpace.define_finalizer(b, proc { print "b " })
        ObjectSpace.define_finalizer(c, proc { print "c " })
        d = Object.new
        ObjectSpace.define_finalizer(d, proc { print "d "; raise "boom" })
        ObjectSpace.define_finalizer(d, proc { print "d2 " })
        $b = b; $c = c; $keep = [a, d]
    "##;
    assert_eq!(run(script), "a d d2 b2 ");
}

/// `dup` / `clone` hand the receiver's finalizers to the copy
/// (`rb_gc_copy_finalizer`) whichever implementation makes it — `Kernel`'s,
/// `Array`'s (also when the JIT inlines it), `Hash`'s, a Module's — except
/// the `dup` of a bare String, which CRuby copies on a path of its own.
/// Each tag is followed by how many times its finalizer ran.
#[test]
fn copies_inherit_finalizers() {
    let script = r##"
        $log = []
        def t(tag, o) = (ObjectSpace.define_finalizer(o, proc { $log << tag }); o)
        class MyS < String; end
        class MyA < Array; end
        k = []
        k << (o = t(:obj, Object.new)) << o.dup << o.clone
        k << (s = t(:str, +"str")) << s.dup << s.clone
        k << (s = t(:substr, MyS.new("x"))) << s.dup
        s = t(:ivstr, +"x"); s.instance_variable_set(:@a, 1); k << s << s.dup
        k << (a = t(:ary, [1])) << a.dup << a.clone
        k << (a = t(:subary, MyA.new)) << a.dup << a.clone
        k << (h = t(:hash, {a: 1})) << h.dup << h.clone
        k << (c = t(:cls, Class.new)) << c.dup << c.clone
        k << (m = t(:mod, Module.new)) << m.dup << m.clone
        k << (st = t(:struct, Struct.new(:a).new(1))) << st.dup
        # Array#dup / #clone compiled by the JIT
        def da(a) = a.dup
        def ca(a) = a.clone
        w = [1, 2]
        200.times { da(w); ca(w) }
        x = t(:jitary, [1, 2]); k << x << da(x) << ca(x)
        # two finalizers, both inherited
        w = t(:two_a, Object.new); t(:two_b, w); k << w << w.dup
        # undefined before the copy: nothing to inherit
        u = t(:undef, Object.new); ObjectSpace.undefine_finalizer(u); k << u << u.dup
        # undefined on the copy only
        o = t(:undefcopy, Object.new); c = o.dup; ObjectSpace.undefine_finalizer(c); k << o << c << c.dup
        $keep = k
        at_exit do
          ObjectSpace.define_finalizer($last = Object.new, proc { puts $log.tally.sort.map { |t, n| "#{t}=#{n}" }.join(" ") })
        end
    "##;
    assert_eq!(
        run(script),
        "ary=3 cls=3 hash=3 ivstr=2 jitary=3 mod=3 obj=3 str=2 struct=2 subary=3 \
         substr=2 two_a=2 two_b=2 undefcopy=1\n"
    );
}

/// An entry taken out of the table for its turn is held by nothing else:
/// the finalizers still to run, and the object whose id they are given,
/// must survive a collection started by an earlier one.
#[test]
fn finalizers_survive_a_gc_during_the_exit_walk() {
    let script = r##"
        o = Object.new
        ObjectSpace.define_finalizer(o, proc { GC.start; 20000.times { "x" * 10 }; GC.start; print "1 " })
        ObjectSpace.define_finalizer(o, proc { print "2 " })
        ObjectSpace.define_finalizer(o, proc { print "3 " })
        p2 = Object.new
        ObjectSpace.define_finalizer(p2, proc { |id| print(id == $id ? "id-ok " : "id-bad ") })
        $id = p2.object_id
        $keep = [o, p2]
    "##;
    assert_eq!(run(script), "1 2 3 id-ok ");
}

/// Thousands of finalizers: defined, a third undefined again, every
/// object copied. (Each of these walked the whole table before #2641.)
#[test]
fn many_finalizers() {
    let script = r##"
        $n = 0
        f = proc { $n += 1 }
        keep = Array.new(3000) { |i| o = Object.new; ObjectSpace.define_finalizer(o, f); o }
        keep.each_slice(3) { |o, _, _| ObjectSpace.undefine_finalizer(o) }
        copies = keep.map(&:dup)
        $keep = [keep, copies]
        at_exit { ObjectSpace.define_finalizer($last = Object.new, proc { puts $n }) }
    "##;
    assert_eq!(run(script), "4000\n");
}
