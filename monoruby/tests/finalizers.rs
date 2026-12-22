//! `ObjectSpace.define_finalizer` finalizers. At process exit: their
//! order, which copies of an object inherit them, and what a finalizer
//! may do to the table while it runs (#2641, #2663). When their object
//! dies: that the collection which finds it dead runs them, at its
//! safepoint, and frees the object afterwards (#2665). Spawns the real
//! binary, because the in-process harness never runs the exit sequence.
//! CRuby 4.0.9 prints exactly the expected string for each script of the
//! first group, and for the second group up to the odd object its
//! conservative stack scan keeps (and `WeakMap#size`, which there still
//! counts the keys that have just died).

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

/// Helpers of the scripts below. A finalizer must not be a Proc literal
/// written where its object is in scope or is an argument of the same
/// call: it would capture the object (in CRuby too, for a local).
const DIES: &str = r##"
    $VERBOSE = nil
    $log = []
    def fin(tag) = proc { |id| $log << [tag, id] }
    def deep(n) = n == 0 ? nil : deep(n - 1)
    def collect = (deep(50); GC.start)
    def ran(tag) = $log.count { |t, _| t == tag }
"##;

/// An object nothing refers to is finalized by the collection that finds
/// it dead, with its own id; a reachable one, and one whose finalizer was
/// undefined, are not. What is left runs at exit.
#[test]
fn finalizers_run_when_the_object_dies() {
    let script = r##"
        def make(n) = n.times.map { o = Object.new; ObjectSpace.define_finalizer(o, fin(:dead)); o.object_id }
        def undefined(n) = n.times { o = Object.new; ObjectSpace.define_finalizer(o, fin(:undef)); ObjectSpace.undefine_finalizer(o) }
        ids = make(100)
        undefined(100)
        $keep = Array.new(100) { Object.new }
        $keep.each { |o| ObjectSpace.define_finalizer(o, fin(:live)) }
        collect
        got = $log.select { |t, _| t == :dead }.map(&:last)
        puts "dead=#{got.size} ids=#{got.sort == ids.sort} undef=#{ran(:undef)} live=#{ran(:live)}"
        at_exit { ObjectSpace.define_finalizer($last = Object.new, proc { puts "at exit: live=#{ran(:live)} dead=#{ran(:dead)}" }) }
    "##;
    assert_eq!(
        run(&format!("{DIES}{script}")),
        "dead=100 ids=true undef=0 live=0\nat exit: live=100 dead=100\n"
    );
}

/// The finalizers of one object run in the order they were defined, the
/// objects in the order they were first given one, and a copy that dies
/// runs the finalizers it inherited.
#[test]
fn dead_objects_finalizers_run_in_definition_order() {
    let script = r##"
        def three(i) = (o = Object.new; 3.times { |k| ObjectSpace.define_finalizer(o, fin([i, k])) }; nil)
        20.times { |i| three(i) }
        collect
        puts $log.map(&:first) == 20.times.flat_map { |i| 3.times.map { |k| [i, k] } }
        $log.clear
        def copies = 50.times { o = Object.new; ObjectSpace.define_finalizer(o, fin(:copy)); o.dup; o.clone }
        copies
        collect
        puts ran(:copy)
    "##;
    assert_eq!(run(&format!("{DIES}{script}")), "true\n150\n");
}

/// Whatever leaves a finalizer — an exception, `exit`, `throw`, `break`,
/// a kill of the thread it runs on — stops that finalizer only: the
/// others run, and the code the collection interrupted goes on, with its
/// `$!`.
#[test]
fn a_finalizer_that_raises_stops_only_itself() {
    let script = r##"
        def bad(kind)
          case kind
          when :raise then proc { raise "boom" }
          when :exit then proc { exit 3 }
          when :throw then proc { throw :x }
          when :break then proc { break }
          when :kill then proc { Thread.current.kill }
          end
        end
        def make(kind) = 5.times { ObjectSpace.define_finalizer(Object.new, bad(kind)); ObjectSpace.define_finalizer(Object.new, fin(kind)) }
        %i[raise exit throw break kill].each do |kind|
          make(kind)
          r = catch(:x) do
            begin
              raise "outer"
            rescue => e
              collect
              $!.equal?(e) ? :normal : :lost
            end
          end
          print "#{kind}=#{r}/#{ran(kind)} "
        end
        puts
    "##;
    assert_eq!(
        run(&format!("{DIES}{script}")),
        "raise=normal/5 exit=normal/5 throw=normal/5 break=normal/5 kill=normal/5 \n"
    );
}

/// A weak reference to the object is broken before its finalizer runs,
/// and no new object gets the id the finalizer is handed while it runs
/// (Tempfile's finalizer looks its file up by that id).
#[test]
fn weak_references_and_ids_while_a_finalizer_runs() {
    let script = r##"
        require 'weakref'
        $alive = []
        $wm = ObjectSpace::WeakMap.new
        def fin_w(w) = proc { $alive << w.weakref_alive? }
        def weak(n) = n.times.map { |i| o = Object.new; $wm[o] = i; w = WeakRef.new(o); ObjectSpace.define_finalizer(o, fin_w(w)); w }
        ws = weak(50)
        collect
        puts "alive after=#{ws.count(&:weakref_alive?)} seen alive=#{$alive.count(true)} of #{$alive.size} map=#{$wm.size}"

        $live = {}
        $clash = 0
        def fin_id = proc { |id|
          $clash += 1 unless $live.delete(id)
          100.times { x = Object.new; $clash += 1 if $live[x.object_id] }
        }
        def ids(n) = n.times { o = Object.new; $live[o.object_id] = true; ObjectSpace.define_finalizer(o, fin_id) }
        ids(200)
        collect
        puts "clashes=#{$clash} left=#{$live.size}"
    "##;
    assert_eq!(
        run(&format!("{DIES}{script}")),
        "alive after=0 seen alive=0 of 50 map=0\nclashes=0 left=0\n"
    );
}

/// A finalizer is ordinary Ruby code: it may allocate enough to start
/// collections of its own, and what those find dead runs after it, not
/// inside it; it may take a lock, sleep, and give other threads their
/// turn.
#[test]
fn finalizers_that_allocate_block_and_nest() {
    let script = r##"
        $depth = 0
        $max = 0
        $n = 0
        def fin_alloc = proc {
          $depth += 1
          $max = $depth if $depth > $max
          $n += 1
          Array.new(20_000) { |i| i.to_s }
          ObjectSpace.define_finalizer(Object.new, fin(:second))
          $depth -= 1
        }
        def make = 30.times { ObjectSpace.define_finalizer(Object.new, fin_alloc) }
        make
        collect
        collect
        puts "ran=#{$n} depth=#{$max} second=#{ran(:second)}"

        q = Queue.new
        m = Mutex.new
        def fin_block(q, m) = proc { sleep 0.001; m.synchronize { q << 1 } }
        def blocking(q, m) = 20.times { ObjectSpace.define_finalizer(Object.new, fin_block(q, m)) }
        blocking(q, m)
        collect
        puts "blocking=#{q.size}"

        def work = 5_000.times { |i| ObjectSpace.define_finalizer(Object.new, fin(:thread)) if i % 10 == 0; "x#{i}" * 3 }
        ths = 4.times.map { Thread.new { work } }
        f = Fiber.new { 2.times { work; Fiber.yield } }
        2.times { f.resume }
        ths.each(&:join)
        collect
        puts "threads=#{ran(:thread)}"
    "##;
    assert_eq!(
        run(&format!("{DIES}{script}")),
        "ran=30 depth=1 second=30\nblocking=20\nthreads=3000\n"
    );
}

/// The case of the issue: a `Tempfile` that is dropped without `close!`
/// has its file removed once it is collected, not at exit.
#[test]
fn dropped_tempfiles_are_unlinked() {
    let script = r##"
        require 'tempfile'
        require 'tmpdir'
        dir = Dir.mktmpdir
        def make(dir, n) = n.times { Tempfile.new("x", dir).close }
        make(dir, 200)
        deep(50)
        GC.start
        puts Dir.children(dir).size
        Dir.rmdir(dir)
    "##;
    assert_eq!(run(&format!("{DIES}{script}")), "0\n");
}

/// Short-lived objects with a finalizer do not make the heap grow: each
/// is kept through the collection that finds it dead, and a large batch
/// of them would otherwise leave a cell in every page (114 pages here
/// instead of about 25).
#[test]
fn finalized_garbage_does_not_pin_the_heap() {
    let script = r##"
        $n = 0
        PR = proc { $n += 1 }
        i = 0
        while i < 300_000
          ObjectSpace.define_finalizer(Object.new, PR)
          i += 1
        end
        puts GC.stat[:heap_allocated_pages] < 70
        GC.start
        puts $n > 250_000
    "##;
    assert_eq!(run(script), "true\ntrue\n");
}

/// Finalizers run at the safepoints of compiled code. Here they change
/// what a hot loop was compiled against — a method it calls, the ivar
/// table and an ivar's type of its receiver, `Integer#+` — while it
/// runs.
#[test]
fn finalizers_change_the_world_under_compiled_code() {
    let script = r##"
        class Foo
          def initialize; @a = 1; @b = 2; end
          def val = 1
          def sum(n)
            s = 0
            i = 0
            while i < n
              junk if i % 200 == 0
              s += val + @a + @b
              i += 1
            end
            s
          end
          def junk
            ObjectSpace.define_finalizer(Object.new, $fin)
            Array.new(500) { |k| k.to_s }
          end
        end
        $count = 0
        $foo = Foo.new
        $fin = proc {
          $count += 1
          case $count
          when 20 then Foo.class_eval { def val = 2 }
          when 40 then 20.times { |k| $foo.instance_variable_set(:"@x#{k}", k) }
          when 60 then $foo.instance_variable_set(:@a, 1.5)
          when 80 then Foo.class_eval { attr_accessor :b }; $foo.b = 100
          end
        }
        r = $foo.sum(400_000)
        puts "#{$count >= 80} #{r.class} #{$foo.val} #{$foo.instance_variable_get(:@a)} #{$foo.b} #{$foo.instance_variable_get(:@x19)}"
        puts $foo.sum(1000)

        def hot(n)
          s = 0
          i = 0
          while i < n
            $foo.junk if i % 200 == 0
            s = s + 1
            i += 1
          end
          s
        end
        $count2 = 0
        $fin = proc {
          $count2 += 1
          if $count2 == 30
            Integer.class_eval { alias_method :orig_plus, :+; def +(o) = orig_plus(o) }
            $redefined = true
          end
        }
        puts hot(300_000)
        puts $redefined.inspect
    "##;
    assert_eq!(
        run(script),
        "true Float 2 1.5 100 19\n103500.0\n300000\ntrue\n"
    );
}
