//! The yielder of an `Enumerator.new { |y| ... }` body keeps working after
//! the `each` that made it has returned (#2937): `<<` and `yield` still
//! call the block that `each` was given.
//!
//! Exercise the ways out of a body and the ways its value travels.
extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r#"
    # What an escaped yielder answers.
    def use(y) = [(y << 2).equal?(y), y.yield(3), y.yield(4, 5)].map { |v| Enumerator::Yielder === v ? :y : v }
    # An Enumerator whose body lets its yielder go, and where to find it.
    LEAK = {
      outer: -> { esc = nil; e = Enumerator.new { |y| esc = y; y << 1 }; [e, -> { esc }] },
      gvar: -> { [Enumerator.new { |y| $k = y; y << 1; nil }, -> { $k }] },
      ary: -> { a = []; [Enumerator.new { |y| a << y; y << 1; nil }, -> { a[0] }] },
      arylit: -> { a = nil; [Enumerator.new { |y| a = [y]; y << 1; nil }, -> { a[0] }] },
      hash: -> { a = {}; [Enumerator.new { |y| a[:k] = y; y << 1; nil }, -> { a[:k] }] },
      hashlit: -> { a = nil; [Enumerator.new { |y| a = {k: y}; y << 1; nil }, -> { a[:k] }] },
      arg: -> { a = nil; f = ->(z) { a = z }; [Enumerator.new { |y| f.(y); y << 1; nil }, -> { a }] },
      nested: -> { a = nil; [Enumerator.new { |y| [1].each { |x| a = y; y << x }; nil }, -> { a }] },
      nested2: -> { a = nil; [Enumerator.new { |y| [1].each { |x| [2].each { |z| a = y }; y << x }; nil }, -> { a }] },
      lam: -> { a = nil; [Enumerator.new { |y| a = -> { y }; y << 1; nil }, -> { a.call }] },
      prc: -> { a = nil; [Enumerator.new { |y| a = proc { y }; y << 1; nil }, -> { a.call }] },
      bind: -> { a = nil; [Enumerator.new { |y| a = binding; y << 1; nil }, -> { a.local_variable_get(:y) }] },
      mapv: -> { a = nil; [Enumerator.new { |y| a = [1].map { |x| y << x }; nil }, -> { a[0] }] },
      chainres: -> { a = nil; [Enumerator.new { |y| a = (y << 1 << 2); nil }, -> { a }] },
      copy: -> { a = nil; [Enumerator.new { |y| z = y; z << 1; a = z; nil }, -> { a }] },
      cond: -> { a = nil; [Enumerator.new { |y| a = (y ? y : 1); y << 1; nil }, -> { a }] },
      tap: -> { a = nil; [Enumerator.new { |y| a = y.tap { |q| q << 1 }; nil }, -> { a }] },
      splat: -> { a = nil; [Enumerator.new { |*y| a = y; y[0] << 1; nil }, -> { a[0] }] },
      opt: -> { a = nil; [Enumerator.new { |y = 1| a = y; y << 1; nil }, -> { a }] },
      it_: -> { a = nil; [Enumerator.new { a = it; it << 1; nil }, -> { a }] },
      num: -> { a = nil; [Enumerator.new { a = _1; _1 << 1; nil }, -> { a }] },
      destr: -> { a = nil; [Enumerator.new { |(y, z)| a = y; y << 1; nil }, -> { a }] },
      ens: -> { a = nil; [Enumerator.new { |y| begin; y << 1; ensure; a = y; end; nil }, -> { a }] },
      resc: -> { a = nil; [Enumerator.new { |y| begin; y << 1; raise "x"; rescue; a = y; end; nil }, -> { a }] },
      retry_: -> { a = nil; n = 0; [Enumerator.new { |y| begin; y << 1; n += 1; raise "x" if n == 1; a = q; rescue; q = y; retry if n < 2; end; a ||= q; nil }, -> { a }] },
      ivar: -> { o = Object.new; [o.instance_eval { Enumerator.new { |y| @y = y; y << 1; nil } }, -> { o.instance_variable_get(:@y) }] },
      loopv: -> { a = nil; [Enumerator.new { |y| w = nil; 3.times { |i| a = w; w = y }; y << 1; nil }, -> { a }] },
      whl: -> { a = nil; [Enumerator.new { |y| w = nil; i = 0; while i < 3; a = w; w = y; i += 1; end; y << 1; nil }, -> { a }] },
      send_: -> { a = nil; [Enumerator.new { |y| a = y.__send__(:<<, 1); nil }, -> { a }] },
      send2: -> { a = nil; [Enumerator.new { |y| a = y.send(:<<, 1); nil }, -> { a }] },
      dotpush: -> { a = nil; [Enumerator.new { |y| a = y.<<(1); nil }, -> { a }] },
      toproc: -> { a = nil; [Enumerator.new { |y| a = y.to_proc; y << 1; nil }, -> { a.receiver rescue a.binding.receiver }] },
      meth: -> { a = nil; [Enumerator.new { |y| a = y.method(:yield); y << 1; nil }, -> { a.receiver }] },
      brk: -> { a = nil; [Enumerator.new { |y| a = [1].each { |x| break y << x }; nil }, -> { a }] },
      injct: -> { a = nil; [Enumerator.new { |y| a = [1, 2].inject(y) { |s, x| s << x }; nil }, -> { a }] },
      casev: -> { a = nil; [Enumerator.new { |y| y << 1; case 1; when 1 then a = y; end; nil }, -> { a }] },
      multi: -> { a = nil; [Enumerator.new { |y| y << 1; a, b = y, 2; nil }, -> { a }] },
      str: -> { a = nil; [Enumerator.new { |y| y << 1; a = [*y]; nil }, -> { a[0] }] },
      symproc: -> { a = nil; m = Object.new; m.define_singleton_method(:g) { |y| a = y; y << 1; nil }; [Enumerator.new(&m.method(:g)), -> { a }] },
      hashdef: -> { a = Hash.new { |hh, k| hh[k] = $hy }; [Enumerator.new { |y| $hy = y; y << 1; nil }, -> { a[1] }] },
      redo_: -> { a = nil; n = 0; w = nil; [Enumerator.new { |y| q = nil; [1].each { |x| a = q; q = y; n += 1; redo if n < 2 }; y << 1; nil }, -> { a }] },
    }
    # Ways to run it.
    RUN = [
      -> (e, g, l) { e.each { |*x| l << x; :r } },
      -> (e, g, l) { e.map { |*x| l << x; :r } },
      -> (e, g, l) { e.to_a.each { |x| l << x } },
      -> (e, g, l) { e.each { |x| l << x; break 9 if l.size == 1; :r } },
      -> (e, g, l) { e.each { |x| l << x; raise "a" if l.size == 1; :r } rescue 7 },
      -> (e, g, l) { e.with_index { |x, i| l << [x, i]; :r } },
      -> (e, g, l) { z = 100; e.each { |*x| l << [x, z += 1]; :r } },
    ]
    V = Enumerator.new { |y| y << 1 << 2 }
    VN = Enumerator.new { |y| [1, 2].each { |x| y << x }; y << 3 }
    VC = Enumerator.new { |y| $c ? y : (y << 1; 0) }
    def ret_each(e, log) = e.each { |x| log << x; :q }
    def ret_blk(e, &b) = e.each(&b)
    def rr; e = nil; Enumerator.new { |y| e = y; y << 1 }.each { |x| return 5 if x == 2; x }; e; end
    VALUES = [
      # val1
      -> { l = []; r = V.each { |x| l << x; :z }; [use(r), l] },
      # val2
      -> { l = []; r = ret_each(V, l); [use(r), l] },
      # val3
      -> { l = []; r = ret_blk(V) { |x| l << x; :w }; [use(r), l] },
      # val4
      -> { l = []; [use(VN.each { |x| l << x }), l] },
      # val5
      -> { l = []; [use(V.with_index { |x, i| l << [x, i] }), l] },
      # val6
      -> { l = []; [use(V.with_object(5) { |x, i| l << [x, i] }).class, l] },
      # val7
      -> { l = []; pr = proc { |x| l << x; 8 }; [use(V.each(&pr)), l] },
      # val8
      -> { l = []; r = V.send(:each) { |x| l << x; :z }; [use(r), l] },
      # val9
      -> { l = []; r = V.public_send(:each) { |x| l << x; :z }; [use(r), l] },
      # val10
      -> { l = []; r = V.method(:each).call { |x| l << x; :z }; [use(r), l] },
      # val11
      -> { l = []; r = [V].map { |e| e.each { |x| l << x; :z } }[0]; [use(r), l] },
      # val12
      -> { l = []; $c = true; r = VC.each { |x| l << x; :z }; [use(r), l] },
      # val13
      -> { l = []; r = nil; 50.times { r = V.each { |x| l << x; :z } }; [use(r), l.size] },
      # val14
      -> { l = []; def V.go(l) = (each { |x| l << x; :z }); [use(V.go(l)), l] },
      # val15
      -> { l = []; r = Enumerator.new { |y| V.each { |v| y << v } }.each { |x| l << x; 1 }; [use(r), l] },
      # val16
      -> { l = []; [use((V.each { |x| l << x; :z }; V).each { |x| l << -x }), l] },
      # nested_out
      -> { l = []; o = nil; Enumerator.new { |y| o = V.each { |v| y << v } ; nil }.each { |x| l << x; 1 }; [use(o), l] },
      # subcls
      -> { c = Class.new(Enumerator); l = []; [use(c.new { |y| y << 1 }.each { |x| l << x; :s }), l] },
      # gen
      -> { l = []; g = Enumerator::Generator.new { |y| y << 1 }; [use(g.each { |x| l << x; :s }), l] },
      # gen_noblk
      -> { e = nil; g = Enumerator::Generator.new { |y| e = y; 1 }; g.each; e << 1 },
      # gen_noblk2
      -> { g = Enumerator::Generator.new { |y| y }; g.each << 1 },
      # break_after
      -> { e = nil; Enumerator.new { |y| e = y; y << 1 }.each { |x| break 5 if x == 2; x }; e << 2 },
      # return_after
      -> { def rr; e = nil; Enumerator.new { |y| e = y; y << 1 }.each { |x| return 5 if x == 2; x }; e; end; rr << 2 },
      # fiber
      -> { l = []; Enumerator.new { |y| Fiber.new { y << 1 }.resume; Thread.new { y << 2 }.join; nil }.each { |x| l << x }; l },
      # lazy_new
      -> { l = []; e = nil; Enumerator::Lazy.new([1, 2]) { |y, x| e = y; y << x }.each { |x| l << x; 3 }; [use(e), l] },
      # lazy
      -> { l = []; e = nil; Enumerator.new { |y| e = y; y << 1 }.lazy.map { |x| x * 2 }.each { |x| l << x; 3 }; [use(e), l] },
      # eager
      -> { l = []; e = nil; Enumerator.new { |y| e = y; y << 1 }.lazy.eager.each { |x| l << x; 3 }; [use(e), l] },
      # size
      -> { l = []; r = Enumerator.new(3) { |y| y << 1 }.each { |x| l << x }; [r.class, use(r), l] },
      # dupfreeze
      -> { l = []; e = nil; Enumerator.new { |y| e = y.freeze; y << 1 }.each { |x| l << x; 3 }; [use(e), l] },
      # ivs
      -> { r = V.each { }; r.instance_variables },
      # nest3
      -> { l = []; o = nil; a = Enumerator.new { |y| V.each { |v| y << v } }; Enumerator.new { |y| o = a.each { |v| y << v } ; nil }.each { |x| l << x; 1 }; [use(o), l] },
      # nest4
      -> { l = []; a = Enumerator.new { |y| V.each { |v| y << v } }; r = a.each { |x| l << x; 1 }; a.each { |x| l << -x; 1 }; [use(r), l] },
      # nest5
      -> { l = []; a = Enumerator.new { |y| V.each { |v| y << v } }; r = nil; 40.times { r = ret_each(a, l) }; [use(r), l.size] },
      # nest_leaky
      -> { l = []; e = nil; k = Enumerator.new { |y| e = y; y << 1; 0 }; a = Enumerator.new { |y| k.with_index { |v, i| y << [v, i] } }; a.map { |x| l << x }; [use(e), l] },
      # nest_first
      -> { l = []; e = nil; k = Enumerator.new { |y| e = y; y << 1; y << 2; 0 }; a = Enumerator.new { |y| k.each { |v| y << v } }; r = a.first; [r, (use(e) rescue $!.class)] },
      # nest_brk
      -> { l = []; e = nil; k = Enumerator.new { |y| e = y; y << 1; y << 2; 0 }; a = Enumerator.new { |y| k.each { |v| y << v } }; r = a.each { |x| l << x; break 3 if l.size == 1 }; [r, use(e), l] },
      # cond_val
      -> { l = []; r = (V.each { |x| l << x; :z } || 1); [use(r), l] },
      # ret_if
      -> { l = []; q = ->(f) { if f then V.each { |x| l << x; :z } else 1 end }; [use(q.(true)), l] },
      # ret_ens
      -> { l = []; q = ->(f) { begin; V.each { |x| l << x; :z }; ensure; f; end }; [use(q.(true)), l] },
      # block_val
      -> { l = []; q = [1].map { V.each { |x| l << x; :z } }; [use(q[0]), l] },
      # mm
      -> { l = []; o = Object.new; def o.method_missing(n, l) = V.each { |x| l << x; :z }; [use(o.foo(l)), l] },
      # dm
      -> { l = []; o = Object.new; o.define_singleton_method(:foo) { V.each { |x| l << x; :z } }; [use(o.foo), l] },
      # attr
      -> { l = []; o = Object.new; o.instance_variable_set(:@a, V.each { |x| l << x; :z }); [use(o.instance_variable_get(:@a)), l] },
      # eval
      -> { l = []; [use(eval("V.each { |x| l << x; :z }")), l] },
    ]
    def t = (yield rescue [$!.class, $!.message])
    def flat(v) = v.is_a?(Array) ? v.map { |x| flat(x) } : (Enumerator::Yielder === v ? :y : v)
"#;

#[test]
fn a_yielder_that_left_its_body() {
    run_test_with_prelude_rounds(
        r#"
        LEAK.map do |name, make|
          [name, RUN.map { |run| t { l = []; e, get = make.(); run.(e, get, l); [use(get.()), l] } }]
        end
        "#,
        PRELUDE,
        5,
    );
}

#[test]
fn a_yielder_that_is_the_value_of_each() {
    run_test_with_prelude_rounds("VALUES.map { |f| flat(t(&f)) }", PRELUDE, 5);
}

#[test]
fn a_yielder_of_external_iteration() {
    run_test(
        r#"
        e = nil
        en = Enumerator.new { |y| e = y; y << 1; y << 2 }
        r = [en.next, (e << 1 rescue $!.class)]
        r << en.next << (en.next rescue $!.class) << (e << 1 rescue $!.class)
        r
        "#,
    );
}

// A program's own `<<` may do anything with the yielder, also for a body
// that was looked at before.
#[test]
fn a_redefined_push_lets_the_yielder_go() {
    run_test_once(
        r##"
        l = []
        e = nil
        en = Enumerator.new { |y| y << 1; nil }
        en.each { }
        Enumerator::Yielder.class_eval do
          alias_method :old, :<<
          define_method(:<<) { |x| e = self; old(x) }
        end
        en.each { |x| l << x; :u }
        e.yield(5)
        Enumerator::Yielder.class_eval { alias_method :<<, :old }
        en.each { |x| l << -x }
        l << e.yield(6)
        "##,
    );
}

// The block an escaped yielder keeps holds on to the frame it was written in.
#[test]
fn an_escaped_yielder_keeps_its_block_alive() {
    run_test(
        r##"
        def mk
          l = []
          s = "x" * 40
          [Enumerator.new { |y| y << 1 }.each { |x| l << "#{s}#{x}"; l }, l]
        end
        y, l = mk
        GC.start
        junk = Array.new(200) { |i| "junk#{i}" * 5 }
        GC.start
        y << 2 << 3
        [l, junk.size]
        "##,
    );
}

#[test]
fn iterator_dispatch_keeps_escaped_yielders_alive() {
    run_test_once_live(include_str!("fixtures/yielder_dispatch.rb"));
}

#[test]
fn an_alias_can_capture_the_yielder_after_warmup() {
    run_test_once_live(
        r#"
        class Source
          def export(text) = nil
          def generator
            Enumerator.new { |y| export('$captured = y'); nil }
          end
        end
        g = Source.new.generator
        300.times { g.each {} }
        class Source
          alias export eval
        end
        log = []
        g.each { |x| log << x; :ok }
        GC.start
        [$captured.yield(42), log]
        "#,
    );
}

#[test]
fn an_unreferenced_yielder_is_visible_through_proc_binding() {
    run_test_once_live(
        r#"
        log = []
        g = Enumerator.new { |y| $closure = proc { nil }; nil }
        g.each { |x| log << x; :ok }
        GC.start
        y = $closure.binding.local_variable_get(:y)
        [y.yield(7), log]
        "#,
    );
}

#[test]
fn a_yielder_uses_its_current_block_during_iteration() {
    run_test_once_live(
        r#"
        log = []
        g = Enumerator.new do |y|
          y << 1
          y.send(:initialize) { |x| log << [:second, x] }
          y << 2
          y
        end
        saved = g.each { |x| log << [:first, x] }
        saved << 3
        log
        "#,
    );
}

#[test]
fn a_symbol_consumer_receives_keywords_before_and_after_each() {
    run_test_once_live(
        r#"
        class Sink
          def consume(k:) = [:ok, k]
        end
        sink = Sink.new
        log = []
        g = Enumerator.new do |y|
          $saved = y
          log << y.yield(sink, k: 2)
        end
        g.each(&:consume)
        log << $saved.yield(sink, k: 3)
        log
        "#,
    );
}
