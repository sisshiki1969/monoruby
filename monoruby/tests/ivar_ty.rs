extern crate monoruby;
use monoruby::tests::*;

// Per-(class, ivar) type tracking (`src/ivar_ty.rs`): every ivar write
// widens the type state of its slot, and JIT code types a load by a state
// that is still monomorphic. These pin the ways a state widens under a
// unit that already assumed it, against CRuby.

#[test]
fn ivar_ty_widened_by_every_writer() {
    run_test_once(
        r#"
        class C
          attr_accessor :b
          def initialize; @a = 1; @f = 1.5; @s = :x; @n = nil; @o = "s"; @b = true; end
          def run(x); @a = @a + x; @f = @f * 1.0; @s = :y; @o = x.to_s; @b = !@b; @n = x if x > 1000; @a; end
        end
        c = C.new
        s = 0
        100.times { |i| s += c.run(i); c.b = (i % 3 == 0) }
        c.instance_variable_set(:@a, 2.5)
        r1 = c.run(1)
        c.b = 1
        r2 = (c.run(2) rescue $!.class)
        [s, r1, r2, c.instance_variables]
        "#,
    );
}

#[test]
fn ivar_ty_widened_by_jit_store() {
    run_test_once(
        r#"
        class D
          def initialize; @x = 0; end
          def set(v); @x = v; end
          def get = @x + @x
        end
        d = D.new
        r = []
        200.times { |i| d.set(i); r << d.get }
        d.set("str")
        r << d.get
        d2 = D.new
        300.times { |i| d2.set(i.to_f) }
        r << d2.get
        d2.set(nil)
        r << (d2.get rescue $!.class)
        r.last(4)
        "#,
    );
}

#[test]
fn ivar_ty_unset_slot() {
    run_test_once(
        r#"
        class Q
          def initialize; @v = 1; end
          def lazy; @w ||= 10; @w + @v; end
          def bump(o); @v = o; end
        end
        q = Q.new
        s = 0
        300.times { s += q.lazy }
        q2 = Q.new
        300.times { s += q2.lazy }
        q.bump("a")
        e = (q.lazy rescue $!.class)
        [s, e]
        "#,
    );
}

#[test]
fn ivar_ty_widened_by_callee_inside_loop() {
    run_test_once(
        r#"
        class R
          def initialize; @n = 0; end
          def run(k)
            i = 0
            while i < 1000
              @n = @n + 1
              poke(k) if i == 500
              i += 1
            end
            @n
          end
          def poke(k); @n = @n.to_f if k; end
        end
        r = R.new
        20.times { r.run(false) }
        [r.run(true), R.new.run(true)]
        "#,
    );
}

#[test]
fn ivar_ty_heap_ivars() {
    run_test_once(
        r#"
        class H
          def initialize
            @p0 = 0; @p1 = 0; @p2 = 0; @p3 = 0; @p4 = 0; @p5 = 0
            @a = 1; @b = 2
          end
          def sum; i = 0; s = 0; while i < 300; s += @a + @b; i += 1; end; s; end
          def b=(v); @b = v; end
        end
        h = H.new
        r = [h.sum]
        h.b = 2r
        r << h.sum
        h2 = H.new
        r << h2.sum
        r
        "#,
    );
}

#[test]
fn ivar_ty_object_changes_class() {
    run_test_once(
        r#"
        class Pt; def v = 1; end
        class Holder
          def initialize(o); @o = o; end
          def get = @o.v
        end
        hs = (1..3).map { Holder.new(Pt.new) }
        t = 0
        300.times { hs.each { t += _1.get } }
        o = hs[1].instance_variable_get(:@o)
        def o.v = 100
        300.times { hs.each { t += _1.get } }
        class Holder2
          def initialize(o); @o = o; end
          def run
            s = 0
            i = 0
            while i < 2000
              s += @o.v
              def (@o).v = 7 if i == 1000
              i += 1
            end
            s
          end
        end
        [t, Holder2.new(Pt.new).run, Holder2.new(Pt.new).run]
        "#,
    );
}

/// A widening by another thread lands while the loop waits at its
/// safepoint poll, the one point in a call-free loop where other Ruby code
/// runs: the poll deopts the frame, so the load after the loop is not
/// typed by the stale state.
#[test]
fn ivar_ty_widened_by_another_thread() {
    run_test_once(
        r#"
        class W
          attr_writer :n
          def initialize; @n = 1; @k = 0; end
          def run
            s = 0
            while true
              s = @k + @n
              break if $done
            end
            @n + 1
          end
        end
        w = W.new
        $done = false
        t = Thread.new { sleep 0.05; w.n = 2.5; $done = true }
        r = w.run
        t.join
        r
        "#,
    );
}

/// A typed ivar lets the compile run past where the interpreter has ever
/// been: a division whose divisor the state cannot name and whose cache
/// is empty deopts to fill the cache (and recompiles) instead of being
/// left an out-of-line call for good.
#[test]
fn ivar_ty_unrun_division_fills_its_cache() {
    run_test_once(
        r#"
        class Tm
          def initialize; @cycles = 0; @tac = 0; @tima = 0; end
          attr_writer :tac
          def step(c)
            before = @cycles
            after = @cycles + c
            @cycles = after & 0xffff
            return if @tac[2] == 0
            divider = case @tac & 0b11
                      when 0b00 then 1024
                      when 0b01 then 16
                      when 0b10 then 64
                      when 0b11 then 256
                      end
            @tima += after / divider - before / divider
          end
          def tima = @tima
        end
        t = Tm.new
        i = 0
        while i < 3000
          t.step(4 + (i & 4))
          t.tac = 0b100 if i == 1000
          t.tac = 0b111 if i == 2000
          i += 1
        end
        t.tima
        "#,
    );
}

// A slot that has only ever held `nil` is loaded as the constant `nil`
// (`JitContext::ivar_nil_only`): the branch it guards is compiled away.
// These pin each way the first non-nil write can reach a unit that
// folded it.

#[test]
fn ivar_nil_only_widened_by_callee() {
    run_test_once(
        r#"
        class M
          def initialize; @mon = nil; @hits = 0; end
          def hook(i); @mon = ->(x) { x * 2 } if i == 250; end
          def step(i)
            hook(i)
            if @mon
              @hits += @mon.call(i)
            end
            @hits
          end
        end
        m = M.new
        r = 0
        400.times { |i| r = m.step(i) }
        r
        "#,
    );
}

#[test]
fn ivar_nil_only_widened_in_loop() {
    run_test_once(
        r#"
        class L
          def initialize; @stop = nil; end
          def stop! = @stop = :done
          def run
            i = 0
            while i < 1000
              return [i, @stop] if @stop
              stop! if i == 700
              i += 1
            end
            [i, @stop]
          end
        end
        l = L.new
        a = L.new.run
        b = L.new.run
        [a, b]
        "#,
    );
}

#[test]
fn ivar_nil_only_attr_reader() {
    run_test_once(
        r#"
        class N
          attr_reader :tag, :anchor
          def initialize(t); @tag = nil; @anchor = t; end
        end
        def f(n) = n.tag ? n.tag.to_s : "none"
        def g(a)
          r = []
          a.each { |n| r << f(n) }
          r
        end
        a = Array.new(10) { |i| N.new(i) }
        x = nil
        300.times { |i| x = g(a) }
        a[3].instance_variable_set(:@tag, :x)
        [x, g(a)]
        "#,
    );
}

#[test]
fn ivar_nil_only_widened_by_another_thread() {
    run_test_once(
        r#"
        class F
          attr_accessor :flag
          def initialize; @flag = nil; end
          def wait
            i = 0
            while i < 500_000_000
              break if @flag
              i += 1
            end
            [i < 500_000_000, @flag]
          end
        end
        f = F.new
        t = Thread.new { sleep 0.05; f.flag = true }
        r = f.wait
        t.join
        r
        "#,
    );
}

#[test]
fn ivar_const_widened_by_callee() {
    run_test_once(
        r#"
        class M
          def initialize; @mode = 3; @hits = 0; end
          def hook(i); @mode = 7 if i == 250; end
          def step(i)
            hook(i)
            @hits += @mode
            @hits
          end
        end
        m = M.new
        r = 0
        400.times { |i| r = m.step(i) }
        r
        "#,
    );
}

#[test]
fn ivar_const_widened_in_loop() {
    run_test_once(
        r#"
        class L
          def initialize; @limit = 1000; @neg = -4; end
          def shrink! = @limit = 10
          def run
            i = 0
            s = 0
            while i < @limit
              shrink! if i == 700
              s += @neg
              i += 1
            end
            [i, s, @limit]
          end
        end
        a = L.new.run
        b = L.new.run
        [a, b]
        "#,
    );
}

#[test]
fn ivar_const_bools_widened_by_another_thread() {
    run_test_once(
        r#"
        class F
          attr_accessor :stop
          def initialize; @stop = false; @on = true; end
          def wait
            i = 0
            while i < 500_000_000
              break if @stop
              i += 1 if @on
            end
            [i < 500_000_000, @stop, @on]
          end
        end
        f = F.new
        t = Thread.new { sleep 0.05; f.stop = true }
        r = f.wait
        t.join
        r
        "#,
    );
}

#[test]
fn ivar_const_unset_slot() {
    run_test_once(
        r#"
        class U
          attr_reader :on
          def initialize(set); @pad = 0; @on = true if set; end
          def on? = @on
        end
        def f(u) = [u.on?, u.on]
        a = Array.new(10) { U.new(true) }
        x = nil
        300.times { x = a.map { |u| f(u) } }
        [x[0], f(U.new(false)), f(U.new(true))]
        "#,
    );
}

#[test]
fn ivar_const_attr_reader() {
    run_test_once(
        r#"
        class Mx
          attr_reader :width
          def initialize(w = 75); @width = w; end
        end
        def area(m, h) = m.width * h
        def g(a)
          s = 0
          a.each_with_index { |m, i| s += area(m, i) }
          s
        end
        a = Array.new(10) { Mx.new }
        x = nil
        300.times { x = g(a) }
        a[3] = Mx.new(80)
        [x, g(a)]
        "#,
    );
}

#[test]
fn ivar_const_store_check() {
    run_test_once(
        r#"
        class S
          def initialize; @x = 1; end
          def set(v) = @x = v
          def x = @x
          def twice = @x * 2
        end
        s = S.new
        r = []
        300.times { s.set(1); r << s.twice }
        s.set(2)
        r << s.twice
        300.times { |i| s.set(i); r << s.twice }
        [r.sum, s.x]
        "#,
    );
}

#[test]
fn ivar_const_heap_slots() {
    run_test_once(
        r#"
        class H
          def initialize
            @a = 1; @b = 2; @c = 3; @d = 4; @e = 5; @f = 6; @g = 7; @h = 8
            @k = 9
          end
          def k! = @k = 10
          def sum(i)
            k! if i == 250
            @a + @k
          end
        end
        class A < Array
          def initialize; super(); @w = 5; end
          def w = @w
          def chg! = @w = 6
          def calc(i)
            chg! if i == 250
            @w * 2
          end
        end
        h = H.new
        a = A.new
        r = 0
        400.times { |i| r += h.sum(i) + a.calc(i) }
        [r, H.new.sum(0), A.new.w]
        "#,
    );
}

// #2520: frames suspended inside a unit that a recompile has replaced. The
// first frame to come back fails its guard and recompiles; the salvage
// that the next one triggers validates the *new* unit, and must not let
// the old one (which folded `@stop` to 0) run on for the rest.
#[test]
fn ivar_const_suspended_frames_of_a_replaced_specialized_body() {
    run_test_once(
        r#"
        class Pool
          def initialize
            @stop = 0
            @m = 0
          end
          attr_writer :stop
          def sync
            @m += 1
            yield
          end
          def work(results, i)
            while true
              sync do
                if @stop > 0
                  results << i
                  return
                end
                Fiber.yield
              end
            end
          end
        end
        pool = Pool.new
        results = []
        fibers = 5.times.map { |i| Fiber.new { pool.work(results, i) } }
        300.times { fibers.each(&:resume) }
        pool.stop = 1
        2.times { fibers.each { |f| f.resume if f.alive? } }
        results.sort
        "#,
    );
}

#[test]
fn ivar_nil_only_suspended_frames_of_a_replaced_specialized_body() {
    run_test_once(
        r#"
        class Pool
          def initialize
            @stop = nil
            @m = 0
          end
          attr_writer :stop
          def sync
            @m += 1
            yield
          end
          def work(results, i)
            while true
              sync do
                if @stop
                  results << i
                  return
                end
                Fiber.yield
              end
            end
          end
        end
        pool = Pool.new
        results = []
        fibers = 5.times.map { |i| Fiber.new { pool.work(results, i) } }
        300.times { fibers.each(&:resume) }
        pool.stop = true
        2.times { fibers.each { |f| f.resume if f.alive? } }
        results.sort
        "#,
    );
}

// The whole-method twin: a salvage after a guard miss resumes the frame in
// place, which is only sound in the unit that was validated.
#[test]
fn ivar_const_suspended_frames_of_a_replaced_method_unit() {
    run_test_once(
        r#"
        class Pool
          def initialize = @stop = 0
          attr_writer :stop
          def pause = Fiber.yield
          def chk(results, i)
            pause
            if @stop > 0
              results << i
            end
            nil
          end
        end
        pool = Pool.new
        results = []
        100.times { f = Fiber.new { pool.chk([], 0) }; f.resume; f.resume }
        fibers = 5.times.map { |i| Fiber.new { pool.chk(results, i) } }
        fibers.each(&:resume)
        pool.stop = 1
        fibers.each(&:resume)
        results.sort
        "#,
    );
}

// #2520 as puma's thread pool met it: workers parked in
// `ConditionVariable#wait` inside a loop that folded `@trim_requested`.
#[test]
fn ivar_const_threads_parked_in_a_replaced_unit() {
    run_test_once(
        r#"
        class Pool
          def initialize(n)
            @not_empty = ConditionVariable.new
            @not_full = ConditionVariable.new
            @mutex = Mutex.new
            @todo = []
            @trim_requested = 0
            @threads = []
            @mutex.synchronize do
              n.times { spawn_thread; @not_full.wait(@mutex) }
            end
          end

          def spawn_thread
            @threads << Thread.new do
              todo = @todo
              mutex = @mutex
              while true
                work = nil
                mutex.synchronize do
                  while todo.empty?
                    if @trim_requested > 0
                      @trim_requested -= 1
                      Thread.exit
                    end
                    @not_full.signal
                    @not_empty.wait(mutex)
                  end
                  work = todo.shift
                end
                work.call
              end
            end
          end

          def <<(w)
            @mutex.synchronize do
              @todo << w
              @not_empty.signal
            end
          end

          def shutdown
            threads = @mutex.synchronize do
              @trim_requested = @threads.size
              @not_empty.broadcast
              @threads.dup
            end
            threads.map { |t| t.join(10) ? :ok : :stuck }
          end
        end
        pool = Pool.new(3)
        sum = 0
        600.times do |i|
          pool << -> { sum += 1 }
          sleep 0.0001 if i % 3 == 0
        end
        sleep 0.2
        [pool.shutdown, sum]
        "#,
    );
}

// #2536: a store check does not tie its unit to the state it was compiled
// against. The state widens at the first instance that differs (a second
// `@id`, the first non-nil optional field), and from then on the check's
// out-of-line half accepts what the live state covers. A loop that builds
// objects of many classes, each first seen in the interpreter (a toy
// `Prism::Serialize::Loader#load_nodes`), must keep its fields right.
#[test]
fn ivar_store_check_widens_without_recompile() {
    let mut classes = String::new();
    let mut arms = String::new();
    for k in 0..24 {
        classes += &format!(
            "class N{k}; attr_reader :id, :flags, :child, :loc, :ok; \
             def initialize(id, flags, child, loc, ok); @id = id; @flags = flags; @child = child; @loc = loc; @ok = ok; end; end\n"
        );
        arms += &format!(
            "      when {k} then stack << N{k}.new(id, (id / 7) % 3, (stack.pop if id % 5 == 0 && !stack.empty?), (id * 3 if id % 4 == 0), id.odd?)\n"
        );
    }
    run_test_once(&format!(
        r#"
        {classes}
        def build(ops)
          stack = []
          id = 0
          while id < ops.size
            case ops[id]
{arms}            end
            id += 1
          end
          stack
        end
        r = []
        live = 1
        while live <= 24
          ops = Array.new(400) {{ |i| (i * 7 + live) % live }}
          s = build(ops)
          r << s.size << s.sum {{ |n| n.id + n.flags + (n.loc || 0) + (n.ok ? 1 : 0) + (n.child ? n.child.id : 0) }}
          live += 1
        end
        r
        "#
    ));
}

// A widened store check still widens the state further: once its unit has
// stopped calling out for Fixnums, a String written through it must still
// reach `observe`, or a typed load elsewhere would trust a stale Fixnum.
#[test]
fn ivar_store_check_widens_past_the_live_state() {
    run_test_once(
        r#"
        class W
          def initialize(x, o, b); @x = x; @o = o; @b = b; end
          def set(x, o, b); @x = x; @o = o; @b = b; end
          def twice = @x * 2
          def name = @o.class.name
          def flip = !@b
        end
        w = W.new(1, nil, true)
        r = []
        300.times { |i| w.set(1, nil, true); r << w.twice }
        300.times { |i| w.set(i, [i], i.even?); r << w.twice << w.name << w.flip }
        w.set("s", [0], false)
        r << w.twice << w.name << w.flip
        w.set(2, "str", nil)
        r << w.twice << w.name << w.flip
        w.set(2.5, :sym, 1)
        r << w.twice << w.name << w.flip
        r.last(12) + [r.size]
        "#,
    );
}

// One method folds many single-valued ivars, and each round widens one of
// them: every round poisons the current unit and recompiles. A poisoned
// unit leaves the other slots' dependency lists, so later rounds poison
// only the live unit; the answers stay right throughout.
#[test]
fn ivar_fold_widened_one_slot_per_round() {
    run_test_once(
        r#"
        class FoldMany
          N = 24
          N.times { |i| attr_reader :"x#{i}" }
          def initialize; N.times { |i| instance_variable_set(:"@x#{i}", 1) }; end
          class_eval("def sum = " + N.times.map { |i| "@x#{i}" }.join(" + "))
          def bump(k) = instance_variable_set(:"@x#{k}", k + 2)
        end
        o = FoldMany.new
        r = []
        FoldMany::N.times do |k|
          s = 0
          80.times { s += o.sum }
          r << s
          o.bump(k)
        end
        r << o.sum
        r
        "#,
    );
}

// A slot of `self` that a load has checked or a store has written is set
// for the rest of the frame (`Invariants::self_ivars_set`): later loads
// skip the unset check. Only `remove_instance_variable` can unset it
// again, which records `nil` into the slot's state and so poisons the
// units that skipped the check.
#[test]
fn ivar_set_proof_removed_by_callee() {
    run_test_once(
        r#"
        class C
          def initialize; @a = 1; @b = 2; end
          def zap = remove_instance_variable(:@a)
          def run(n)
            s = []
            i = 0
            while i < n
              s << @a
              zap if i == 450
              s << @a
              s << @b + @b
              i += 1
            end
            [s.compact.sum, s.count(nil)]
          end
        end
        [C.new.run(1000), C.new.run(1000)]
        "#,
    );
}

#[test]
fn ivar_set_proof_from_a_store() {
    run_test_once(
        r#"
        class S
          attr_reader :n
          def initialize; @n = 0; @m = 0; end
          def drop! = remove_instance_variable(:@n)
          def run(i)
            @n = i
            @m = i * 2
            drop! if i == 350
            [@n, n, @m + @m]
          end
        end
        s = S.new
        r = []
        400.times { |i| r << s.run(i) }
        [r[349], r[350], r[399], r.size]
        "#,
    );
}

#[test]
fn ivar_set_proof_attr_reader_on_self() {
    run_test_once(
        r#"
        class W
          attr_reader :w, :h
          def initialize(w); @w = w; @h = 3; end
          def drop! = remove_instance_variable(:@w)
          def area(i)
            a = w * h
            drop! if i == 300
            [a, w, h * h]
          end
        end
        r = []
        400.times { |i| r << W.new(i).area(i) }
        [r[299], r[300], r[399]]
        "#,
    );
}

// A check on one side of a branch proves nothing after the join.
#[test]
fn ivar_set_proof_not_joined_from_one_branch() {
    run_test_once(
        r#"
        class B
          def initialize(set); @pad = 0; @a = 7 if set; end
          def f(c)
            x = c ? @a : 0
            [x, @a]
          end
        end
        set = B.new(true)
        r = nil
        400.times { |i| r = set.f(i.odd?) }
        [r, B.new(false).f(false), B.new(true).f(false)]
        "#,
    );
}

#[test]
fn ivar_set_proof_removed_by_another_thread() {
    run_test_once(
        r#"
        class R
          def initialize; @x = 1; @go = true; end
          def stop! = remove_instance_variable(:@x)
          def spin
            i = 0
            s = 0
            while i < 500_000_000
              break unless @x
              s += @x + @x
              i += 1
            end
            [i < 500_000_000, s == 2 * i, @x]
          end
        end
        r = R.new
        t = Thread.new { sleep 0.05; r.stop! }
        v = r.spin
        t.join
        v
        "#,
    );
}

// The removal is on the hot path: the call is compiled, not a cold branch
// that deoptimizes anyway.
#[test]
fn ivar_set_proof_removed_on_a_hot_path() {
    run_test_once(
        r#"
        class T
          attr_reader :b
          def initialize; @a = 1; @b = 0; end
          def cut(i)
            remove_instance_variable(:@a) if i % 2 == 0
            remove_instance_variable(:@b) if i % 3 == 0
          end
          def run(i)
            x = @a
            u = b
            cut(i)
            y = @a
            v = b
            @a = 1
            @b = i
            [x, y, u, v]
          end
        end
        t = T.new
        r = []
        400.times { |i| r << t.run(i) }
        [r[396], r[397], r[398], r[399], r.count { |x| x[1].nil? }, r.count { |x| x[3].nil? }]
        "#,
    );
}

// What a frameless callee proved is about its own `self`.
#[test]
fn ivar_set_proof_not_taken_from_a_callee() {
    run_test_once(
        r#"
        class Q
          def initialize(s); @pad = 0; @a = 5 if s; end
          def get = @a
          def f(o)
            x = o.get
            [x, @a]
          end
        end
        full = Q.new(true)
        r = nil
        400.times { r = full.f(full) }
        [r, Q.new(false).f(full), full.f(Q.new(true))]
        "#,
    );
}

// A method called on `self` starts from what its caller proved set, and
// hands back what it proved.
#[test]
fn ivar_set_proof_into_a_self_call() {
    run_test_once(
        r#"
        class U
          def initialize; @a = 1; @pad = 0; end
          def get = @a
          def put(v) = (@b = v)
          def cut(i)
            remove_instance_variable(:@a) if i % 4 == 0
            remove_instance_variable(:@b) if i % 5 == 0
          end
          def run(i)
            x = @a
            put(i)
            cut(i)
            y = get
            z = @b
            @a = 1
            @b = 0
            [x, y, z]
          end
        end
        u = U.new
        r = []
        400.times { |i| r << u.run(i) }
        [r[396], r[397], r[399], r[400 - 5], r.count { |x| x[1].nil? }, r.count { |x| x[2].nil? }]
        "#,
    );
}

// ... but only on `self`: another receiver of the same class is another
// object.
#[test]
fn ivar_set_proof_not_given_to_another_receiver() {
    run_test_once(
        r#"
        class V
          def initialize(s); @pad = 0; @a = 5 if s; end
          def get = @a
          def f(o)
            x = @a
            [x, o.get]
          end
        end
        full = V.new(true)
        r = nil
        400.times { r = full.f(full) }
        [r, full.f(V.new(false)), V.new(true).f(V.new(false))]
        "#,
    );
}

// An inlined block's `self` is the frame that wrote it, not the method
// that yields to it.
#[test]
fn ivar_set_proof_into_a_block() {
    run_test_once(
        r#"
        class Y
          def initialize(s); @pad = 0; @a = 5 if s; end
          def each2
            x = @a
            [x, yield]
          end
          def f(o)
            o.each2 { @a }
          end
        end
        class Z
          def initialize; @pad = 0; @a = 5; end
          def g(i)
            x = @a
            r = [1, 2].map { |v| remove_instance_variable(:@a) if v == 2 && i % 3 == 0; @a }
            @a = 5
            [x, r]
          end
        end
        full = Y.new(true)
        z = Z.new
        r = []
        400.times { |i| r << full.f(full) << z.g(i) }
        [r[-1], r[-2], r[-4], Y.new(false).f(full), Y.new(true).f(Y.new(false))]
        "#,
    );
}

// A loop of a unit's root frame checks the slots its body checks once on
// each forward entry, and its head starts with them proven set. These
// cover an entry where a slot is not set yet (the body sets it before it
// reads it), a slot read on some iterations only, and a removal inside
// the loop.
#[test]
fn ivar_set_proof_hoisted_to_the_loop_entry() {
    run_test_once(
        r#"
        class L
          def initialize(set)
            @a = 1
            @b = 2 if set
          end
          def step(i)
            @b = i if i % 7 == 0
            i % 3 == 0 ? @a + @b : @a
          end
          def run(n)
            s = 0
            i = 0
            while i < n
              @b = 5 if i == 0
              s += @a + @b
              s += step(i)
              i += 1
            end
            s
          end
          def zap = remove_instance_variable(:@b)
          def run2(n)
            r = []
            i = 0
            while i < n
              r << (i.odd? ? @b : @a)
              zap if i == 700
              i += 1
            end
            [r.compact.sum, r.count(nil)]
          end
        end
        [
          L.new(false).run(1000), L.new(false).run(1000), L.new(true).run(1000),
          L.new(true).run2(1000), L.new(true).run2(1000),
        ]
        "#,
    );
}

#[test]
fn boolean_ivar_conditions() {
    // A condition read from an ivar that has only held `true` and `false`
    // is tested by a compare with `false`; once `nil` or another value is
    // written the type widens and the code must still branch right.
    run_test(
        r##"
        class B
          attr_accessor :f, :g
          def initialize
            @f = false
            @g = true
            @n = 0
          end
          def step
            if @f then @n += 1 else @n -= 1 end
            @n += 10 unless @g
            x = @f
            @n += 100 if x
            @n
          end
        end
        b = B.new
        r = []
        40.times { |i| b.f = i.odd?; b.g = i % 3 != 0; r << b.step }
        b.f = nil; r << b.step
        b.g = nil; r << b.step
        b.f = 1; r << b.step
        b.g = :x; r << b.step
        30.times { |i| b.f = [nil, true, false, 0][i % 4]; r << b.step }
        r
        "##,
    );
}

#[test]
fn widening_store_rechecks_the_version_before_typed_loads() {
    // A store whose type check widens the ivar's state re-checks the
    // unit's class version (the widening poisons the units that typed a
    // load of it) instead of dropping the guard, so a frameless callee
    // entered after the store reads the ivar without a version guard of
    // its own. The first non-Integer stored must still leave the unit
    // before the store, so the callee sees the new value with its type.
    run_test(
        r##"
        class W
          def initialize
            @a = 1
            @b = 2
          end
          def a1
            @a + @b
          end
          def run(v)
            x = @b
            @a = v
            a1 + x
          end
          def loop_run(v, n)
            s = 0
            i = 0
            while i < n
              @a = (i == n - 1) ? v : i
              s += a1
              i += 1
            end
            s
          end
        end
        w = W.new
        r = []
        50.times { |i| r << w.run(i) }
        r << w.run(1.5)
        r << w.run(2**70)
        r << w.run(3)
        w2 = W.new
        r << w2.loop_run(7, 400)
        r << w2.loop_run(0.25, 400)
        r << w2.loop_run(2**65, 400)
        r
        "##,
    );
}
