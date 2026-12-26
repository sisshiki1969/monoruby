extern crate monoruby;
use monoruby::tests::*;

// Ractor is emulated on threads (builtins/ractor.rb): its API behaves as
// in CRuby, blocks cut off from the variables around them included, but
// without parallelism, and objects sent are passed by reference.

#[test]
fn ractor_new_value_and_make_shareable() {
    run_test_once(
        r#"
        seq = Ractor.make_shareable("GGTATT" * 100)
        rs = [1, 2, 3].map { |n| Ractor.new(seq, n) { |s, len| s.scan(/G{#{len}}/).size } }
        vals = rs.map(&:value)
        h = Ractor.make_shareable({ a: [1, "x"], b: { c: +"y" } })
        deep = h.frozen? && h[:a].frozen? && h[:a][1].frozen? && h[:b][:c].frozen?
        orig = { k: +"v" }
        copy = Ractor.make_shareable(orig, copy: true)
        [vals, seq.frozen?, deep, copy.frozen?, copy[:k].frozen?, orig.frozen?,
         Ractor.shareable?(h), Ractor.shareable?(+"m"), Ractor.shareable?(:s),
         Ractor.main?, Ractor.current.equal?(Ractor.main)]
        "#,
    );
}

#[test]
fn ractor_send_receive_and_remote_error() {
    run_test_once(
        r#"
        r = Ractor.new { Ractor.receive * 2 }
        r.send(21)
        r2 = Ractor.new { raise "boom" }
        err = begin
          r2.value
        rescue Ractor::RemoteError => e
          [e.class, e.cause.class, e.cause.message, e.ractor.equal?(r2)]
        end
        r3 = Ractor.new(name: "worker") { :done }
        [r.value, err, r3.name, r3.join.equal?(r3), r3.value]
        "#,
    );
}

#[test]
fn ractor_local_storage() {
    run_test_once(
        r#"
        res = []
        Ractor.current[:x] = 1
        res << Ractor[:x] << (Ractor[:y] = 2) << Ractor.current[:y]
        res << Ractor.store_if_absent(:x) { 9 } << Ractor.store_if_absent(:z) { 3 } << Ractor.current[:z]
        res << Ractor["x"] << (Ractor["s"] = 5) << Ractor[:s] << Ractor["never_set_key"]
        to_str = Object.new
        def to_str.to_str = "x"
        res << Ractor[to_str]
        res << (begin; Ractor[1]; rescue TypeError => e; e.message; end)
        res << (begin; Ractor[1] = 1; rescue TypeError => e; e.message; end)
        res << (begin; Ractor.store_if_absent(1) { 1 }; rescue TypeError => e; e.message; end)
        res << Ractor.store_if_absent(:b) { |*a| a }
        res << (begin; Ractor.store_if_absent(:nb); rescue LocalJumpError => e; e.message; end)
        Ractor[:n] = nil
        res << Ractor.store_if_absent(:n) { :filled }
        res << (begin; Ractor.store_if_absent(:e) { raise "boom" }; rescue => e; e.message; end)
        res << Ractor.store_if_absent(:e) { :ok }
        res << (begin
          Ractor.store_if_absent(:rec1) { Ractor.store_if_absent(:rec2) { 1 } }
        rescue ThreadError => e
          e.message
        end)
        calls = 0
        vs = 5.times.map { |i| Thread.new(i) { |j| Ractor.store_if_absent(:t) { calls += 1; sleep 0.01; j } } }.map(&:value)
        res << vs.uniq.size << calls << Thread.new { Ractor[:x] }.value
        sum = 0
        1000.times { sum += Ractor.store_if_absent(:hot) { 7 } + Ractor.store_if_absent("hot") { 0 } }
        res << sum
        res
        "#,
    );
}

#[test]
fn ractor_local_storage_is_per_ractor() {
    run_test_once(
        r#"
        Ractor[:k] = 1
        r = Ractor.new { [Ractor[:k], (Ractor[:k] = 2), Ractor[:k], Ractor.store_if_absent(:q) { 3 }] }
        res = [r.value, Ractor[:k], Ractor[:q]]
        res << (begin; r[:k]; rescue RuntimeError => e; e.message; end)
        res << (begin; r[:k] = 1; rescue RuntimeError => e; e.message; end)
        res
        "#,
    );
}

/// A thread belongs to the ractor of the thread that created it (#2524):
/// it sees that ractor as `Ractor.current`, and its ractor-local storage.
#[test]
fn ractor_current_in_threads_of_a_ractor() {
    run_test_once(
        r#"
        r = Ractor.new do
          Ractor.current[:a] = 1
          [Thread.new { Ractor.current }.value.equal?(Ractor.current),
           Thread.new { Ractor.current[:a] }.value,
           Thread.new { Thread.new { Ractor.current }.value }.value.equal?(Ractor.current),
           Thread.new { Ractor.main? }.value,
           Thread.current.thread_variables]
        end
        [r.value, Thread.new { Ractor.current }.value.equal?(Ractor.main), Ractor.main?]
        "#,
    );
}

/// Run *body*, whose `t { .. }` collects a value or what was raised.
fn collect(body: &str) {
    run_test_once(&format!(
        r#"
        $res = []
        def t
          r = yield
          $res << r
        rescue Exception => e
          $res << [e.class, e.message.gsub(/0x\h+( [^ >]*:\d+)?/, "0x"), e.cause.class, e.cause&.message]
        end
        {body}
        $res
        "#,
    ));
}

#[test]
fn ractor_api_surface() {
    run_test_once(
        r##"
        port = Ractor::Port
        [Ractor.constants.sort - [:Selector],
         Ractor.instance_methods(false).sort,
         port.instance_methods(false).sort, port.private_instance_methods(false).sort,
         port.singleton_methods(false), port.superclass,
         [Ractor::Error, Ractor::IsolationError, Ractor::RemoteError, Ractor::MovedError,
          Ractor::ClosedError, Ractor::UnsafeError, Ractor::MovedObject].map(&:superclass),
         Ractor::MovedObject.instance_methods(false).sort,
         [:take, :close_incoming, :close_outgoing, :alive?].map { |m| Ractor.method_defined?(m) },
         [:yield, :receive_if].map { |m| Ractor.respond_to?(m) },
         (Ractor.yield(1) rescue [$!.class, $!.message]),
         (Ractor::MovedObject.new rescue [$!.class, $!.message]),
         Ractor.main.inspect]
        "##,
    );
}

#[test]
fn ractor_port() {
    collect(
        r##"
        P = Ractor::Port
        t { a = P.new; [a.send(1).equal?(a), (a << nil).equal?(a), a.receive, a.closed?,
                        a.close.equal?(a), a.closed?, a.receive] }
        t { a = P.new; a.close; a.close.closed? }
        t { a = P.new; a.close; a.receive }
        t { a = P.new; a.close; a.send(1) }
        t { P.new(1) }
        t { a = P.new; a.send(1, foo: 2) }
        t { a = P.new; [a.send([1], move: true).receive, a.frozen?, Ractor.shareable?(a)] }
        t { Ractor.new { [Ractor.current.default_port, P.new, P.new].map { |x| x.inspect.sub(/#\d+/, "#N") } }.value }
        t { a = P.new; Ractor.new(a) { |q| q.receive }.value }
        t { a = P.new; Ractor.new(a) { |q| q.close }.value }
        t { a = P.new; r = Ractor.new(a) { |q| 5.times { |i| q << i } }; r.join; Array.new(5) { a.receive } }
        "##,
    );
}

#[test]
fn ractor_ends() {
    collect(
        r##"
        t { r = Ractor.new { Ractor.receive }; r << 1; r.value; r.default_port.closed? }
        t { r = Ractor.new { Ractor.receive }; r << 1; r.value; r << 2 }
        t { r = Ractor.new { Ractor.receive }; r << 1; r.value; r.close }
        t { Ractor.new { x = close; [x.class, (Ractor.receive rescue [$!.class, $!.message])] }.value }
        t { a = Ractor::Port.new; r = Ractor.new { Ractor.receive }; x = [r.monitor(a)]; r << 1
            x << a.receive << r.monitor(a) << a.receive << r.unmonitor(a).equal?(r) }
        t { a = Ractor::Port.new; b = Ractor::Port.new; r = Ractor.new { Ractor.receive }
            r.monitor(a); r.monitor(b); r.unmonitor(a); r << 1; r.join; a.close
            [b.receive, (a.receive rescue $!.class)] }
        t { a = Ractor::Port.new; r = Ractor.new { raise "x" }; r.monitor(a); a.receive }
        t { r = Ractor.new { raise "x" }; r.join }
        t { r = Ractor.new { 1 }; r.join.equal?(r) }
        t { r = Ractor.new { raise "x" }; a = (r.value rescue $!); b = (r.value rescue $!)
            [a.equal?(b), a.cause.equal?(b.cause), a.ractor.equal?(r), a.instance_variables] }
        t { r = Ractor.new { 1 }; r.value; Ractor.new(r) { |q| q.value rescue [$!.class, $!.message] }.value }
        t { Ractor.new { Thread.exit; 1 }.value }
        t { Ractor.new { throw :a }.value }
        t { Ractor.new { next 3 }.value }
        t { Ractor.new { break 3 }.value }
        "##,
    );
}

#[test]
fn ractor_select() {
    collect(
        r##"
        P = Ractor::Port
        t { a = P.new; b = P.new; b << 3; x = Ractor.select(a, b); [x[0].equal?(b), x[1]] }
        t { r = Ractor.new { 5 }; x = Ractor.select(r); [x[0].equal?(r), x[1]] }
        t { Ractor.select }
        t { Ractor.select(1) }
        t { a = P.new; Ractor.select(a, a) }
        t { a = P.new; a.close; Ractor.select(a) }
        t { r = Ractor.new { raise "q" }; Ractor.select(r) }
        t { a = P.new; r = Ractor.new(a) { |q| q << 1; Ractor.receive }; x = Ractor.select(r, a); r << 1
            [x[0].equal?(a), x[1]] }
        t { rs = 4.times.map { |i| Ractor.new(i) { |x| x * 2 } }; vs = []
            until rs.empty?
              r, v = Ractor.select(*rs)
              rs.delete(r)
              vs << v
            end
            vs.sort }
        "##,
    );
}

#[test]
fn ractor_new_isolates_its_block() {
    collect(
        r##"
        y = 1; zz = 2; a1 = 3; pr = proc { y }
        t { r = Ractor.new { self }; r.value.equal?(r) }
        t { Ractor.new { y } }
        t { Ractor.new { zz; y; [1].each { a1 = 3 } } }
        t { Ractor.new { [a1, y, zz] } }
        t { Ractor.new { b = 1; [1].map { b } }.value }
        def m1; Ractor.new { yield }; end
        t { m1 {} }
        def m2(q); Ractor.new { yield q }; end
        t { m2(1) {} }
        def m3(&b); Ractor.new(&b); end
        t { m3 { y } }
        t { m3 { [self.class, 5] }.value }
        t { Ractor.new(&pr) }
        t { Ractor.new(1, &->(x) { x + 1 }).value }
        t { Ractor.new(1, 2, &->(x) { x + 1 }).value }
        t { Ractor.new("a", &:upcase).value }
        t { eval("k = 1; Ractor.new { k }") }
        t { eval("Ractor.new { y }") }
        t { Ractor.new { def ractor_def_y = 1; ractor_def_y }.value }
        t { Object.private_method_defined?(:ractor_def_y) }
        t { Ractor.new(3) { it }.value }
        t { Ractor.new(500) { |n| s = 0; n.times { |i| s += i }; s }.value }
        t { Ractor.new }
        t { Ractor.new(name: 1) {} }
        t { Ractor.new(name: "a".encode("UTF-16LE")) {} }
        o = Object.new
        def o.to_str = "nm"
        t { Ractor.new(name: o) {}.name }
        "##,
    );
}

#[test]
fn ractor_shareable_proc() {
    collect(
        r##"
        SP = Ractor.method(:shareable_proc)
        t { y1 = 1; Ractor.shareable_proc { y1 }.call }
        t { Ractor.shareable_proc { self }.call }
        t { Ractor.shareable_proc(self: :a) { self }.call }
        t { Ractor.shareable_proc(self: "a".dup) { self } }
        t { q2 = "s".dup; Ractor.shareable_proc { q2 } }
        t { q3 = 1; q3 = 2; Ractor.shareable_proc { q3 } }
        t { q4 = 1; Ractor.shareable_proc { q4 = 2 } }
        t { q5 = 1; Ractor.shareable_proc { q5 += 2 } }
        t { q6 = 1; pr = Ractor.shareable_proc { q6 }
            [pr.lambda?, pr.frozen?, Ractor.shareable?(pr), pr.call, pr.class] }
        t { q7 = 1; pr = Ractor.shareable_lambda { |x| q7 + x }
            [pr.lambda?, pr.frozen?, Ractor.shareable?(pr), pr.call(2), (pr.call rescue $!.message)] }
        t { Ractor.shareable_proc }
        t { Ractor.shareable_lambda }
        t { Ractor.shareable_proc(&:to_s).call(1) }
        t { pr = proc { 1 }; [Ractor.shareable_proc(&pr).equal?(pr), pr.frozen?, Ractor.shareable_lambda(&pr).lambda?] }
        t { pr = -> { 1 }; Ractor.shareable_proc(&pr).lambda? }
        t { pr = Ractor.shareable_proc { 1 }
            [pr.dup.frozen?, Ractor.shareable?(pr.dup), pr.clone.frozen?, Ractor.shareable?(pr.clone)] }
        t { [1].each { |v| $v = Ractor.shareable_proc { v }.call }; $v }
        def sp(v, w = 2, *r, k: 1, j: "x".size, &b)
          [Ractor.shareable_proc { v }.call, Ractor.shareable_proc { w }.call, Ractor.shareable_proc { k }.call,
           Ractor.shareable_proc { b }.call, (Ractor.shareable_proc { j } rescue $!.message),
           (Ractor.shareable_proc { r } rescue $!.message)]
        end
        t { sp(1) }
        t { u1, v1 = 1, 2; Ractor.shareable_proc { [u1, v1] }.call }
        t { u2 = nil; u2 ||= 1; Ractor.shareable_proc { u2 } }
        t { u3 ||= 1; Ractor.shareable_proc { u3 }.call }
        t { u4 = 1; [1].each { u4 = 2 }; Ractor.shareable_proc { u4 } }
        t { u5 = nil; Ractor.shareable_proc { u5 }.call; u5 = 2 }
        t { begin; ensure; u6 = 2; end; Ractor.shareable_proc { u6 } }
        t { for u7 in [1]; end; Ractor.shareable_proc { u7 }.call }
        t { /(?<nc>.)/ =~ "x"; Ractor.shareable_proc { nc } }
        t { u8 = 1; [2].map { |w8| Ractor.shareable_proc { [1].map { |x| u8 + w8 + x } }.call } }
        t { u9 = 1; z9 = "a".dup; [2].map { |w9| Ractor.shareable_proc { [u9, z9, w9] } } }
        t { Ractor.shareable_proc { 1 }.binding }
        t { Ractor.shareable_lambda { |a, b| a + b }.curry[1][2] }
        t { Ractor.shareable_lambda { |a| return a + 1; 9 }.call(1) }
        t { ua = 1; Class.new { define_method(:foo, &Ractor.shareable_proc { |x| [ua, x] }) }.new.foo(2) }
        t { ub = 1; 5.instance_exec(2, &Ractor.shareable_proc { |x| [ub, x, self] }) }
        class RactorSelf
          ZED = 5
          def initialize = @a = 1
          def m1 = Ractor.shareable_proc { [@a, ZED] }.call
          def m2 = (freeze; Ractor.shareable_proc(self: self) { @a }.call)
        end
        t { RactorSelf.new.m1 }
        t { RactorSelf.new.m2 }
        t { uc = 3; pr = Ractor.shareable_proc { |x| s = 0; 40.times { |i| s += uc * i }; s + x }
            100.times.map { |i| pr.call(i) }.sum }
        t { ud = "lit".freeze; ps = 200.times.map { |i| z = i; Ractor.shareable_proc { [ud, z] } }
            GC.start; ps.sum { |x| x.call[1] } }
        "##,
    );
}

#[test]
fn ractor_shareable_proc_edges() {
    collect(
        r##"
        class RactorProc < Proc; end
        t { a1 = 1; Ractor.shareable_proc(&RactorProc.new { a1 }).class }
        t { nil.instance_eval { Ractor.make_shareable(RactorProc.new { 1 }).class } }
        t { RactorProc.new { 1 }.inspect[0, 13] }
        t { Class.new(Proc).new { 1 }.to_s[0, 10] }
        t { Ractor.shareable_proc(&1.method(:+)) }
        # An evaluated source sees the locals and the block parameter of
        # the scopes around it.
        def rp1(&blk) = eval("Ractor.shareable_proc { blk }")
        t { rp1.call }
        def rp2(&blk) = eval("a = 1; Ractor.shareable_proc { a }")
        t { rp2 {}.call }
        t { a2 = 7; [0].map { eval("Ractor.shareable_proc { a2 }").call } }
        def rp3(&blk) = (b = blk; Ractor.shareable_proc { blk })
        t { rp3 {} }
        t { rp3.call }
        # One side of a condition that is a literal is not compiled.
        t { a3 = 1; a3 = 2 if false; Ractor.shareable_proc { a3 }.call }
        t { a4 = 1; a4 = 2 unless 1; Ractor.shareable_proc { a4 }.call }
        t { a5 = 1; a5 = 2 if true; Ractor.shareable_proc { a5 }.call }
        t { a6 = 1; Ractor.new { a6 if false; 3 }.value }
        t { a7 = 1; a7 = 2 while false; Ractor.shareable_proc { a7 }.call }
        t { a8 = 1; a8 &&= 2; Ractor.shareable_proc { a8 } }
        t { a9 = 1; Ractor.shareable_proc { a9 &&= 2 } }
        t { b1 = Object; Ractor.shareable_proc { class << b1; self; end }.call.equal?(Object.singleton_class) }
        # A block's variable declared after the inner block hides the
        # outer one from there on only.
        def rp4(f) = [5].map { r = Ractor.shareable_proc { f }.call; [6].map { |f| f } << r }
        t { rp4(1) }
        t { [5].map { r = Ractor.shareable_proc { b2 = 1; b2 }.call; b2 = 9; [r, b2] } }
        "##,
    );
}

#[test]
fn ractor_make_shareable_objects() {
    collect(
        r##"
        require "monitor"
        t { Ractor.make_shareable(proc { 1 }).call }
        t { nil.instance_eval { pr = proc { 1 }; Ractor.make_shareable(pr).equal?(pr) && Ractor.shareable?(pr) } }
        t { q1 = [1, "a".dup]; nil.instance_eval { Ractor.make_shareable(proc { q1 }) } }
        t { q2 = 1; nil.instance_eval { pr = proc { q2 }; Ractor.make_shareable([pr]); pr.frozen? } }
        t { Ractor.make_shareable(:a.to_proc).call("x") }
        t { Ractor.make_shareable(proc {}, copy: true) }
        t { h = nil.instance_eval { Hash.new { |h, k| 1 } }; Ractor.make_shareable(h); [h[1], h.default_proc.frozen?] }
        t { h = Hash.new(d = "x".dup); Ractor.make_shareable(h); d.frozen? }
        t { s = Set["x".dup]; Ractor.make_shareable(s); [s.frozen?, s.first.frozen?, Ractor.shareable?(s)] }
        t { d = Data.define(:a).new("a".dup); [Ractor.shareable?(d), Ractor.shareable?(Ractor.make_shareable(d)), d.a.frozen?] }
        t { Ractor.make_shareable(1.method(:+)).call(2) }
        [Thread.current, Thread::Mutex.new, Thread::Queue.new, Thread::ConditionVariable.new, [1].each,
         [1].lazy, 1.step(3), Random.new(1), Dir.new("/"), Monitor.new, ThreadGroup.new, "a".method(:upcase),
         ObjectSpace::WeakMap.new, binding].each do |o|
          t { Ractor.shareable?(o) }
          t { Ractor.make_shareable(o) }
        end
        t { Ractor.shareable?(Set["a".dup].freeze) }
        t { Ractor.shareable?(Thread::Mutex.new.freeze) }
        t { h = {}; h.default = "x".dup; Ractor.shareable?(h.freeze) }
        "##,
    );
}
