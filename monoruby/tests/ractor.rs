extern crate monoruby;
use monoruby::tests::*;

// Ractor is emulated on threads (builtins/ractor.rb): the API
// surface a program uses to get work done behaves as in CRuby, without
// parallelism or object isolation.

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
