extern crate monoruby;
use monoruby::tests::*;

// A builtin written in Ruby that only hands the call on to its native half
// (`Array#sum` without a block is `__sum(init)`): the JIT compiles the call
// site as a call of the native (`JitContext::forward_target`, issue #2618).
// Each method below is called often enough to be compiled with the call
// forwarded; what it answers, raises and shows in a backtrace must be what
// the Ruby body does.

#[test]
fn forwarded_results() {
    run_test(
        r#"
        def sum0(a) = a.sum
        def sum1(a, i) = a.sum(i)
        def idx(a, x) = a.index(x)
        def fidx(a, x) = a.find_index(x)
        def cnt(a, x) = a.count(x)
        def inj1(a) = a.inject(:+)
        def inj2(a) = a.inject(10, :+)
        def ifl(i, n) = i.floor(n)
        def ice(i, n) = i.ceil(n)
        def itr(i, n) = i.truncate(n)
        def ffl(f, n) = f.floor(n)
        def fce(f, n) = f.ceil(n)
        def ftr(f, n) = f.truncate(n)
        def str(x) = String(x)
        def hsh(x) = Hash(x)
        a = [3, 1, 4, 1, 5, 9, 2, 6]
        f = [1.5, 2.25, 0.125]
        res = nil
        200.times do
          res = [
            sum0(a), sum0(f), sum0([]), sum1(a, 10), sum1(a, 0.5), sum1([], :x),
            idx(a, 1), idx(a, 7), fidx(a, 9), cnt(a, 1), cnt(a, 8),
            inj1(a), inj1([]), inj2(a),
            ifl(12345, -2), ice(12345, -2), itr(-12345, -2), ifl(7, 1),
            ffl(3.14159, 2), fce(3.14159, 2), ftr(-3.14159, 2), ffl(1234.5, -2),
            str(12), str(:sym), str(nil), hsh(nil), hsh([]), hsh({a: 1})
          ]
        end
        res
        "#,
    );
}

#[test]
fn forwarded_call_keeps_the_block_arms() {
    // The same methods with a block, and with a block the argument form
    // ignores, take the Ruby body.
    run_test(
        r#"
        def sumb(a) = a.sum { |x| x * 2 }
        def sumbi(a, i) = a.sum(i) { |x| x + 1 }
        def idxb(a) = a.index { |x| x > 3 }
        def cntb(a) = a.count { |x| x.odd? }
        def cnt0(a) = a.count
        def injb(a) = a.inject { |s, x| s * x }
        a = [3, 1, 4, 1, 5]
        res = nil
        200.times { res = [sumb(a), sumbi(a, 100), idxb(a), cntb(a), cnt0(a), injb(a)] }
        res
        "#,
    );
}

#[test]
fn calls_that_are_not_forwarded() {
    // Bodies the walk follows and turns down: the native is a helper of
    // several methods and so serves none (`at`, `first(n)`, `count`), the
    // result is worked on before it is returned (`Float#floor`), the way
    // to the call depends on an argument (`Integer#remainder`).
    run_test(
        r#"
        def at(a, i) = a.at(i)
        def fst(a, n) = a.first(n)
        def lst(a, n) = a.last(n)
        def cnt(a) = a.count
        def ffl(f) = f.floor
        def ftr(f) = f.truncate
        def rem(i, j) = i.remainder(j)
        a = [3, 1, 4, 1, 5]
        res = nil
        200.times do
          res = [at(a, 2), at(a, -9), fst(a, 2), lst(a, 2), cnt(a), ffl(-2.5), ftr(-2.5),
                 rem(-7, 3), rem(7, 2.5)]
        end
        res
        "#,
    );
}

#[test]
fn forwarded_call_reports_arity_as_the_method() {
    run_test(
        r#"
        def sum1(a, *args) = a.sum(*args)
        def idx(a, *args) = a.index(*args)
        res = []
        [[1], [1, 2], [1, 2, 3]].each do |args|
          30.times do
            begin
              sum1([1, 2], *args)
            rescue ArgumentError => e
              res << e.message
            end
            begin
              idx([1, 2], *args)
            rescue ArgumentError => e
              res << e.message
            end
          end
        end
        res.uniq
        "#,
    );
}

#[test]
fn forwarded_native_is_labelled_as_the_method() {
    // `+` runs inside the native; the frame that called it is `Array#sum`
    // whether the site was compiled with the call forwarded or interpreted
    // through the Ruby body.
    run_test(
        r#"
        class Acc
          attr_reader :seen
          def initialize = (@seen = [])
          def +(other)
            @seen << caller_locations(1, 2).map(&:label)
            self
          end
        end
        def total(a, init) = a.sum(init)
        acc = Acc.new
        200.times { total([1], acc) }
        acc.seen.uniq
        "#,
    );
    run_test(
        r#"
        class Probe
          attr_reader :seen
          def initialize = (@seen = [])
          def ==(other)
            @seen << caller(1, 2).map { |l| l[/'.*'/] }
            false
          end
        end
        def cnt(a, x) = a.count(x)
        probe = Probe.new
        200.times { cnt([probe], 1) }
        probe.seen.uniq
        "#,
    );
}

#[test]
fn forwarded_native_raises_as_the_method() {
    // The backtrace of an error raised inside the native reads the same
    // before and after the site is compiled.
    run_test(
        r#"
        def total(a) = a.sum
        def run(a)
          total(a)
        rescue TypeError => e
          e.backtrace_locations.map { |l| [l.lineno, l.label] }
        end
        cold = run([1, :a])
        200.times { total([1, 2]) }
        hot = run([1, :a])
        [cold == hot, hot.size >= 2, hot.any? { |_, label| label == "Array#sum" }]
        "#,
    );
    run_test(
        r#"
        def low(f, n) = f.floor(n)
        def run(f, n)
          low(f, n)
        rescue TypeError => e
          [e.message, e.backtrace_locations.map(&:label)]
        end
        cold = run(1.5, :x)
        200.times { low(1.5, 1) }
        hot = run(1.5, :x)
        [cold == hot, hot[0]]
        "#,
    );
}

#[test]
fn redefining_the_method_reaches_a_forwarded_site() {
    run_test(
        r#"
        def total(a) = a.sum
        res = []
        200.times { res << total([1, 2, 3]) }
        class Array
          alias __orig_sum sum
          def sum(*) = 42
        end
        30.times { res << total([1, 2, 3]) }
        class Array
          alias sum __orig_sum
        end
        30.times { res << total([1, 2, 3]) }
        res.uniq
        "#,
    );
}

#[test]
fn block_given_of_the_program_is_not_the_builtins() {
    // CRuby's `sum` asks `rb_block_given_p()` (#3186).
    run_test(
        r#"
        def total(a) = a.sum
        res = []
        200.times { res << total([1, 2, 3]) }
        class Array
          def block_given? = true
        end
        30.times { res << total([1, 2, 3]) }
        class Array
          remove_method :block_given?
        end
        res.uniq
        "#,
    );
}

#[test]
fn redefining_block_given_reaches_a_forwarded_site() {
    // The walk folds the `block_given?` the Ruby body asks (by the name
    // `__block_given?`) on the way to the forwarded call, so the unit
    // depends on what that name resolves to: once `Array` answers it
    // differently, the body takes its block arm (and finds no block to
    // yield to).
    let v = run_test_no_result_check(
        r#"
        def total(a) = a.sum
        res = []
        200.times { res << total([1, 2, 3]) }
        class Array
          def __block_given? = true
        end
        30.times do
          res << begin
            total([1, 2, 3])
          rescue LocalJumpError
            :no_block
          end
        end
        res.uniq == [6, :no_block] ? 1 : 0
        "#,
    );
    assert_eq!(v.try_fixnum(), Some(1));
}

#[test]
fn second_receiver_class_at_a_forwarded_site() {
    // A subclass that overrides the method, then one that does not, at a
    // site already compiled with the call forwarded.
    run_test(
        r#"
        class Mine < Array
          def sum(init = 0) = super + 1000
        end
        class Plain < Array; end
        def total(a) = a.sum
        res = []
        200.times { res << total([1, 2, 3]) }
        200.times { res << total(Mine.new([1, 2, 3])) << total(Plain.new([4])) << total([5]) }
        res.uniq
        "#,
    );
}

#[test]
fn super_into_a_forwarding_builtin() {
    // `super` hands the method's own block on, so whether the builtin is
    // given one is not what the `super` site shows.
    run_test(
        r#"
        class Mine < Array
          def sum(init = 0) = super + 1000
          def index(x) = super
          def count(x) = super(x)
        end
        def total(a) = a.sum
        def totalb(a) = a.sum { |x| x * 10 }
        def idx(a, x) = a.index(x)
        def cnt(a, x) = a.count(x)
        m = Mine.new([1, 2, 3, 2])
        res = nil
        200.times { res = [total(m), totalb(m), m.sum(5), idx(m, 2), idx(m, 9), cnt(m, 2)] }
        res
        "#,
    );
}

#[test]
fn redefining_the_native_half_reaches_a_forwarded_site() {
    // Not something a program does, but the unit recorded the resolution of
    // the forwarded name and must stop calling the native it resolved.
    let v = run_test_no_result_check(
        r#"
        def total(a) = a.sum
        res = []
        200.times { res << total([1, 2, 3]) }
        class Array
          private def __sum(init = 0) = :redefined
        end
        30.times { res << total([1, 2, 3]) }
        res.uniq == [6, :redefined] ? 1 : 0
        "#,
    );
    assert_eq!(v.try_fixnum(), Some(1));
}
