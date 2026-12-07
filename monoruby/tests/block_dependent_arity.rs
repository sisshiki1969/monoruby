//! Methods whose accepted argument count depends on whether a block is
//! given (CRuby's `rb_check_arity(argc, rb_block_given_p() ? m : n, …)`):
//! `Array#fill`, `#inject` / `#reduce`, `String#sub` / `#sub!`. They are
//! registered with the union of the two ranges, and an arity error raised
//! by the argument binder for a count outside it reports the range of the
//! form the call took (#2418), on every way into the binder: the
//! interpreter, JIT code, `send` / `public_send` / `Method#call`, a
//! splat, `&nil`, `&proc` and `...` forwarding.

extern crate monoruby;
use monoruby::tests::*;

/// The direct call forms, run 25 times by `run_test` so that the JIT
/// compiles them.
#[test]
fn block_dependent_arity_direct() {
    run_test(
        r##"
        def m
          yield
        rescue ArgumentError => e
          e.message
        end
        pr = proc { 0 }
        b = nil
        a4 = [1, 2, 3, 4]
        r = []
        r << m { [1].fill(1, 2, 3, 4) } << m { [1].fill(1, 2, 3, 4) { } }
        r << m { [1].fill(1, 2, 3) { } } << m { [1].fill }
        r << m { [1].fill(1, 2, 3, 4, &b) } << m { [1].fill(1, 2, 3, 4, &pr) }
        r << m { [1].fill(*a4) } << m { [1].fill(*a4) { } }
        r << m { "a".sub } << m { "a".sub { } } << m { "a".sub(/a/) }
        r << m { "a".sub(/a/, "b", 3) } << m { "a".sub(/a/, "b", 3) { } }
        r << m { "a".sub! } << m { "a".sub!(/a/, "b", 3) { } }
        r << m { [1].inject(1, :+, 3) } << m { [1].inject(1, :+, 3) { } }
        r << m { [1].reduce(1, :+, 3) } << m { [1].inject }
        r << m { [1].inject(1, :+, 3, &b) } << m { [1].inject(1, :+, 3, &pr) }
        r
        "##,
    );
}

/// The indirect ways into the binder: `send`, `public_send`,
/// `Method#call` (with and without a block), a forwarding method and a
/// `super` into the builtin.
#[test]
fn block_dependent_arity_indirect() {
    run_test(
        r##"
        def m
          yield
        rescue ArgumentError => e
          e.message
        end
        def fwd(recv, ...) = recv.fill(...)
        def fwd_sub(...) = "a".sub(...)
        pr = proc { 0 }
        k = Class.new(Array) { def fill(*a, &b) = super }
        r = []
        [[[1], :fill, [1, 2, 3, 4]], ["a", :sub, []], ["a", :sub!, [/a/, "b", 3]],
         [[1], :inject, [1, :+, 3]], [[1], :reduce, []]].each do |recv, name, args|
          r << m { recv.send(name, *args) } << m { recv.send(name, *args) { } }
          r << m { recv.public_send(name, *args, &nil) } << m { recv.public_send(name, *args, &pr) }
          r << m { recv.method(name).call(*args) } << m { recv.method(name).call(*args, &pr) }
          r << m { recv.method(name).to_proc.call(*args) }
        end
        r << m { fwd([1], 1, 2, 3, 4) } << m { fwd([1], 1, 2, 3, 4) { } }
        r << m { fwd_sub } << m { fwd_sub { } }
        r << m { k.new([1]).fill(1, 2, 3, 4) } << m { k.new([1]).fill(1, 2, 3, 4) { } }
        r
        "##,
    );
}

/// A block (or none) passed along with a replacement is ignored silently,
/// as in CRuby (#2420): `sub` / `gsub` print no warning.
#[test]
fn sub_with_replacement_ignores_block() {
    run_test(
        r##"
        s = +"aa"
        [ "aa".sub(/a/, "b") { "c" }, "aa".gsub(/a/, "b") { "c" },
          "aa".sub(/a/, "a" => "d") { "c" }, "aa".gsub(/a/, "a" => "d") { "c" },
          s.sub!(/a/, "b") { "c" }, s.gsub!(/a/, "e") { "c" }, s ]
        "##,
    );
}

/// `Module#__block_arity`, which gives a Ruby-defined method the same
/// treatment, and the declarations it refuses.
#[test]
fn block_arity_declaration() {
    let res = run_test_no_result_check(
        r##"
        def m
          yield
        rescue ArgumentError, NameError => e
          e.message
        end
        c = Class.new do
          def f(a = 1, b = 2) = [a, b, block_given?]
          def g(*a) = a
          __block_arity :f, 0..2, 1..2
        end
        o = c.new
        r = []
        r << m { o.f(1, 2, 3) } << m { o.f(1, 2, 3) { } } << o.f(1) << o.f { }
        r << m { c.send(:__block_arity, :f, 0...2, 1..2) }
        r << m { c.send(:__block_arity, :f, 0..2, -1..2) }
        r << m { c.send(:__block_arity, :f, 0..2, :x) }
        r << m { c.send(:__block_arity, :f, 1..2, 1..2) }
        r << m { c.send(:__block_arity, :g, 0..2, 1..2) }
        r << m { c.send(:__block_arity, :nope, 0..2, 1..2) }
        expected = [
          "wrong number of arguments (given 3, expected 1..2)",
          "wrong number of arguments (given 3, expected 0..2)", [1, 2, false], [1, 2, true],
          "__block_arity: an inclusive Range of counts expected",
          "__block_arity: an inclusive Range of counts expected",
          "__block_arity: an inclusive Range of counts expected",
          "block-dependent arity (1, 2) does not cover the declared range 0..2",
          "block-dependent arity (0, 2) does not cover the declared range 0..0+",
        ]
        ok = r[0, expected.size] == expected && r.last.start_with?("undefined method 'nope' for")
        $stderr.puts r.inspect unless ok
        ok ? 0 : 1
        "##,
    );
    assert_eq!(res.try_fixnum(), Some(0));
}
