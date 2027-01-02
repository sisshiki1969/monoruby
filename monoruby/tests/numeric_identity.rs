//! Reboxing a heap numeric can preserve its value while losing its identity.
//! Compare the references within each VM, including after the site gets hot.

use monoruby::tests::run_test_once;

#[test]
fn empty_iterator_keeps_the_initial_heap_float() {
    run_test_once(
        r#"
        def accumulate(xs)
          sum = 1.0e300
          original = sum
          xs.each { |x| sum += x }
          [sum.equal?(original), sum.object_id == original.object_id]
        end
        200.times { accumulate([1.0]) }
        accumulate([])
        "#,
    );
}

// Reading x as a Float in the comparison makes its unboxed value available
// to the store in the same basic block. The store must keep the box too.
#[test]
fn outer_local_keeps_the_compared_element() {
    run_test_once(
        r#"
        def replace(xs)
          value = 0.0
          lower = nil
          xs.each { |x| lower = x < value; value = x }
          [lower, value]
        end
        a = [-1.0e300]
        200.times { replace(a) }
        lower, v = replace(a)
        [lower, v.equal?(a.first), v.object_id == a.first.object_id]
        "#,
    );
}

// A computed initial value can already have a float home at the call,
// independently of the optimization for literal accumulators.
#[test]
fn conditional_store_into_a_computed_float() {
    run_test_once(
        r#"
        def pick(xs)
          min = xs.length - 1.0
          xs.each { |x| min = x if x < min }
          min
        end
        a = [-1.0e300]
        200.times { pick(a) }
        v = pick(a)
        [v.equal?(a.first), v.object_id == a.first.object_id, v.equal?(pick(a))]
        "#,
    );
}

// The block reads a different outer local whose boxed value and float
// register are both current. Its destination must alias that same object.
#[test]
fn block_copies_a_float_between_outer_locals() {
    run_test_once(
        r#"
        def copy(xs)
          x = xs.first
          value = xs.length - 1.0
          x < 0.0
          xs.each { value = x }
          [value, xs.first]
        end
        a = [-1.0e300]
        200.times { copy(a) }
        v, original = copy(a)
        [v.equal?(original), v.object_id == original.object_id]
        "#,
    );
}

// Neither outer local needs a box until the pair escapes.
#[test]
fn block_copies_a_computed_outer_float() {
    run_test_once(
        r#"
        def copy(xs)
          x = xs.first + 1.0
          value = xs.length - 1.0
          xs.each { |z| value = x }
          [value, x]
        end
        a = [-1.0e300]
        200.times { copy(a) }
        v, original = copy(a)
        [v.equal?(original), v.object_id == original.object_id]
        "#,
    );
}

#[test]
fn two_outer_stores_share_one_computed_float() {
    run_test_once(
        r#"
        def pair(xs)
          s = xs.length - 1.0
          t = xs.length - 1.0
          xs.each { |z| x = z + 1.0; s = x; t = x }
          [s, t]
        end
        a = [-1.0e300]
        200.times { pair(a) }
        s, t = pair(a)
        [s.equal?(t), s.object_id == t.object_id]
        "#,
    );
}

// The assignment is also the block result that map collects.
#[test]
fn outer_store_shares_the_map_result() {
    run_test_once(
        r#"
        def pair(xs)
          value = xs.length - 1.0
          mapped = xs.map { |x| value = x + 1.0 }
          [value, mapped.first]
        end
        a = [-1.0e300]
        200.times { pair(a) }
        v, result = pair(a)
        [v.equal?(result), v.object_id == result.object_id]
        "#,
    );
}

// Exercise the two sides of a specialized call. First the callee reads
// the argument as a float, then the caller does so before passing it.
#[test]
fn specialized_return_keeps_the_compared_argument() {
    run_test_once(
        r#"
        def read_once(x)
          x < 0.0
          x
        end
        def pair(xs)
          x = xs.first
          [x, read_once(x)]
        end
        a = [-1.0e300]
        200.times { pair(a) }
        x, result = pair(a)
        [x.equal?(result), x.object_id == result.object_id]
        "#,
    );
}

#[test]
fn specialized_argument_keeps_the_callers_box() {
    run_test_once(
        r#"
        def plus(x) = +x
        def pair(xs)
          x = xs.first
          x < 0.0
          [x, plus(x)]
        end
        a = [-1.0e300]
        200.times { pair(a) }
        x, result = pair(a)
        [x.equal?(result), x.object_id == result.object_id]
        "#,
    );
}

#[test]
fn unary_plus_keeps_a_heap_float() {
    run_test_once(
        r#"
        def plus(x) = +x
        x = -1.0e300
        cold = x.equal?(plus(x))
        200.times { plus(x) }
        v = plus(x)
        z = -0.0
        [cold, x.equal?(v), x.object_id == v.object_id, z.equal?(plus(z))]
        "#,
    );
}

#[test]
fn unary_plus_keeps_a_large_integer() {
    run_test_once(
        r#"
        def plus(x) = +x
        x = 1 << 100
        cold = x.equal?(plus(x))
        200.times { plus(x) }
        [cold, x.equal?(plus(x)), x.equal?(x.send(:+@))]
        "#,
    );
}

#[test]
fn unary_plus_shares_a_computed_float() {
    run_test_once(
        r#"
        def check(x)
          a = x * 1.5
          b = +a
          [a.equal?(b), a.object_id == b.object_id]
        end
        200.times { check(1.0e300) }
        check(1.0e300)
        "#,
    );
}

// send reaches the builtin before compilation and its inline generator
// afterwards. Both calls must hand the original receiver back.
#[test]
fn send_unary_plus_keeps_the_receiver() {
    run_test_once(
        r#"
        def via_send(x) = x.send(:+@)
        x = -1.0e300
        cold = x.equal?(via_send(x))
        200.times { via_send(x) }
        [cold, x.equal?(via_send(x))]
        "#,
    );
}

#[test]
fn unary_plus_honors_redefinition_after_warmup() {
    run_test_once(
        r#"
        def plus(x) = +x
        def via_send(x) = x.send(:+@)
        x = -1.0e300
        200.times { plus(x); via_send(x) }
        class Float
          def +@ = :overridden
        end
        [plus(x), via_send(x)]
        "#,
    );
}

// A folded ArgReturn copies the caller's value without entering a callee.
#[test]
fn folded_argument_return_shares_a_live_float() {
    run_test_once(
        r#"
        def pass(x) = x
        def pair(xs)
          x = xs.first + 1.0
          y = pass(x)
          [x, y]
        end
        a = [-1.0e300]
        200.times { pair(a) }
        x, y = pair(a)
        [x.equal?(y), x.object_id == y.object_id]
        "#,
    );
}

#[test]
fn send_unary_plus_keeps_a_computed_outer_receiver() {
    run_test_once(
        r#"
        def pair(xs)
          x = xs.first + 1.0
          y = 0.0
          xs.each { y = x.send(:+@) }
          [x, y]
        end
        a = [-1.0e300]
        200.times { pair(a) }
        x, y = pair(a)
        [x.equal?(y), x.object_id == y.object_id]
        "#,
    );
}

#[test]
fn push_keeps_the_outer_float() {
    run_test_once(
        r#"
        def pair(xs)
          x = xs.first + 1.0
          out = []
          xs.each { out << x }
          [x, out.first]
        end
        a = [-1.0e300]
        200.times { pair(a) }
        x, y = pair(a)
        [x.equal?(y), x.object_id == y.object_id]
        "#,
    );
}

// The result of += can still be read after the setter's argument is consumed.
#[test]
fn indexed_update_keeps_the_observed_assignment_result() {
    run_test_once(
        r#"
        def update(xs)
          result = (xs[0] += 1.0)
          [result, xs.first]
        end
        a = [-1.0e300]
        200.times { update(a) }
        value, stored = update(a)
        [value.equal?(stored), value.object_id == stored.object_id]
        "#,
    );
}

// The loop can guard and unbox x once, but the original boxed value
// must survive both the zero-trip path and copies before an array read.
#[test]
fn loop_invariant_heap_float_keeps_its_array_identity() {
    run_test_once(
        r#"
        def scale(a, b, n)
          x = a[0]
          i = 0
          while i < n
            x * b[i]
            i += 1
          end
          x
        end
        a = [-1.0e300]
        b = [2.0] * 3
        200.times { scale(a, b, 3) }
        [scale(a, b, 0).equal?(a[0]), scale(a, b, 3).equal?(a[0])]
        "#,
    );
}

// A type change on the final iteration can expose the copied lhs to Ruby.
#[test]
fn loop_invariant_heap_float_keeps_its_identity_on_coerce() {
    run_test_once(
        r#"
        class Factor
          def coerce(x)
            $seen = x
            [2.0, 3.0]
          end
        end
        def scale(a, b)
          x = a.first + 1.0
          i = 0
          y = 0.0
          while i < 3
            y = x * b[i]
            i += 1
          end
          [x, y]
        end
        a = [-1.0e300]
        b = [2.0] * 3
        200.times { scale(a, b) }
        b[-1] = Factor.new
        x, y = scale(a, b)
        [y, x.equal?($seen)]
        "#,
    );
}
