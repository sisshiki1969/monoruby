//! What a lambda given as the block gets from the methods that walk pairs
//! (#2809).
//!
//! In CRuby `Hash#each` yields one `[key, value]` unless its block can
//! take two values, and a lambda is not asked. Two of `Enumerable`'s
//! methods say they can — `map` and `find` — and `find` then calls the
//! block as `enum_yield` does, binding a lambda's parameters the way a
//! block's are. So `h.find(&->(k, v) { })` takes key and value, while
//! `h.min_by` / `h.flat_map` with the same lambda raise, as does
//! `Struct#each_pair`. `Array#zip` yields its row as that many values to a
//! block of arity > 1, which only a lambda can tell from the row.
//!
//! `Array#to_h` calls its block as `enum_yield` calls it for several
//! values, through `rb_yield_force_blockarg` (#2839); and the `to_h` of
//! the others names a nil / true / false their block answered by keyword
//! (#2838).
extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r#"
    H = {a: 1, b: 2, c: 3}
    S = Struct.new(:a, :b)
    def err
      yield
    rescue ArgumentError, NoMethodError => ex
      [ex.class.to_s, ex.message]
    end
    def two(k, v) = v > 1
    def one(kv) = kv[1] > 1
    LAMBDAS = [
      ->(k, v) { v > 1 },
      ->(kv) { kv[1] > 1 },
      ->(k, v = 9) { v == 2 },
      ->(k, *v) { v == [2] },
      ->(*a) { a == [[:b, 2]] },
      ->(k, v, w) { [v, w] == [2, nil] },
      -> { false },
      ->((k, v), w) { [k, v, w] == [:b, nil, 2] },
      ->(k, v, key: 1) { v == key + 1 },
    ]
    # A Hash whose `each` is its own.
    class Odd < Hash
      def each
        yield :x
        yield :y, 2
        yield [:z, 3]
        self
      end
    end
"#;

#[test]
fn hash_find_binds_a_lambda_as_a_block() {
    run_test_with_prelude(
        r#"
        LAMBDAS.map { |l| [err { H.find(&l) }, err { H.detect(&l) }] }
        "#,
        PRELUDE,
    );
    run_test_with_prelude(
        r#"
        r = []
        H.find(&->(k, v) { r << [k, v]; false })
        H.find(&->(kv) { r << kv; false })
        H.find(&->(k, v, w) { r << [k, v, w]; false })
        H.find(&->(*a) { r << a; false })
        H.find(&-> { r << :none; false })
        [r, H.find(-> { :none }, &->(k, v) { false }), {}.find(&->(k, v) { true })]
        "#,
        PRELUDE,
    );
}

#[test]
fn hash_find_with_other_blocks() {
    run_test_with_prelude(
        r#"
        r = []
        [
          H.find { |k, v| v == 2 },
          H.find { |kv| kv == [:b, 2] },
          H.find { |*a| r << a; a == [[:c, 3]] },
          H.find { |k, (a, b)| r << [k, a, b]; false },
          H.find { |k, v = 5, *w| r << [k, v, w]; false },
          H.detect { |k, v| v > 3 },
          H.find(-> { :none }) { |k, v| v > 3 },
          H.find(nil) { |k, v| v > 3 },
          H.find(&:last),
          H.find(&proc { |k, v| v == 3 }),
          H.find(&proc { |kv| kv[1] == 3 }),
          err { H.find(&method(:two)) },
          H.find(&method(:one)),
          H.find { |k, v| break :out if v == 2 },
          H.find.inspect, H.find(nil).inspect, H.detect.inspect,
          H.find.with_index { |(k, v), i| i == 1 },
          H.find.size,
          err { H.find(1, 2) { } },
          r,
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn hash_min_by_and_flat_map_hand_over_the_pair() {
    run_test_with_prelude(
        r#"
        LAMBDAS.map { |l| [err { H.min_by(&l) }, err { H.flat_map(&l) }, err { H.min_by(1, &l) }] }
        "#,
        PRELUDE,
    );
    run_test_with_prelude(
        r#"
        r = []
        [
          H.min_by { |k, v| -v },
          H.min_by { |kv| -kv[1] },
          H.min_by { |*a| r << a; a.size },
          H.min_by(&:last),
          H.min_by(&proc { |k, v| -v }),
          err { H.min_by(&method(:two)) },
          H.min_by(2) { |k, v| -v },
          H.min_by.inspect, H.min_by.size,
          {}.min_by { |k, v| v },
          H.flat_map { |k, v| [k, v] },
          H.flat_map { |kv| kv },
          H.flat_map { |*a| r << a; a },
          H.flat_map { |k, v| v },
          H.flat_map(&:last),
          H.flat_map(&proc { |k, v| [v] }),
          err { H.flat_map(&method(:two)) },
          H.flat_map.inspect,
          r,
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn a_hash_with_its_own_each() {
    run_test_with_prelude(
        r#"
        o = Odd.new
        r = []
        [
          o.find { |k, v| r << [k, v]; false },
          o.find { |k, v| v == 3 },
          o.find { |kv| r << kv; false },
          err { o.find(&->(k, v) { r << [k, v]; v == 3 }) },
          o.find(&->(*a) { r << a; false }),
          o.min_by { |k, v| r << [k, v]; v.to_i },
          o.min_by { |*a| r << a; a.size },
          o.flat_map { |k, v| [k, v] },
          o.flat_map { |*a| a },
          o.map { |k, v| [k, v] },
          r,
        ]
        "#,
        PRELUDE,
    );
    // A singleton `each` counts too.
    run_test_with_prelude(
        r#"
        h = {a: 1}
        def h.each
          yield 1, 2, 3
        end
        [h.find { |k, v| v == 2 }, h.min_by { |k, v| v }, h.flat_map { |k, v| [k, v] }]
        "#,
        PRELUDE,
    );
}

#[test]
fn struct_each_pair_gives_a_lambda_the_pair() {
    run_test_with_prelude(
        r#"
        s = S.new(1, 2)
        r = []
        out = LAMBDAS.map { |l| err { s.each_pair(&l).equal?(s) } }
        s.each_pair { |k, v| r << [k, v] }
        s.each_pair { |kv| r << kv }
        s.each_pair { |*a| r << a }
        s.each_pair { |k, v, w| r << [k, v, w] }
        s.each_pair(&->(kv) { r << kv })
        s.each_pair(&->(*a) { r << a })
        s.each_pair(&proc { |k, v| r << [k, v] })
        [out, r, err { s.each_pair(&method(:two)) }, s.each_pair(&method(:one)).equal?(s),
         s.each_pair.to_a, s.each_pair.map { |k, v| v }, err { s.each_pair.each(&->(k, v) { }) }]
        "#,
        PRELUDE,
    );
}

#[test]
fn array_zip_yields_values_to_a_lambda_of_several_parameters() {
    run_test_with_prelude(
        r#"
        r = []
        a = [5, 6]
        out = [
          a.zip([1, 2], &->(x, y) { r << [x, y] }),
          a.zip([1, 2], [3, 4], &->(x, y, z) { r << [x, y, z] }),
          a.zip([1], &->(x, y) { r << [x, y] }),
          a.zip(1..2, &->(x, y) { r << [x, y] }),
          a.zip([1, 2], &->(x) { r << x }),
          a.zip([1, 2], &->(x, y = 7) { r << [x, y] }),
          a.zip([1, 2], &->(x, *y) { r << [x, y] }),
          a.zip([1, 2], &->(*x) { r << x }),
          a.zip(&->(x) { r << x }),
          err { a.zip([1, 2], &->(x, y, z) { r << :no }) },
          err { a.zip(&->(x, y) { r << :no }) },
          err { a.zip([1, 2], &->(x, y, *z) { r << :no }) },
          err { a.zip([1, 2], &-> { r << :no }) },
          a.zip([1, 2], &method(:two)),
          err { a.zip([1, 2], [3, 4], &method(:two)) },
          a.zip([1, 2]) { |x, y| r << [x, y] },
          a.zip([1, 2]) { |x| r << x },
          a.zip([1, 2]) { |*x| r << x },
          a.zip([1, 2]) { |x, y, z| r << [x, y, z] },
          a.zip([1, 2], &proc { |x, y| r << [x, y] }),
          a.zip([1, 2], &:itself),
        ]
        [out, r]
        "#,
        PRELUDE,
    );
    // The row handed over as values is alive while the block runs.
    run_test_with_prelude(
        r#"
        r = []
        (1..20).to_a.zip((1..20).map(&:to_s), &->(x, y) { GC.start if x == 10; r << (y * 2) + x.to_s })
        r
        "#,
        PRELUDE,
    );
}

#[test]
fn array_to_h_binds_a_lambda_as_a_block() {
    run_test_with_prelude(
        r#"
        pairs = [[1, 2], [3, 4]]
        [
          pairs.to_h(&->(k, v) { [v, k] }),
          pairs.to_h(&->(k, v = 9) { [k, v] }),
          pairs.to_h(&->(k) { k }),
          pairs.to_h(&->(k, v, w) { [k, w] }),
          pairs.to_h(&->(*a) { a.size == 1 ? a[0] : :no }),
          pairs.to_h(&->(k, *a) { [k, a] }),
          pairs.to_h(&-> { [1, 2] }),
          [[1, 2, 3]].to_h(&->(k, v) { [k, v] }),
          [1, 2].to_h(&->(k, v) { [k, v] }),
          [1, 2].to_h(&->(k) { [k, k] }),
          err { pairs.to_h(&method(:two)) },
          pairs.to_h(&:reverse),
          pairs.to_h { |k, v| [v, k] },
          err { pairs.to_h { |*a| a } },
          pairs.to_h(&proc { |k, v| [v, k] }),
          err { pairs.each.to_h(&->(k, v) { [v, k] }) },
          H.to_h(&->(k, v) { [v, k] }),
          err { H.to_h(&->(kv) { kv }) },
          S.new(1, 2).to_h(&->(k, v) { [v, k] }),
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn to_h_names_nil_true_and_false_by_keyword() {
    run_test_with_prelude(
        r#"
        def type_err
          yield
        rescue TypeError => ex
          ex.message
        end
        [nil, true, false, 1, :a, "s"].map do |v|
          [
            type_err { H.to_h { v } },
            type_err { H.each.to_h { v } },
            type_err { (1..1).to_h { v } },
            type_err { S.new(1, 2).to_h { v } },
            type_err { [1].to_h { v } },
          ]
        end
        "#,
        PRELUDE,
    );
}
