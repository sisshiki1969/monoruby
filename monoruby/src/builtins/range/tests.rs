use crate::tests::*;

#[test]
fn min_max_with_integer_argument() {
    run_tests2(&[
        "(1..10).min(2)",
        "(1..10).max(2)",
        "(1...10).max(2)",
        "(0...2**64).max(2)",
        "('f'..'l').min(2)",
        "('a'...'f').max(2)",
        "(..1).max(2)",
        "(...1).max(2)",
        "(100..10).min(2)",
        "(5...5).min(2)",
        "(5..5).max(2)",
        "(1..).min(2)",
        "(1..3).max(10)",
        "(1..5).min(2) {|a,b| b<=>a}",
        "(1..5).max(2) {|a,b| b<=>a}",
        "(1..10).min(0)",
    ]);
    run_test_error("(1..).max(2)");
    run_test_error("(..1).min(2)");
    run_test_error("(1.0..2.0).min(2)");
    run_test_error("(..1.0).max(2)");
    run_test_error("(0..2).min(-1)");
    run_test_error("(0..2).max('x')");
}

#[test]
fn string_range_walk_terminates_and_carries() {
    // The String walk stops at `end.succ` and bails as soon as the
    // successor outgrows `end` or comes back empty, which is what
    // keeps an empty endpoint from walking for ever (#1480), and the
    // exclusive forms answer nil rather than spinning when `end` is
    // unreachable from `start`.
    run_tests2(&[
        r#"("".."").to_a"#,
        r#"("".."b").to_a"#,
        r#"("".."").each.to_a"#,
        r#"("a".."c").to_a"#,
        r#"("a"..."c").to_a"#,
        r#"("b".."a").to_a"#,
        r#"("b"..."a").to_a"#,
        r#"("ay".."bc").to_a"#,
        r#"("y"..."z").to_a"#,
        r#"("a"..."d").max"#,
        r#"("a"..."d").last"#,
        r#"("b"..."a").max"#,
        r#"("".."").max"#,
        r#"("".."").last"#,
        r#"("a"..."b").max"#,
        r#"("".."b").max"#,
        r#"("".."b").last"#,
        r#"("a"..."aa").max"#,
        r#"(:a..:c).to_a"#,
        r#"(:a...:c).to_a"#,
    ]);
}

#[test]
fn string_range_succ_order_iteration() {
    // succ order sorts by length first: "a".."ab" runs a..z, aa, ab.
    run_tests2(&[
        r#"("a".."ab").to_a"#,
        r#"("z".."aa").to_a"#,
        r#"("a".."ab").include?("b")"#,
        r#"("a".."ab").include?("ac")"#,
        r#"o = Object.new; def o.to_str; "b"; end; ("a".."aa").include?(o)"#,
        r#"t = Time.at(0); [(t..).include?(t + 1), (nil..nil).include?(t)]"#,
    ]);
}

#[test]
fn cover_range_argument_edge_cases() {
    run_tests2(&[
        "(1...1).cover?(1...1)",
        "(1..3).cover?(2...2)",
        "(1..3).cover?(3..1)",
        "(nil...nil).cover?(4..6)",
        "(nil...nil).cover?(1..)",
        "(1...).cover?(1..)",
        "(1..10).cover?(4...11)",
        "(..10).cover?(4...11)",
        "(0..10.0).cover?(5...11.0)",
        "(..10.0).cover?(...11.0)",
    ]);
}

#[test]
fn range_inspect_to_s_dispatch() {
    // `Range#inspect` / `#to_s` call the endpoints' own `#inspect` /
    // `#to_s`, as CRuby's `rb_inspect` / `rb_obj_as_string` do.
    run_tests(&[
        r#"c = Class.new { include Comparable; def <=>(o) = 0
                              def inspect = "CI"; def to_s = "CS" }
               r = (c.new..c.new)
               [r.inspect, r.to_s, [r].inspect, (c.new...).inspect, (...c.new).to_s]"#,
        r#"c = Class.new { include Comparable; def <=>(o) = 0; def inspect = 1; def to_s = 2 }
               (c.new..c.new).inspect.sub(/0x\h+/, "").sub(/0x\h+/, "")"#,
        r#"a = []; r = (a..a); a << r; [r.inspect, r.inspect.encoding.name]"#,
    ]);
}

#[test]
fn range_basics_to_s_inspect_each_map_flat_map() {
    // `to_s` uses element `to_s` and elides nil endpoints.
    // `inspect` uses element `inspect`; nil endpoints elide one-sided
    // but render as literal "nil" when both ends are nil.
    // Ranges embedded in containers use `inspect` via the container.
    run_tests(&[
        r##"
          r = Range.new(3,10)
          [r.begin, r.end, r.exclude_end?]
        "##,
        "(1..5).exclude_end?",
        "(1...5).exclude_end?",
        "(1...5).to_a",
        "Range.new(1, 5, true).to_a",
        "(1..10).first(3)",
        "(1..10).last(3)",
        "(1..5).first",
        "(1..5).last",
        "(1..5).to_s",
        "(1...5).to_s",
        "('a'..'z').to_s",
        "(..5).to_s",
        "(...5).to_s",
        "(1..).to_s",
        "(1...).to_s",
        "(nil..nil).to_s",
        "(nil...nil).to_s",
        "(1..5).inspect",
        "(1...5).inspect",
        "('a'..'z').inspect",
        "(:a..:z).inspect",
        "(..5).inspect",
        "(1..).inspect",
        "(nil..nil).inspect",
        "(nil...nil).inspect",
        "[1..5].inspect",
        "[nil..5].inspect",
        "[1..nil].inspect",
        "[nil..nil].inspect",
        r#"["a".."z"].inspect"#,
        r#"
        a = 0
        (1...5).each do |x|
            a += x
        end
        a
        "#,
        r#"
        a = 0
        (1..5).each do |x|
            a += x
        end
        a
        "#,
        r#"
        a = 0
        (10..5).each do |x|
            a += x
        end
        a
        "#,
        r#"
        a = ''
        ('a'...'z').each do |x|
            a += x
        end
        a
        "#,
        r#"
        (1...5).map do |x|
            x * 100
        end
        "#,
        r#"
        (1..5).map do |x|
            x + 100
        end
        "#,
        r#"
        (1..1).map do |x|
            x + 100
        end
        "#,
        r#"
        (5..1).map do |x|
            x + 100
        end
        "#,
        r#"
        (1...5).flat_map do |x|
            [x] * x
        end
        "#,
        r#"
        (1..5).flat_map do |x|
            [x] * x
        end
        "#,
    ]);
}

#[test]
fn include() {
    let mut test = vec![];
    let nums = [
        "nil",
        "-1000000000000000000000000000000000000000000000000000",
        "-10000",
        "-10000.0",
        "0",
        "10000.0",
        "10000",
        "1000000000000000000000000000000000000000000000000000",
    ];
    for lhs in nums {
        for rhs in nums {
            for val in nums {
                if lhs == "nil" && rhs == "nil" && val == "nil" {
                    continue;
                }
                test.extend_from_slice(&[
                    format!("(({lhs})..({rhs})).include?({val})"),
                    format!("(({lhs})...({rhs})).include?({val})"),
                ]);
            }
        }
    }
    run_tests(&test);

    run_tests(&[
        // Beginless ranges (nil..end)
        r#"(nil..5).include?(3)"#,
        r#"(nil..5).include?(5)"#,
        r#"(nil..5).include?(6)"#,
        r#"(nil...5).include?(5)"#,
        r#"(nil..5.0).include?(3.0)"#,
        r#"(nil..5).include?(:a)"#,
        // exclude-end beginless
        r#"(nil...5).include?(4)"#,
        r#"(nil...5.0).include?(5.0)"#,
        // beginless with float endpoint and integer value
        r#"(nil..5.0).include?(3)"#,
        r#"(nil..5.0).include?(5)"#,
        // beginless via ===
        r#"(nil..5) === 3"#,
        r#"(nil..5) === 6"#,
        r#"(nil...5) === 5"#,
        // Endless ranges (beg..nil)
        r#"(1..nil).include?(3)"#,
        r#"(1..nil).include?(0)"#,
        r#"(1.0..nil).include?(3.0)"#,
        r#"(1..nil).include?(:a)"#,
        // endless with float endpoint and integer value
        r#"(1.0..nil).include?(2)"#,
        r#"(1.0..nil).include?(0)"#,
        // endless via ===
        r#"(1..nil) === 3"#,
        r#"(1..nil) === 0"#,
        r#"(1.0..nil) === 3.0"#,
        // Both-nil ranges (nil..nil) — numeric values are always included
        r#"(nil..nil).include?(0)"#,
        r#"(nil..nil).include?(42)"#,
        r#"(nil..nil).include?(3.14)"#,
        // (nil..nil).include?(:a) raises TypeError in CRuby; monoruby returns false
        // (nil..nil) === :a  returns true in CRuby (cover? semantics); monoruby returns false
        // These divergences are not tested here.
        r#"(nil..nil) === 0"#,
        // String ranges
        r#"("a".."z").include?("a")"#,
        r#"("a".."z").include?("m")"#,
        r#"("a".."z").include?("z")"#,
        r#"("a"..."z").include?("z")"#,
        r#"("a".."z").include?("A")"#,
        r#"("a".."z").include?(1)"#,
        // string ranges via ===
        r#"("a".."z") === "a""#,
        r#"("a".."z") === "m""#,
        r#"("a".."z") === "z""#,
        r#"("a"..."z") === "z""#,
        r#"("a".."z") === 1"#,
        // member? is an alias for include?
        r#"(1..5).member?(3)"#,
        r#"(1..5).member?(6)"#,
        r#"("a".."z").member?("m")"#,
        r#"(nil..5).member?(3)"#,
        r#"(1..nil).member?(3)"#,
    ]);
}

#[test]
fn include_one_char_string_range() {
    // One-byte endpoints are compared without walking the range
    // (`rb_str_include_range_p`): an argument of another length is
    // never in it, a `to_str` argument is converted first, and the
    // other shapes still walk.
    run_test_with_prelude(
        r#"
            fast = [
              ("a".."z").include?("q"), ("a".."z").include?("z"),
              ("a"..."z").include?("z"), ("a".."z").include?("bb"),
              ("a".."z").include?(""), ("a".."z").include?("Q"),
              ("z".."a").include?("m"), ("a".."z").member?(S),
              ("a".."z").include?(nil)
            ]
            walked = [
              ("a".."zz").include?("bb"), ("a".."zz").include?("zz"),
              ("a".."z").include?("q".encode("UTF-16LE")),
              ("\u3042".."\u3093").include?("\u3044"),
              ("\x80".b.."\x81".b).include?("\x80".b),
              ("\x80".b.."\x81".b).include?("\x82".b),
            ]
            [fast, walked]
            "#,
        r#"
            S = Object.new
            def S.to_str = "m"
            "#,
    );
}

#[test]
fn str_include_char_q_declines_other_shapes() {
    // `Range#include?` only asks with String endpoints and argument;
    // asked directly about anything else, the primitive declines.
    for code in [
        "(1..2).__str_include_char_q(1)",
        r#"("a".."z").__str_include_char_q(:q)"#,
    ] {
        assert!(run_test_no_result_check(code).is_nil());
    }
}

/// Test that beginless/endless ranges with non-numeric, non-nil endpoints raise TypeError.
/// Uses run_test_error which does not require an external CRuby binary.
#[test]
fn include_type_errors() {
    // Beginless range with string endpoint
    run_test_error(r#"(nil.."z").include?(1)"#);
    run_test_error(r#"(nil.."z").include?(1.0)"#);
    // Endless range with string endpoint
    run_test_error(r#"("a"..nil).include?(1)"#);
    run_test_error(r#"("a"..nil).include?(1.0)"#);
    run_test_error(r#"(nil..nil).include?(nil)"#);
}

#[test]
fn all_bsearch_reject_min() {
    run_tests(&[
        r#"
        (1...5).all? do |x|
            x > 0
        end
        "#,
        r#"
        (1...5).all? do |x|
            x != 5
        end
        "#,
        r##"
        res = []
        ary = [0, 4, 7, 10, 12]
        res << (0...ary.size).bsearch {|i| ary[i] >= 4 } # => 1
        res << (0...ary.size).bsearch {|i| ary[i] >= 6 } # => 2
        res << (0...ary.size).bsearch {|i| ary[i] >= 8 } # => 3
        res << (0...ary.size).bsearch {|i| ary[i] >= 100 } # => nil

        ary = [0, 100, 100, 100, 200]
        res << (0..4).bsearch {|i| 100 - ary[i] } # => 1, 2 or 3
        res << (0..4).bsearch {|i| 300 - ary[i] } # => nil
        res << (0..4).bsearch {|i|  50 - ary[i] } # => nil

        res << (10..4).bsearch {|i| 100 - ary[i] }
        res << (10..4).bsearch {|i| 300 - ary[i] }
        res << (10..4).bsearch {|i|  50 - ary[i] }

        res
        "##,
        r##"
        (1..6).reject {|i| i % 2 == 0 }
        "##,
        r##"
        (1...6).reject {|i| i % 2 == 0 }
        "##,
        r##"
        (10..6).reject {|i| i % 2 == 0 }
        "##,
        "(1..5).min",
        "(1...5).min",
        "(5..1).min",
        "(1..1).min",
        "(1...1).min",
        "('a'..'z').min",
        "(1..5).min {|a, b| b <=> a }",
        "(1...5).min {|a, b| b <=> a }",
    ]);
}

#[test]
fn min_with_block_non_integer_result() {
    // Block returns Float: not a Fixnum, so cmpint_block_result
    // routes through the `> 0` / `< 0` dispatch path.
    // Block returns BigInt: also a heap-allocated non-Fixnum.
    run_tests(&[
        "(1..5).min {|a, b| (a - b).to_f }",
        "(1..5).min {|a, b| (b - a).to_f }",
        "(1...5).min {|a, b| (a - b).to_f }",
        "(1..5).min {|a, b| (a - b) * (10 ** 30) }",
    ]);
    // Custom object: both `>` and `<` are dispatched per pair
    // (CRuby's rb_cmpint semantics — observable by mocks).
    run_test(
        r#"
            class C
              attr_reader :calls
              def initialize; @calls = []; end
              def >(other); @calls << :gt; false; end
              def <(other); @calls << :lt; true; end
            end
            c = C.new
            r = (1..3).min {|a, b| c }
            [r, c.calls]
            "#,
    );
    // Block returns a zero-signum non-Integer (both `> 0` and
    // `< 0` are false → cmpint = 0, so min is unchanged).
    run_test(
        r#"
            class Zero
              def >(other); false; end
              def <(other); false; end
            end
            z = Zero.new
            (1..5).min {|a, b| z }
            "#,
    );
}

#[test]
fn max_max_with_block() {
    run_tests(&[
        "(1..5).max",
        "(1...5).max",
        "(5..1).max",
        "(1..1).max",
        "(1...1).max",
        "('a'..'z').max",
        "(1..5).max {|a, b| b <=> a }",
        "(1...5).max {|a, b| b <=> a }",
    ]);
}

#[test]
fn max_with_block_non_integer_result() {
    // Block returns Float: not a Fixnum, so cmpint_block_result
    // routes through the `> 0` / `< 0` dispatch path.
    // Block returns BigInt: also a heap-allocated non-Fixnum.
    run_tests(&[
        "(1..5).max {|a, b| (a - b).to_f }",
        "(1..5).max {|a, b| (b - a).to_f }",
        "(1...5).max {|a, b| (a - b).to_f }",
        "(1..5).max {|a, b| (a - b) * (10 ** 30) }",
    ]);
    // Custom object whose `>` returns false: CRuby's rb_cmpint
    // then dispatches `<` too — so both are observed per pair.
    // Result is 1 (max never updates because cmp < 0).
    run_test(
        r#"
            class C
              attr_reader :calls
              def initialize; @calls = []; end
              def >(other); @calls << :gt; false; end
              def <(other); @calls << :lt; true; end
            end
            c = C.new
            r = (1..3).max {|a, b| c }
            [r, c.calls]
            "#,
    );
    // Custom object whose `>` returns truthy: cmpint short-circuits
    // and `<` is *not* dispatched. Max updates to 3 each iteration.
    run_test(
        r#"
            class Gt
              attr_reader :calls
              def initialize; @calls = []; end
              def >(other); @calls << :gt; true; end
              def <(other); @calls << :lt; false; end
            end
            g = Gt.new
            r = (1..3).max {|a, b| g }
            [r, g.calls]
            "#,
    );
    // Block returns a zero-signum non-Integer (both `> 0` and
    // `< 0` are false → cmpint = 0, so max is unchanged).
    run_test(
        r#"
            class Zero
              def >(other); false; end
              def <(other); false; end
            end
            z = Zero.new
            (1..5).max {|a, b| z }
            "#,
    );
}

#[test]
fn sum() {
    run_tests(&[
        // The closed form: inclusive / exclusive, empty, negative,
        // single element, and an Integer init.
        "(1..10).sum",
        "(1...10).sum",
        "(1..1).sum",
        "(1...1).sum",
        "(10..1).sum",
        "(10...1).sum",
        "(-5..5).sum",
        "(-10..-5).sum",
        "(1..10).sum(100)",
        "(10..1).sum(100)",
        "(1..10).sum(-100)",
        // Results and endpoints past Fixnum range.
        "(1..10**10).sum",
        "(1...10**10).sum",
        "(10**20..10**20 + 2).sum",
        "(1..10**20).sum",
        "(-10**20..10**20).sum",
        "(1..10).sum(10**30)",
        // Shapes that fall back to Enumerable#sum: a block, and
        // endpoints that are not both Integers.
        "(1..10).sum { |x| x * 2 }",
        "(1..10).sum(100) { |x| x * 2 }",
        r#"("a".."e").sum("")"#,
        "(1..10).step(2).sum",
    ]);
    // A Float range has no `succ` to iterate, so once the closed form
    // declines it, Enumerable#sum raises — with or without a block,
    // exactly as CRuby does.
    run_test_error("(1.0..3.0).sum");
    run_test_error("(1.0..3.0).sum { |x| x }");
}

#[test]
fn count_minmax() {
    // Non-fixnum range with block: walks via `to_a` / `succ`
    // and applies the block as comparator.
    // Exclusive non-numeric range without a block: walk via
    // `each`/`succ` and use the last yielded element as the
    // max (CRuby behaviour). Used to raise TypeError.
    run_tests(&[
        "(1..5).count",
        "(1...5).count",
        "(5..1).count",
        "(1..1).count",
        "(1...1).count",
        "(1..5).minmax",
        "(1...5).minmax",
        "(5..1).minmax",
        "(1..1).minmax",
        "(1...1).minmax",
        "('a'..'z').minmax",
        "(1..5).minmax {|a, b| b <=> a }",
        r#"('a'..'e').minmax {|a, b| a <=> b }"#,
        r#"('a'..'e').minmax {|a, b| b <=> a }"#,
        r#"('a'...'e').minmax"#,
    ]);
}

#[test]
fn min_errors() {
    // beginless range
    run_test_error("(..5).min");
    // beginless range with block
    run_test_error("(..5).min {|a, b| a <=> b }");
    // endless range with block
    run_test_error("(1..).min {|a, b| a <=> b }");
}

#[test]
fn min_endless() {
    // endless range without block returns start
    run_test("(1..).min");
}

#[test]
fn max_errors() {
    // endless range
    run_test_error("(1..).max");
    // beginless range with block
    run_test_error("(..5).max {|a, b| a <=> b }");
    // exclusive range with non-integer end
    run_test_error("(1.0...3.0).max");
}

#[test]
fn max_beginless() {
    // beginless range without block returns end
    run_test("(..5).max");
}

#[test]
fn count_endless() {
    // endless/beginless ranges return Float::INFINITY
    // CRuby would hang on these, so we just verify no crash
    run_test_no_result_check("(1..).count");
    run_test_no_result_check("(..5).count");
}

#[test]
fn minmax_errors() {
    // beginless range
    run_test_error("(..5).minmax");
    // endless range
    run_test_error("(1..).minmax");
    // exclusive range with non-integer end
    run_test_error("(1.0...3.0).minmax");
    // Numeric start with non-numeric (Float::INFINITY) end:
    // CRuby raises TypeError immediately rather than running
    // an unbounded loop.
    run_test_error("(0...Float::INFINITY).minmax");
}

#[test]
fn cover_step_percent() {
    // `Range#step` (numeric, no block) returns an
    // ArithmeticSequence — not a plain Enumerator. Spec
    // sub-tests "returned Enumerator type" depend on this.
    // Kind / introspection / size / first / last / inspect,
    // plus beginless / endless variants.
    // Iteration shape: inclusive vs exclusive end, integer vs
    // float step. Batched through `run_tests` so the float case
    // JIT-compiles the inclusive-positive `while cur <= e` loop
    // before the integer case enters it — see #480 (deopt resume
    // PC at loop-merge bridge was past the fused BinCmp, so the
    // VM resumed at the bare CondBr with a stale `%dst`).
    // `Range#%` is `Range#step` with a different inspect form
    // — `((1..10).%(2))` vs `((1..10).step(2))` — but the
    // underlying AS otherwise behaves identically.
    run_tests(&[
        "(1..10).cover?(5)",
        "(1..10).cover?(0)",
        "(1..10).cover?(11)",
        "(1...10).cover?(10)",
        "(1...10).cover?(9)",
        "(1..10).cover?(1..5)",
        "(1..10).cover?(0..5)",
        "(1..10).cover?(5..15)",
        "('a'..'z').cover?('m')",
        "(1..10).step(2).class.name",
        "(1..10).step(2).is_a?(Enumerator)",
        "(1..10).step(2).is_a?(Enumerable)",
        "(1..10).step(2).is_a?(Enumerator::ArithmeticSequence)",
        "a = (1..10).step(2); [a.begin, a.end, a.step, a.exclude_end?]",
        "a = (1...10).step(3); [a.begin, a.end, a.step, a.exclude_end?]",
        "(0..).step(2).class.name",
        "(0..).step(2).first(3)",
        "(..10).step(2).class.name",
        "(1..10).step(2).size",
        "(1..10).step(2).first",
        "(1..10).step(2).first(3)",
        "(1..10).step(2).last",
        "(1..10).step(2).last(2)",
        "(1..10).step(2).inspect",
        "(1.0..2.0).step(0.5).to_a",
        "(1..5).step(1).to_a",
        "(1...5).step(1).to_a",
        "(1..10).step(2).to_a",
        "(1..10).%(2).class.name",
        "(1..10).%(2).is_a?(Enumerator::ArithmeticSequence)",
        "(1..10).%(2).to_a",
        "(1..10).%(2).inspect",
        "a = (1..10).%(3); [a.begin, a.end, a.step]",
    ]);
}

#[test]
fn range_step_zero_raises() {
    // Inherited from the prior step contract — keep verifying
    // it through the AS path.
    run_test_error("(1..10).step(0).to_a");
}

#[test]
fn range_each_stop_iteration_propagates() {
    // Regression: `Range#each` must not swallow a StopIteration raised
    // by the yielded block. It used to iterate via `Kernel#loop`, which
    // rescues StopIteration — so the exception was silently absorbed
    // instead of propagating out of `each` as CRuby's C impl does.
    run_tests(&[
        // inclusive / exclusive / endless(bounded by break-less raise)
        r#"
              r = "noraise"
              begin; (0..5).each { |x| raise StopIteration if x == 2 }; rescue StopIteration; r = "prop"; end
              r
            "#,
        r#"
              r = "noraise"
              begin; (0...5).each { |x| raise StopIteration if x == 2 }; rescue StopIteration; r = "prop"; end
              r
            "#,
        // a user subclass of StopIteration must also propagate
        r#"
              class MyStop < StopIteration; end
              r = "noraise"
              begin; (0..5).each { |x| raise MyStop if x == 2 }; rescue MyStop; r = "myprop"; end
              r
            "#,
        // break still returns its value from `each`
        "(0..10).each { |x| break 42 if x == 5 }",
        "(0..3).each { |x| }.to_s",
    ]);
}

#[test]
fn range_each_noninteger_loop_backedge() {
    // Regression: `Range#each` over a non-Integer range (the generic
    // `while true` + `<=>` loop introduced with the Integer fast path)
    // JIT-compiled to a loop whose back-edge carries a `Fixnum` (`<=>`'s
    // result) in a slot that is `nil` at the loop pre-header. The
    // back-edge fixpoint could non-monotonically drop the back-edge on a
    // later iteration, leaving the loop-head merge target at the stale
    // `C(nil)`, and bridging the real `S(Fixnum)` back-edge to it aborted
    // the process (`slot.rs` `S -> C` unreachable). See
    // `analyse_backedge_fixpoint`.
    run_test(
        r#"
            t = Time.utc(1970, 1, 1, 0, 0, 0); def t.succ; self + 1; end
            (t..t.succ).to_a.size
        "#,
    );
}
#[test]
fn building_a_range_compares_its_endpoints() {
    // `range_init` compares the two endpoints with `<=>` unless one
    // is nil, whatever their classes, and rejects a nil answer. The
    // literal used to skip same-class endpoints, so a user-defined
    // `<=>` never ran and `Object.new..Object.new` was accepted.
    run_tests(&[
        r#"class CmpR
                 def initialize(n); @n = n; end
                 def <=>(o); $calls << @n; 0; end
                 def to_int; @n; end
               end
               $calls = []
               a = CmpR.new(1); b = CmpR.new(-2)
               r = (a..b)
               [$calls, "hello there"[a..b], $calls]"#,
        r#"((Object.new..Object.new) rescue [$!.class, $!.message])"#,
        r#"((1.."x") rescue [$!.class, $!.message])"#,
        // Nil ends skip the comparison, and the ordinary literals
        // still build.
        r#"[(1..), (..2), (1..5).to_a, ("a".."c").to_a, (1...1).to_a]"#,
        // Neither `#each` nor a blockless `#step` compares again.
        r#"class SuccR
                 def initialize(n); @n = n; end
                 def <=>(o); $c += 1; 1; end
               end
               $c = 0
               x = SuccR.new(1); y = SuccR.new(2)
               r = (x..y)
               [$c, ((r.each { |i| i }) rescue $!.class.to_s), $c]"#,
    ]);
}

/// `Range#to_s` (and `"#{range}"`) holds the begin's `#to_s`, a fresh
/// String, while the end's `#to_s` runs. A collection there used to
/// free it, and the result was read from the dead cell.
#[test]
fn to_s_keeps_begin_string_across_end_to_s() {
    run_test_once(
        r##"
            class ToSBegin
              def <=>(o) = 0
              def to_s = "beg" + "in" * 3
            end
            class ToSEnd
              def <=>(o) = 0
              def to_s
                GC.start
                $junk = Array.new(2000) { [_1] }
                "end"
              end
            end
            r = ToSBegin.new..ToSEnd.new
            x = ToSBegin.new...ToSEnd.new
            3.times.map { [r.to_s, "#{r}", x.to_s] }.uniq
            "##,
    );
}

/// `Range#size` counts from an Integer begin up to any Numeric end —
/// a Float in C doubles, anything else with its own arithmetic — and
/// answers `nil` rather than raising for an end that is no number
/// (#2606).
#[test]
fn size_with_a_non_integer_end() {
    run_test(
        r##"
        big = 2**70
        [
          (1..3.5), (1...3.0), (1...3.5), (5..3.0), (5...5.0), (5..5.0),
          (0..0.3), (0...0.3), (-3..-0.5), (-3...-1.0),
          (1..Float::INFINITY), (1...Float::INFINITY), (1..-Float::INFINITY),
          (big..big + 2.5), (1..big.to_f), (1...big.to_f), (big..1.0), (-big..0.5),
          (1..3.0000000000000004), (1...3.0000000000000004),
          (0..9007199254740992.0), (0...9007199254740992.0),
          (1..3r), (1...3r), (1...(7/2r)), (1..(7/2r)), (5..3r), (big..big + 5/2r),
          (1..10), (10..1), (1...1), (big..big), (-big..big), (1..), (big..),
        ].map { |r| [r.size, r.each.size] }
        "##,
    );
    run_test(
        r##"
        class SizeNum < Numeric
          def initialize(v); @v = v; end
          attr_reader :v
          def <=>(o); @v <=> (o.is_a?(SizeNum) ? o.v : o); end
          def coerce(o); [SizeNum.new(o), self]; end
          def -(o); SizeNum.new(@v - (o.is_a?(SizeNum) ? o.v : o)); end
          def +(o); SizeNum.new(@v + (o.is_a?(SizeNum) ? o.v : o)); end
          def div(o); @v.div(o.is_a?(SizeNum) ? o.v : o); end
        end
        class SizeCmp
          include Comparable
          def <=>(o); 0; end
          def coerce(o); [o, 1]; end
        end
        [(1..SizeNum.new(4)).size, (1...SizeNum.new(4)).size, (5..SizeNum.new(4)).size,
         (1..SizeCmp.new).size, (1...SizeCmp.new).size, ("a".."c").size, ("a"..).size]
        "##,
    );
    run_tests(&[
        r#"((10**400..Float::INFINITY).size rescue [$!.class, $!.message])"#,
        r#"((10**400..Float::INFINITY).step(1).size rescue [$!.class, $!.message])"#,
        r#"((1.0..2).size rescue [$!.class, $!.message])"#,
        r#"((1r..3.5).size rescue [$!.class, $!.message])"#,
        r#"((..1.5).size rescue [$!.class, $!.message])"#,
        r#"((nil..nil).size rescue [$!.class, $!.message])"#,
        r#"((Time.at(0)..).size rescue [$!.class, $!.message])"#,
    ]);
}

/// `Range#to_a` / `#entries` are Enumerable's after the endless check:
/// a subclass whose `each` yields several values at once gets them
/// packed into an Array (#2606).
#[test]
fn to_a_packs_the_values_of_a_subclass_each() {
    run_test(
        r##"
        class ToAMulti < Range
          def each; yield 1; yield 2, 3; yield; yield [4]; yield nil; end
        end
        class ToAPlain < Range; end
        [
          ToAMulti.new(1, 5).to_a, ToAMulti.new(1, 5).entries,
          (ToAMulti.new(1, nil).to_a rescue [$!.class, $!.message]),
          (ToAMulti.new(1, nil).entries rescue [$!.class, $!.message]),
          ToAPlain.new(1, 5).to_a, ToAPlain.new("a", "e", true).entries,
          (1..5).to_a, (1...5).entries, (:a..:c).to_a,
          ((1..).to_a rescue [$!.class, $!.message]),
          ((1.0..2).to_a rescue [$!.class, $!.message]),
          ((1..3).to_a(1) rescue [$!.class, $!.message]),
        ]
        "##,
    );
}

/// What every case below asks of a Range: the methods that are a walk of
/// `each` in CRuby (most of them Enumerable's) next to the ones that
/// answer from the endpoints whatever `each` is.
const EACH_USERS: &str = r##"
    def walk(r)
      [
        r.to_a, r.entries, r.map { |x| x }, r.collect { |x, y| [x, y] }, r.flat_map { |x| [x] },
        r.collect_concat { |x, y| [y] }, r.filter_map { |x| x }, r.first(2), r.first(5), r.last(2),
        r.zip(r), r.count { |x| x }, r.count { |x, y| y }, r.all? { |x, y| y }, r.all? { |x| x },
        r.reject { |x| false }, r.reject { |x, y| y }, r.select { |x| true }, r.min(2),
        (a = []; r.reverse_each { |x| a << x }; a), [*r], r.each_slice(2).to_a, r.inject { |a, b| [a, b] },
        r.include?(2), r.include?(8), r === 2, r.first, r.last, r.min, r.max, r.minmax, r.max(2), r.sum,
        r.size, r.count, r.step(2).to_a,
      ]
    end
    def safe
      yield
    rescue Exception => e
      [e.class, e.message]
    end
"##;

/// `to_a`, `map`, `flat_map`, `first(n)`, `last(n)`, `count { }`,
/// `all? { }`, `reject`, … walk `Range#each` as the program has it: the
/// builtin walks of the two endpoints stand for it only while it is the
/// builtin one (#2694). The redefinition comes after the methods, and the
/// test for "is it builtin", have been compiled.
#[test]
fn a_redefined_each_is_what_the_walking_methods_call() {
    run_test_once(
        &[
            EACH_USERS,
            r##"
        res = []
        r = (1..3)
        s = ("a".."c")
        x = nil
        40.times { x = [walk(r), walk(1...4), s.to_a, s.first(2), s.last(2), s.include?("b"), s.reject { false }] }
        res << x
        class Range
          alias_method :__builtin_each, :each
          def each; yield 7; yield 8, 9; end
        end
        40.times { x = [walk(r), walk(1...4), s.to_a, s.first(2), s.last(2), s.include?("b"), s.reject { false }] }
        res << x
        res << [(..5).last(2), (1..).first(2), safe { (1..).to_a }, ("aa".."cc").include?("bb"),
                safe { ("a"..."c").max }, ("a".."c").min(1), ("a".."c").max(1), (1.0..2.0).to_a,
                safe { (1.0..2.0).reject { false } }, (1..3).reject.size, (1..3).map.to_a,
                (1..3).each_with_index.to_a, (1..3).lazy.map { |v| v }.to_a]
        # The builtin one again, under its own name: not a redefinition.
        class Range
          alias_method :each, :__builtin_each
        end
        res << walk(r)
        # Wrapped: another method, although it answers the same.
        class Range
          def each(&b) = __builtin_each(&b)
        end
        res << walk(r)
        class Range
          alias_method :each, :__builtin_each
        end
        res << walk(r)
        res
        "##,
        ]
        .concat(),
    );
}

/// The same for an `each` that a module prepended to Range, or a
/// subclass, brings — and for a Range that has none at all.
#[test]
fn an_each_from_a_module_or_a_subclass_is_what_the_walking_methods_call() {
    run_test_once(
        &[
            EACH_USERS,
            r##"
        module EachPrepended
          def each; yield :m; yield :n, :o; end
        end
        class EachSub < Range
          def each; yield 7; yield 8, 9; end
        end
        class EachPlainSub < Range; end
        res = []
        r = (1..3)
        subs = [EachSub.new(1, 3), EachSub.new(1, 4, true), EachPlainSub.new(1, 3), EachPlainSub.new(1, 4, true)]
        strs = [EachSub.new("a", "c"), EachPlainSub.new("a", "c")]
        x = nil
        40.times do
          x = [walk(r)] + subs.map { |q| walk(q) } +
              strs.map { |q| [q.to_a, q.first(1), q.last(1), q.include?("b"), q.min(1), q.max(1), q.minmax,
                              (a = []; q.reverse_each { |v| a << v }; a), q.reject { false }] }
        end
        res << x
        res << safe { EachSub.new("a", "c", true).max } << EachPlainSub.new("a", "c", true).max
        Range.prepend(EachPrepended)
        res << safe { walk(r) }
        40.times { x = [r.to_a, r.map { |v| v }, r.first(2), r.last(2), r.count { |v| v }, r.reject { false }, r.zip(r)] }
        res << x << subs.map { |q| [q.to_a, q.map { |v| v }, q.first(2), q.last(2)] }
        EachPrepended.send(:remove_method, :each)
        res << walk(r) << subs.map { |q| walk(q) }
        class Range
          undef_method :each
        end
        res << [safe { r.to_a }, safe { r.map { |v| v } }, safe { r.first(2) }, safe { r.last(2) },
                safe { r.count { |v| v } }, safe { r.all? { |v| v } }, safe { r.reject { |v| v } },
                r.first, r.last, r.min, r.max, r.sum, r.size, r.count, r.include?(2)]
        res
        "##,
        ]
        .concat(),
    );
}

/// `Range#reject` is Enumerable's: a sized Enumerator without a block,
/// and `each`'s own refusal of a Range that cannot be walked. A String
/// Range answers `include?` by `String#upto`, and the maximum of an
/// exclusive non-numeric Range is the greatest of what `each` yields,
/// not the last.
#[test]
fn reject_include_and_max_of_a_walked_range() {
    run_test_with_prelude(
        r##"
        big = 2**64
        [
          (1..5), (1...5), (5..1), (1..1), (1...1), (big..big + 3), (1..3.5), ("a".."e"), ("a"..."e"),
          ("y".."ab"), (:a..:e), (1.0..3.0), (1r..3r), (..5), (1..), (nil..nil),
        ].map do |r|
          [
            safe { r.reject.size }, safe { r.reject.class },
            safe { r.end.nil? ? r.lazy.reject { |x| x.odd? }.first(2) : r.reject { |x| x.to_s.ord.odd? } },
            safe { r.end.nil? ? nil : r.reject { false } }, safe { r.end.nil? ? nil : r.reject { true } },
            safe { r.reject.with_index { |x, i| i == 0 }.first(2) unless r.end.nil? },
          ]
        end + [
          (1..10).reject { |x| break x if x == 4; x.odd? }, (1..4).reject(&:even?), (1...4).reject(&:odd?),
          ("a"..."ab").max, ("a"..."ab").to_a.last, ("a"..."a").max, (:a...:d).max,
          ("aa".."cc").include?("bb"), ("aa".."cc").include?("b"), ("aa"..."cc").include?("cc"),
          ("aa".."cc").member?("cc"), ("aa".."cc").include?(1), ("aa".."cc").include?(nil),
        ]
        "##,
        EACH_USERS,
    );
}

#[test]
fn map_and_collect_are_inherited_from_enumerable() {
    run_test_once(
        r#"
        r = (1..3)
        [:map, :collect].map do |name|
          m = r.method(name)
          u = Range.instance_method(name)
          [m.owner, u.owner, Range.instance_methods(false).include?(name),
           m.super_method, m.original_name, m.arity, u.parameters, u.source_location.nil?]
        end
        "#,
    );
}

// A warmed integer walk must still follow changes to both Range#each
// and the two independent method entries in Enumerable (#3253).
#[test]
fn map_and_collect_follow_enumerable_lookup_after_warmup() {
    run_test_once(
        r#"
        def mapping(r)
          [r.map { |a, b| [a, b] }, r.collect { |a| a }]
        end
        r = (1..3)
        160.times { mapping(r) }
        class Range
          def each(&block)
            yield block.arity, 8
          end
        end
        first = mapping(r)
        module Enumerable
          def map = :new_map
          def collect = :new_collect
        end
        [first, mapping(r)]
        "#,
    );
}

#[test]
fn map_does_not_call_public_append_or_query_the_endpoint_type() {
    run_test_once(
        r#"
        class Array
          def <<(*) = raise("unexpected append")
        end
        class Integer
          def is_a?(*) = raise("unexpected type check")
        end
        (2..4).map { |i| i + 1 }
        "#,
    );
}

#[test]
fn map_and_collect_after_integer_warmup() {
    run_test_once(
        r#"
        def mapping(r)
          [r.map { |x| x * 2 }, r.collect { |*x| x }]
        end
        r = (1..4)
        160.times { mapping(r) }
        n = 2**62 - 2
        class PairRange < Range
          def each
            yield 9, 8
            yield 7
          end
        end
        [mapping(r), mapping(n..(n + 3)), mapping((-n)...(-n + 2)),
         mapping(5...5), mapping("a".."b"), mapping(PairRange.new(1, 2)),
         (2..).map { |x| break x if x == 6 }, (1..9).collect { |x| break x if x == 3 },
         [r.map, r.collect].map { |e| [e.inspect, e.size, e.to_a] }]
        "#,
    );
}

#[test]
fn each_enumerator_size_of_a_range_that_cannot_be_iterated() {
    // #2675: `range_enum_size` is `Range#size`, with its TypeError.
    run_test(
        r##"
        res = []
        [(1.0..2), (1..2.5), ("a".."c"), (1..), (..1), (1...2.5), (3..1), (1..2r)].each do |r|
          %i[each map collect flat_map collect_concat select each_slice].each do |m|
            args = m == :each_slice ? [2] : []
            res << (r.send(m, *args).size rescue [$!.class, $!.message])
          end
        end
        res
        "##,
    );
}

#[test]
fn reverse_each_enumerator_is_made_before_the_range_is_checked() {
    // A Range that cannot be walked backwards raises when the Enumerator
    // is sized or iterated (`range_reverse_size`), not when it is made;
    // an Integer begin with a Rational end is counted.
    run_test(
        r##"
        res = []
        [(1..3), (1...3), (3..1), (1..2.5), (1..2r), (1...2r), (1.0..2), (..3), (..2.5), (..2r),
         (1..), (nil..nil), ("a".."c"), (.."c"), (1..-Float::INFINITY)].each do |r|
          e = r.reverse_each
          res << e.class << (e.size rescue [$!.class, $!.message]) << (e.first(2) rescue [$!.class, $!.message])
        end
        res
        "##,
    );
}
