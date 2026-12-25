//! Pattern matching: the constants the lowered code uses are the top-level
//! ones, and a pattern in parentheses.

extern crate monoruby;
use monoruby::tests::*;

/// A module's own `Hash`, `Array`, `Regexp`, `Kernel`, … are not what a
/// pattern in it tests with (#3100).
#[test]
fn own_constants_of_the_core_names() {
    run_test_with_prelude(
        r##"
        %i[hash array none one deconstruct find named_captures].map do |m|
          PatOwnNames.send(m)
        rescue StandardError => e
          [e.class, e.message]
        end
        "##,
        r#"
        module PatOwnNames
          class Hash; end
          class Array; end
          class NoMatchingPatternError; end
          class TypeError; end
          class Regexp; end
          class Kernel; end
          def self.hash = [({a: 1} in {a:}), a]
          def self.array = [([1] in [b]), b]
          def self.none = (case 3; in 4 then 1; in 5 then 2; end)
          def self.one = (3 => 4)
          def self.deconstruct = (o = Object.new; def o.deconstruct = 3; o in [1])
          def self.find = ([1, 2, 3] in [*, 2, *])
          def self.named_captures = (/(?<x>b)/ =~ "abc"; x)
        end
        "#,
    );
}

/// Where `Kernel#raise` is not there or is another method.
#[test]
fn no_match_without_kernel_raise() {
    run_test_with_prelude(
        r##"
        [[bare.new, :none], [bare.new, :array], [bare.new, :hash], [own.new, :none]].map do |o, m|
          o.__send__(m)
        rescue StandardError => e
          [e.class, e.message]
        end
        "##,
        r#"
        bare = Class.new(BasicObject) do
          def none = (case 1; in 2; in 3; end)
          def array = ([1] in [a])
          def hash = ({a: 1} in {a: 1})
        end
        own = Class.new do
          def raise(*) = :mine
          def none = (case 1; in 2; in 3; end)
        end
        "#,
    );
}

/// `(pattern)`, on its own and inside every other pattern (#3101).
#[test]
fn parentheses() {
    run_tests(&[
        "case 3; in (1|3) then 1; end",
        "case 3; in (Integer => a) then a; end",
        "case [1, [2, 3]]; in [(0|1) => a, ([b, c])] then [a, b, c]; end",
        "case {a: 5}; in {a: (Integer | Float) => x} then x; end",
        "case 9; in ((1|2)|(8|9)) then :y; end",
        "(5 => (Integer => z)); z",
        "begin; 5 => (1|2); rescue NoMatchingPatternError => e; e.message; end",
        "case 5; in (1..3) | (4..6) => q then q; end",
        "case 5; in (Integer => n) if n > 6 then 1; in (^(2+3)) then 2; end",
        "case [1, 2, 3]; in [*, (2) => a, *b] then [a, b]; end",
        "case nil; in (nil) then 1; end",
        "case {n: 1}; in ({n: Integer => n}) then n; end",
        "(5 in (a)) && a",
        "begin; [5] => [(String)]; rescue NoMatchingPatternError => e; e.message; end",
    ]);
}
