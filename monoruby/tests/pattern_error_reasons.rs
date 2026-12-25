//! #3091: a `case` / `in` with one clause and `=>` say why the pattern did
//! not match (`1: String === 1 does not return true`), and which key was
//! missing.

use monoruby::tests::*;

const PRELUDE: &str = r##"
def m
  [:ok, yield]
rescue NoMatchingPatternKeyError => e
  [e.class, e.message, e.matchee, e.key]
rescue Exception => e
  [e.class, e.message]
end
Pt = Struct.new(:x,:y); module Q; R=5; end
class ND; def inspect = "ND"; end
class BD; def deconstruct = 1; def deconstruct_keys(k) = 1; def inspect = "BD"; end
class CM; def self.const_missing(n) = 7; def self.t(v) = (case v; in ZZ; 1; end); end
@iv=6; $gv=7; class Object; @@cv=8; end rescue 0
VALUES = [1, "é", nil, [1, 2], [1, [2]], [], {}, {a: 1}, {a: 1, b: {d: 2}}, Pt[1, 2], ND.new, BD.new]

# Every pattern of `srcs`, one a line, against every value: alone in a
# `case`, and after `=>`; with an `else` and after `in` it raises nothing.
def reasons(srcs)
  srcs.lines.map(&:strip).reject(&:empty?).map { |s|
    guard = / (if|unless) /.match?(s)
    f = [eval("v = 5; ->(q){ case q; in #{s}; 1; end }")]
    f << eval("v = 5; ->(q){ q => #{s}; 1 }") unless guard
    quiet = eval("v = 5; ->(q){ case q; in #{s}; 1; else 2; end }")
    [s, VALUES.map { |q|
      m{quiet.(q)}
      f.map { |g| m{g.(q)}.inspect.gsub(/#<Proc:.*?>/, "PROC").gsub(/0x\h+/, "XX") }.uniq }]
  }
end
"##;

fn check(patterns: &str) {
    run_test_with_prelude_rounds(&format!("reasons(<<'SRC')\n{patterns}\nSRC\n"), PRELUDE, 3);
}

#[test]
fn value_patterns() {
    check(
        r##"
        0
        String
        1..3
        1.0..
        /a/
        "a#{v}"
        :a
        nil
        true
        2r
        3i
        %w[a b]
        %i[a b]
        ->(x){ x == 77 }
        Q::R
        ::String
        "abc"
        'a'..'c'
        ^v
        ^@iv
        ^$gv
        ^(1 + 100)
        ^(1..1)
        "##,
    );
}

#[test]
fn array_find_and_struct_patterns() {
    check(
        r##"
        []
        [a]
        [a,b,c]
        [a,*]
        [1,*r]
        [1,*,2]
        [*,9]
        [Integer,[String]]
        [Integer=>a, 3]
        [*,7,*]
        [*,7,8,9,10,11,*]
        [*a,Integer=>x,String,*b]
        Pt[]
        Pt[1,2]
        Pt(x:)
        Pt(x: 3)
        Pt(z:)
        "##,
    );
}

#[test]
fn hash_patterns() {
    check(
        r##"
        {}
        {a:}
        {a: 1}
        {a: 2}
        {a: 1, **nil}
        {a: Integer, **r}
        {a: 1, b: 3}
        {a:, b: {c:}}
        {a:, b: {c: 9}}
        {"q r": 1}
        "##,
    );
}

#[test]
fn alternatives_and_guards() {
    check(
        r##"
        1|String|nil
        {z: 1}|[Integer]
        [1,3]|{z: 1}
        String|{z: 1}|Pt
        [x,x2] if x2==9
        x unless true
        x if false
        {a:} if a==9
        [{a:},*]
        [1|7,*]
        [*,{z: Integer},*]
        [*,1|7,*] if false
        "##,
    );
}

/// A pattern in an expression inside a pattern keeps its reason to itself.
#[test]
fn patterns_inside_patterns() {
    run_test_with_prelude(
        r##"
        [m{ case 1; in ^((2 in {a:}) ? 1 : 2); end },
         m{ case 1; in ^((begin; 2 => {a:}; rescue; 4; end)); end },
         m{ 1 => ^(case 5; in 5; 6; end) },
         m{ case {a: 1}; in {a:} if ({b: 1} in {c:}); end },
         m{ BasicObject.new => 1 }.first, m{ CM.t(1) }]
        "##,
        PRELUDE,
    );
}

/// The same from compiled code.
#[test]
fn a_hot_match_that_fails() {
    run_test_with_prelude(
        r##"
        def positive(x) = (case x; in {a: Integer => i} if i > 0; i; end)
        def pair(x) = (x => [Integer, String]; 1)
        200.times { positive({a: 1}); pair([1, "a"]) }
        [m{positive({a: 0})}, m{positive({a: "x"})}, m{positive({})}, m{positive(3)},
         m{pair([1, 2])}, m{pair([1])}, m{pair(nil)}]
        "##,
        PRELUDE,
    );
}
