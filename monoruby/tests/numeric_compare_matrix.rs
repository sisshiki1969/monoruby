//! Every Integer / Float pairing through every comparison path.
//!
//! The VM operators (`cmp_values!`, `eq_values_pure`, `===`), the `case`
//! dispatch on literals and the builtins `Integer#==` / `#<=>` and
//! `Float#<=>` all answer from one helper (`executor::op::num_cmp`), so
//! this walks Fixnum, BigInt and Float operands on both sides, with NaN
//! and the infinities, through each of them.

use monoruby::tests::*;

const VALUES: &str = r#"
  vals = [3, -3, 2**70, -(2**70), 3.0, 2.5, 2.0**70, -(2.0**70),
          Float::NAN, Float::INFINITY, -Float::INFINITY]
"#;

#[test]
fn numeric_compare_operators() {
    run_test(&format!(
        r#"{VALUES}
        vals.product(vals).map do |a, b|
          [a == b, a != b, a <=> b, a < b, a <= b, a > b, a >= b, a === b]
        end
        "#
    ));
}

#[test]
fn numeric_compare_builtins_by_send() {
    run_test(&format!(
        r#"{VALUES}
        vals.product(vals).map do |a, b|
          [a.send(:==, b), a.send(:<=>, b), a.public_send(:===, b),
           a.method(:<=>).call(b), a.eql?(b), [a].include?(b)]
        end
        "#
    ));
}

#[test]
fn numeric_compare_case_literals() {
    run_test(&format!(
        r#"{VALUES}
        vals.map do |v|
          case v
          when 3 then :three
          when 2.5 then :two_and_half
          when 1180591620717411303424 then :big
          when -3 then :minus_three
          else :other
          end
        end
        "#
    ));
}

#[test]
fn numeric_compare_coerce_and_errors() {
    run_test_once(
        r#"
        class C
          def coerce(o) = [o, 3]
        end
        t = ->(&b) { begin; b.call; rescue Exception => e; [e.class.to_s, e.message]; end }
        [
          3 <=> C.new, 3 < C.new, 2**70 > C.new, 2.5 <= C.new, 3.0 == C.new,
          3 <=> "a", 2.5 <=> nil, 2**70 == :x,
          t.() { 3 < "a" }, t.() { 2**70 >= nil }, t.() { 1.5 > Object.new },
        ]
        "#,
    );
}
