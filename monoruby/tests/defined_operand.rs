//! What `defined?` answers for an operand with other expressions in it: the
//! kind of the whole operand, or `nil` when a part it looks at is undefined
//! (#3135).

extern crate monoruby;
use monoruby::tests::*;

/// `defined?` of each of *exprs* where `super` and a block are there, and
/// where they are not.
fn in_methods(exprs: &[&str]) {
    let tests: Vec<String> = exprs
        .iter()
        .map(|e| {
            format!(
                r##"
        a = Class.new {{ def m(*) = 1 }}
        b = Class.new(a) do
          class_variable_set(:@@cv, 1)
          def foo(*, **) = 1
          class_eval "def m(*) = defined?({e}); def n(*) = defined?({e})"
        end
        o = b.new
        [o.m, o.m {{ [1] }}, o.n, o.n {{ [1] }}]
        "##
            )
        })
        .collect();
    run_tests(&tests);
}

#[test]
fn super_and_yield_in_an_operand() {
    in_methods(&[
        "[super]",
        "[[super]]",
        "{a: super}",
        "[yield]",
        "foo(super)",
        "foo(yield)",
        "self.foo(yield)",
        "(super)",
        "(yield)",
        "[super, zork]",
        "[zork, super]",
        "[zork, yield]",
        "1 + super",
        "foo[super]",
        "[*super]",
        "super {}",
        "foo(k: super)",
        "foo(**yield)",
    ]);
}

#[test]
fn class_variable_in_an_operand() {
    run_tests(&[
        "class DoCv; @@cv = 1; def t = [defined?(@@cv), defined?([@@cv]), defined?((@@cv)), defined?(p(@@cv)), defined?([zork, @@cv])]; end; DoCv.new.t",
        "class DoNoCv; def t = [defined?(@@cv), defined?([@@cv]), defined?(p(@@cv)), defined?([@@cv, 1])]; end; DoNoCv.new.t",
    ]);
}

/// Keyword arguments are looked at like the others.
#[test]
fn keyword_arguments() {
    run_tests(&[
        "x = 1; [defined?(p(k: x)), defined?(p(k: zork)), defined?(p(k: 1, j: zork)), defined?(p(1, zork => 1))]",
        "h = {}; [defined?(p(**h)), defined?(p(**zork)), defined?([1].at(k: zork)), defined?(h[k: zork]), defined?(p(k: p(k: zork)))]",
        "[defined?(p(k: Zork)), defined?(p(k: @zork)), defined?(p(k: $zork)), defined?(p(k: Object))]",
    ]);
}

/// Operands that are never looked into.
#[test]
fn unchecked_operands() {
    run_tests(&[
        "[defined?((zork; 1)), defined?((1; zork)), defined?([(zork; 1)]), defined?(p((1; zork))), defined?((zork))]",
        "[defined?(begin; zork; 1; end), defined?(begin; zork; rescue; 1; end), defined?(begin; zork; ensure; 1; end)]",
        "[defined?(-> { zork }), defined?([-> {}]), defined?(p(-> {})), defined?(-> {}.call)]",
        "[defined?(p { zork }), defined?(zork { 1 }), defined?([1].zork { 1 }), defined?(p(zork {})), defined?([1].map(&:zork))]",
    ]);
}

/// An assignment in the operand declares its variable, for a block as well.
#[test]
fn variables_declared_in_an_operand() {
    run_tests(&[
        "r = defined?((a = 1; b = 2)); [1].each { a = 3; b = 4 }; [r, a, b]",
        "r = defined?([a = 1, {k: b = 1}]); [1].each { a = 3; b = 4 }; [r, a, b]",
        "r = defined?(p(a = 1, k: b = 1)); [1].each { a = 3; b = 4 }; [r, a, b]",
        "r = defined?([1].at(a = b = 1)); [1].each { a = 3; b = 4 }; [r, a, b]",
        "r = defined?(begin; a = 1; rescue; b = 2; ensure; c = 3; end); [1].each { a = 3; b = 4; c = 5 }; [r, a, b, c]",
        "r = defined?(-(a = 1)); r2 = defined?((b = 1) + 1); r3 = defined?((c = 1 if r)); [1].each { a = 3; b = 4; c = 5 }; [r, r2, r3, a, b, c]",
    ]);
}
