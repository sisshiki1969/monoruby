//! The class of a local of a frame around a block that runs in line
//! (#3377): a load in the block takes the class the owner's state has
//! for the local (`AbstractState::outer_stable_class`), and a store in
//! the block leaves the class of the stored value there
//! (`type_outer_slot`), so `s += i` adds without a guard on `s` in every
//! trip. Here: every way the local can come to hold something else.

use monoruby::tests::*;

#[test]
fn accumulators() {
    run_test(
        r#"
        def t1(n); s = 0; n.times { |i| s += i }; s; end
        def t2(n); s = 0; 1.step(n, 2) { |i| s += i }; s; end
        def t3(a); s = 0; a.each { |x| s += x }; s; end
        def t4(a); s = 0; a.each_with_index { |x, i| s += x * i }; s; end
        def t5(n); s = n * 0.5; n.times { |i| s += 1.5 }; s; end
        def t6(n); s = 0; t = 0; n.times { |i| s += i; t += s }; [s, t]; end
        def t7(n); s = 0; n.times { |i| n.times { |j| s += i * j } }; s; end
        def t8(n); k = n + 1; s = 0; n.times { |i| s += k }; s; end
        def t9(n); s = 0; n.times { |i| s = s + i; s = s - 1 }; s; end
        a = Array.new(30) { |i| i * 3 }
        r = nil
        40.times { r = [t1(30), t2(59), t3(a), t4(a), t5(9), t6(20), t7(9), t8(12), t9(30)] }
        r
        "#,
    );
}

#[test]
fn the_class_changes_in_the_block() {
    // An Integer that becomes a Float, a Bignum, nil, and an Integer
    // again; in the first trip, in the middle, in the last.
    run_test(
        r#"
        def t1(a); s = 0; a.each { |x| s += x }; s; end
        def t2(n, at); s = 0; n.times { |i| s = nil if i == at; s = 0 if s.nil?; s += i }; s; end
        def t3(n, at); s = 0; n.times { |i| s += i; s = s.to_f if i == at }; s; end
        def t4(n); s = (1 << 62) - 20; n.times { |i| s += i }; s; end
        def t5(n, at); s = 0; n.times { |i| s += i; s = "x" if i == at; s = s.size if i == at }; s; end
        def t6(n, at); s = 0.5; n.times { |i| s += 1.5; s = 2 if i == at }; s; end
        ints = Array.new(30) { |i| i }
        mixed = ints + [2.5] + ints
        r = nil
        40.times do
          r = [
            t1(ints), t2(30, 99), t3(30, 99), t4(3), t5(30, 99), t6(30, 99),
          ]
        end
        r + [t1(mixed), t1([0.5] + ints), t1(ints + [1 << 70]),
             t2(30, 0), t2(30, 15), t2(30, 29),
             t3(30, 0), t3(30, 15), t3(30, 29),
             t4(30), t5(30, 0), t5(30, 15), t5(30, 29), t6(30, 0), t6(30, 15), t6(30, 29)]
        "#,
    );
}

#[test]
fn a_block_outside_the_unit_assigns_it() {
    // After a store the block made, a block that runs as a unit of its
    // own stores something else: its home chain is the block in line and
    // the method around it.
    run_test(
        r#"
        def g; yield; end
        def t1(n, at); s = 0; n.times { |i| s += i; catch(:x) { s = 1.5 if i == at }; s += 1 }; s; end
        def t2(n, at); s = 0; n.times { |i| s += i; "a".gsub(/a/) { s = nil if i == at; "" }; s = 0 if s.nil?; s += 1 }; s; end
        def t3(n, at); s = 0; n.times { |i| s += i; send(:g) { s = 2.5 if i == at }; s += 1 }; s; end
        def t4(n, at); s = 0; n.times { |i| s += i; catch(:x) { catch(:y) { s = 1.5 if i == at } }; s += 1 }; s; end
        def t5(n, at); k = n + 1; catch(:x) { k = 1.5 if n == at }; s = 0; n.times { |i| s += k }; s; end
        def t6(n, at); k = n + 1; s = 0; n.times { |i| catch(:x) { k = 1.5 if i == at }; s += k }; s; end
        r = nil
        40.times { r = [t1(30, 99), t2(30, 99), t3(30, 99), t4(30, 99), t5(30, 99), t6(30, 99)] }
        r + [t1(30, 0), t1(30, 15), t1(30, 29), t2(30, 0), t2(30, 15), t2(30, 29),
             t3(30, 0), t3(30, 15), t3(30, 29), t4(30, 15), t5(30, 30), t6(30, 0), t6(30, 15), t6(30, 29)]
        "#,
    );
}

#[test]
fn a_binding_or_a_proc_assigns_it() {
    run_test(
        r#"
        def t1(n, at); s = 0; n.times { |i| s += i; binding.local_variable_set(:s, 1.5) if i == at; s += 1 }; s; end
        def t2(n, at); k = n + 1; s = 0; n.times { |i| binding.local_variable_set(:k, 0.5) if i == at; s += k }; s; end
        def t3(n, at); s = 0; pr = nil; n.times { |i| s += i; pr = proc { s = 2.5 } if i == at; pr.call if i == at; s += 1 }; s; end
        def t4(n, at); s = 0; n.times { |i| s += i; eval("s = 3.5") if i == at; s += 1 }; s; end
        r = nil
        40.times { r = [t1(30, 99), t2(30, 99), t3(30, 99), t4(30, 99)] }
        r + [t1(30, 0), t1(30, 15), t1(30, 29), t2(30, 0), t2(30, 15), t2(30, 29),
             t3(30, 15), t3(30, 29), t4(30, 0), t4(30, 15), t4(30, 29)]
        "#,
    );
}

#[test]
fn the_block_is_left_early() {
    // `break`, `next`, a non-local `return` and an exception, each right
    // after a store that changed the class.
    run_test(
        r#"
        def t1(n, at); s = 0; n.times { |i| s += i; (s = 1.5; break) if i == at }; s + 1; end
        def t2(n, at); s = 0; n.times { |i| (s = 1.5; next) if i == at; s = s.to_i; s += i }; s + 1; end
        def t3(n, at); s = 0; n.times { |i| s += i; (s = 1.5; return s + 1) if i == at }; s + 2; end
        def t4(n, at)
          s = 0
          begin
            n.times { |i| s += i; (s = 1.5; raise "x") if i == at }
          rescue
            s += 10
          end
          s + 1
        end
        r = nil
        40.times { r = [t1(30, 99), t2(30, 99), t3(30, 99), t4(30, 99)] }
        r + [t1(30, 0), t1(30, 15), t1(30, 29), t2(30, 0), t2(30, 15), t2(30, 29),
             t3(30, 0), t3(30, 15), t3(30, 29), t4(30, 0), t4(30, 15), t4(30, 29)]
        "#,
    );
}

#[test]
fn two_frames_out() {
    // The local is two frames out, and the block in between stores too.
    run_test(
        r#"
        def t1(n, at); s = 0; n.times { |i| n.times { |j| s += j }; s = 0.5 if i == at; s = s.to_i }; s; end
        def t2(n, at); s = 0; n.times { |i| n.times { |j| s += j; s = 1.5 if i == at && j == 2; s = s.to_i } }; s; end
        def t3(n, at); s = 0; n.times { |i| n.times { |j| s += j; catch(:x) { s = 1.5 if i == at && j == 2 }; s = s.to_i } }; s; end
        r = nil
        40.times { r = [t1(9, 99), t2(9, 99), t3(9, 99)] }
        r + [t1(9, 0), t1(9, 4), t1(9, 8), t2(9, 0), t2(9, 4), t2(9, 8), t3(9, 0), t3(9, 4), t3(9, 8)]
        "#,
    );
}
