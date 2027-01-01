//! What a block that runs in line exchanges with the loop around its
//! `yield` (#3377): its positionals arrive in the registers the yield
//! has them in (`JitContext::yield_entry_regs`), the locals of the
//! frames around it are read into and written from pool registers
//! (`load_dynvar_resident`, `store_dynvar`), and a value the yield drops
//! is not loaded.

use monoruby::tests::*;

#[test]
fn argument_in_a_register() {
    // The counter of each iterator reaches the block in its register;
    // the block reads it at once, later, in a second basic block, or
    // never.
    run_test(
        r#"
        def t1(n); s = 0; n.times { |i| s += i }; s; end
        def t2(n); s = 0; 1.step(n, 2) { |i| s += i }; s; end
        def t3(a, n); s = 0; 0.upto(n) { |i| s += a[i] }; s; end
        def t4(a, n); s = 0; (0...n).each { |i| s += a[i] * i }; s; end
        def t5(a); s = 0; a.each { |x| s += x }; s; end
        def t6(a); s = 0; a.each_with_index { |x, i| s += x * i }; s; end
        def t7(a); a.map { |x| x + 1 }; end
        def t8(n); s = 0; n.times { |i| s += 2 }; s; end
        def t9(n); s = 0; n.times { |i| s += 1; s -= i if s.odd? }; s; end
        def t10(n); r = []; n.downto(1) { |i| r << i }; r; end
        def t11(a); a.inject { |x, y| x * 3 + y }; end
        a = Array.new(30) { |i| i * 3 }
        r = nil
        40.times do
          r = [t1(30), t2(59), t3(a, 29), t4(a, 30), t5(a), t6(a), t7(a), t8(9), t9(30), t10(5), t11(a)]
        end
        r
        "#,
    );
}

#[test]
fn argument_reassigned_and_handed_on() {
    // The parameter is written in the block, handed to a block of the
    // block's own, and yielded twice by the iterator.
    run_test(
        r#"
        def twice(x)
          yield x, x
          yield x + 1, x
        end
        def t1(n); s = 0; n.times { |i| i = i * 2; s += i }; s; end
        def t2(n); s = 0; n.times { |i| 3.times { |j| s += i * j } }; s; end
        def t3(n); s = 0; n.times { |i| twice(i) { |a, b| s += a * 10 + b } }; s; end
        def t4(n); s = 0; n.times { |i| i += 1 while i < 5; s += i }; s; end
        r = nil
        40.times { r = [t1(20), t2(12), t3(15), t4(9)] }
        r
        "#,
    );
}

#[test]
fn argument_in_a_register_is_an_object() {
    // The register holds the only reference the block's frame has.
    run_test(
        r#"
        def t1(a); r = +""; a.each { |x| r << x }; r; end
        def t2(a); r = []; a.each_with_index { |x, i| r << x * (i % 3) }; r; end
        def t3(a); last = nil; a.each { |x| last = x }; last; end
        a = %w[ab cd ef gh ij]
        r = nil
        40.times { r = [t1(a), t2(a), t3(a)] }
        r
        "#,
    );
}

#[test]
fn argument_across_the_ivar_table_check() {
    // The block reads an instance variable that lives in the heap table
    // of an object made before its class had any, so the block's entry
    // extends the table with a call: the registers its parameters are in
    // survive it.
    run_test(
        r#"
        c = Class.new do
          def fill
            @a = 1; @b = 2; @c = 3; @d = 4; @e = 5; @f = 6; @g = 7; @h = 8; @i = 9; @j = 10
            self
          end
          def run(n)
            s = 0
            n.times { |i| s += i; s += 100 if @j }
            s
          end
          def run2(a)
            s = 0
            a.each_with_index { |x, i| s += x * i; s += 100 if @i }
            s
          end
        end
        # No table: the class has no instance variable yet.
        old = Array.new(160) { c.allocate }
        c.new.fill
        a = [3, 1, 4, 1, 5, 9, 2, 6]
        res = []
        old.each_slice(2) { |x, y| res << x.run(7) << y.run2(a) << x.run(7) }
        res << c.new.fill.run(7)
        res.uniq
        "#,
    );
}

#[test]
fn block_leaves_with_its_parameter_in_a_register() {
    // The block is left for the interpreter, or by an exception, while
    // the window slot of its parameter was never written.
    run_test(
        r#"
        # An overflow before anything happened: the yield is done again.
        def t1(n, s); n.times { |i| s += i }; s; end
        # After a side effect: the window becomes a frame, and the
        # interpreter reads the parameter from it.
        def t2(n, s); a = []; n.times { |i| a << i; s += i; a << i }; [s, a]; end
        def t3(a); s = 0; a.each { |x| s += x.size + 1 }; s; end
        def t4(n); s = 0; n.times { |i| s += 10 / (3 - i) }; s; rescue ZeroDivisionError => e; [s, e.message]; end
        def t5(n); s = 0; n.times { |i| break if i == 5; s += i }; s; end
        def t6(n); s = 0; n.times { |i| next if i.odd?; s += i }; s; end
        def t7(n); n.times { |i| return i * 2 if i == 3 }; nil; end
        res = []
        30.times do
          res << t1(9, 1) << t2(4, 1) << t3(%w[a bc def]) << t4(3) << t5(9) << t6(9) << t7(9)
        end
        res << t1(9, 2**62 - 5) << t2(4, 2**62 - 2) << t3(["a", [1, 2], "def"]) << t4(9)
        30.times { res << t1(9, 1) << t2(4, 1) }
        res.uniq
        "#,
    );
}

#[test]
fn outer_locals_through_registers() {
    // More locals of the frame around than the pool has registers, a
    // local stored from the register its value was computed in, stored
    // twice, and read back by the method after the loop.
    run_test(
        r#"
        def t1(n)
          a = 1; b = 2; c = 3; d = 4; e = 5; s = 0
          n.times { |i| s = s + a + b + c + d + e + i; a += 1; e = i }
          [a, b, c, d, e, s]
        end
        def t2(n)
          lo = nil; hi = nil; cnt = 0
          n.times do |i|
            lo = i if lo.nil? || i < lo
            hi = i
            cnt += 1
            cnt += 1 if i % 3 == 0
          end
          [lo, hi, cnt]
        end
        def t3(n)
          x = 0; y = 0
          n.times { |i| x, y = y + i, x }
          [x, y]
        end
        def t4(n)
          f = 0.5; s = 0; t = "a"
          n.times { |i| f += i * 0.25; s += i; t = t + "b" if i < 3 }
          [f, s, t]
        end
        r = nil
        40.times { r = [t1(20), t2(20), t3(21), t4(20)] }
        r
        "#,
    );
}

#[test]
fn outer_locals_of_two_frames() {
    // The block reads the locals of the block around it and of the
    // method, and a block the method keeps as a Proc reads them too.
    run_test(
        r#"
        def t1(n)
          s = 0; k = 3
          n.times do |i|
            m = i * k
            4.times { |j| s += m + j + k }
            k += 1 if i == 2
          end
          [s, k]
        end
        def t2(n)
          s = 0
          add = proc { |x| s += x }
          n.times { |i| s += i; add.call(100) if i == 4 }
          [s, add.call(0)]
        end
        def t3(n)
          s = 0
          b = nil
          n.times { |i| s += i; b = binding if i == 4; s += 1 }
          [s, b.local_variable_get(:s), b.local_variable_get(:i)]
        end
        r = nil
        40.times { r = [t1(6), t2(9), t3(9)] }
        r
        "#,
    );
}

#[test]
fn value_of_the_block_used_and_unused() {
    // An iterator that drops the block's value, and ones that use it.
    run_test(
        r#"
        def drop(n); i = 0; while i < n; yield i; i += 1; end; n; end
        def keep(n); i = 0; r = 0; while i < n; r += yield(i); i += 1; end; r; end
        def last(n); i = 0; r = nil; while i < n; r = yield(i); i += 1; end; r; end
        def t1(n); s = 0; drop(n) { |i| s += i }; s; end
        def t2(n); keep(n) { |i| i * 2 }; end
        def t3(n); last(n) { |i| i.to_s }; end
        def t4(n); s = 0.0; drop(n) { |i| s += i * 0.5 }; s; end
        def t5(n); a = []; drop(n) { |i| a << [i] }; a; end
        r = nil
        40.times { r = [t1(20), t2(20), t3(20), t4(20), t5(3)] }
        r
        "#,
    );
}
