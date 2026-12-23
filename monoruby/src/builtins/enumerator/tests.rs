use crate::tests::*;

#[test]
fn enumerator1() {
    run_test(
        r##"
            a = Enumerator.new do |y|
                3.times do |i|
                    y << i
                end
            end
            [a.next, a.peek, a.peek, a.next, a.peek, a.next]
            "##,
    );
}

#[test]
fn with_index_direct_sources() {
    // `Array#each`, `Array#map` / `#collect` and an arithmetic
    // sequence are called directly by the Ruby half (#2020): what
    // they answer, the offset, and the ways out of the block.
    run_test(
        r#"
            a = [10, 20, 30]
            r = []
            x = a.each.with_index { |v, i| r << [v, i] }
            y = a.each.with_index(5) { |v, i| r << [v, i] }
            z = a.each.each_with_index { |v, i| r << [v, i] }
            [x.equal?(a), y.equal?(a), z.equal?(a), r]
            "#,
    );
    run_test(
        r#"
            a = [10, 20, 30]
            [a.map.with_index(1) { |v, i| v * i }, a.collect.with_index { |v, i| [v, i] },
             a.map.each_with_index { |v, i| v + i }, a.map.with_index(&:+)]
            "#,
    );
    run_test(
        r#"
            r = []
            w = 1.step(10, 3).with_index { |v, i| r << [v, i] }
            x = 1.step(10, 3).each_with_index { |v, i| r << [v, i] }
            y = (1..10).step(3).with_index(1) { |v, i| r << [v, i] }
            z = 1.0.step(2.0, 0.5).with_index { |v, i| r << [v, i] }
            1.step(by: 2).with_index { |v, i| r << [v, i]; break if i == 2 }
            [w, x, y, z, r]
            "#,
    );
    run_test(
        r#"
            a = [10, 20, 30]
            m = []
            [a.each.with_object(m) { |v, o| o << v }.equal?(m), a.map.with_object([]) { |v, o| o << v * 2 },
             a.each.each_with_object([]) { |v, o| o << v }, 1.step(7, 3).with_object([]) { |v, o| o << v }, m]
            "#,
    );
    // The offset: nil is 0, a Float truncates, anything else is
    // `#to_int`, and the count runs on into Bignums.
    run_test(
        r#"
            a = [10, 20]
            o = Object.new
            def o.to_int = 7
            [a.map.with_index(nil) { |v, i| i }, a.map.with_index(2.9) { |v, i| i },
             a.map.with_index(o) { |v, i| i }, a.map.with_index(2**64) { |v, i| i },
             a.map.with_index(4611686018427387903) { |v, i| i }]
            "#,
    );
    run_test_error(r#"[1, 2].map.with_index("x") { |v, i| i }"#);
    run_test_error(r#"[1, 2].each.with_index(1, 2) { }"#);
    run_test_error(r#"[1, 2].each.each_with_index(1) { }"#);
    run_test_error(r#"[1, 2].each.with_object { }"#);
    // `break`, `next`, `return` and an exception leave as they do
    // from the block of any iterator.
    run_test(
        r#"
            def m(a) = a.each.with_index { |v, i| return [v, i] if i == 2 }
            a = [10, 20, 30]
            [a.each.with_index { |v, i| break v * 2 if i == 1 },
             a.map.with_index { |v, i| next 0 if i == 1; v },
             m(a),
             (a.each.with_index { |v, i| raise "boom#{i}" if i == 1 } rescue $!.message),
             1.step(10, 3).with_index { |v, i| break [v, i] if i == 1 }]
            "#,
    );
    // Block shapes: one parameter, a rest, more than two, a lambda.
    run_test(
        r#"
            a = [[1, 2], [3, 4]]
            r = []
            a.each.with_index { |v| r << v }
            a.each.with_index { |*v| r << v }
            a.each.with_index { |v, i, j| r << [v, i, j] }
            a.each.with_index { |(x, y), i| r << [x, y, i] }
            a.each.with_index { |v, i| r << v.equal?(a[i]) }
            r << a.map.with_index(&->(v, i) { [v, i] })
            r << (a.map.with_index(&->(v) { v }) rescue $!.class)
            r
            "#,
    );
    // Nested, and the Array changing under the iteration.
    run_test(
        r#"
            a = [1, 2, 3, 4]
            r = []
            a.each.with_index { |v, i| a.each.with_index(100) { |w, j| r << [i, j] if w == 1 } }
            a.each.with_index { |v, i| a.pop if i == 0; r << v }
            r
            "#,
    );
}

#[test]
fn with_index_only_calls_builtin_sources_directly() {
    // A source that is not the builtin iterator may yield any number
    // of values, which only the adapter packs: a subclass's or a
    // singleton's `each`, a redefined `Array#each`, a private `map`.
    run_test(
        r#"
            class WiSub < Array
              def each
                yield 1, 2
                yield 3
              end
            end
            class WiPlain < Array; end
            s = [7, 8]
            def s.each = yield(:a, :b)
            r = []
            WiSub.new([9]).to_enum(:each).with_index { |v, i| r << [v, i] }
            WiSub.new([9, 8]).map.with_index { |v, i| r << [v, i] }
            WiSub.new([9, 8]).to_enum(:each).with_object(:m) { |v, m| r << [v, m] }
            s.to_enum(:each).with_index { |v, i| r << [v, i] }
            s.to_enum(:each).with_object(:m) { |v, m| r << [v, m] }
            WiPlain.new([7, 8]).each.with_index { |v, i| r << [v, i] }
            r << WiPlain.new([7, 8]).map.with_index { |v, i| v + i }.class.name
            r
            "#,
    );
    run_test(
        r#"
            e = [1, 2].each
            r = []
            class Array
              alias __wi_orig_each each
              def each
                return to_enum(:each) unless block_given?
                __wi_orig_each { |x| yield x, x * 10 }
              end
            end
            begin
              e.with_index { |v, i| r << [v, i] }
              [5, 6].each.with_index(1) { |v, i| r << [v, i] }
              [5, 6].each.with_object(:m) { |v, m| r << [v, m] }
            ensure
              class Array
                alias each __wi_orig_each
              end
            end
            [5, 6].each.with_index(1) { |v, i| r << [v, i] }
            class Array; private :map; end
            begin
              r << [5, 6].to_enum(:map).with_index { |v, i| v + i }
            ensure
              class Array; public :map; end
            end
            r
            "#,
    );
    // A sequence whose `each` is not the builtin one is iterated by
    // what made it, as CRuby iterates every sequence (#2036).
    run_test(
        r#"
            q = 1.step(7, 3)
            def q.each = yield(9)
            q2 = (1..7).step(3)
            def q2.each = yield(9)
            r = []
            r << q.with_index { |v, i| r << [v, i] }
            r << q.each_with_index { |v, i| r << [v, i] }
            r << q.with_object(:m) { |v, m| r << [v, m] }
            r << q2.with_index { |v, i| r << [v, i] }
            r << q.with_index.to_a
            r
            "#,
    );
}

#[test]
fn with_index_adapter_packs_any_number_of_values() {
    // The adapters read what a source yields out of their frame's
    // fixed slots (`Lfp::variadic_args`); more values than there are
    // slots overflow into an Array, and all of them are packed.
    run_test(
        r#"
            a = [1, 2]
            e = Enumerator.new do |y|
              y.yield
              y.yield 1
              y.yield [1]
              y.yield 1, 2
              y.yield a
              y.yield nil
              y.yield []
              y.yield 1, 2, 3, 4, 5, 6, 7, 8
              y.yield 1, 2, 3, 4, 5, 6, 7, 8, 9
              y.yield(*(1..20))
            end
            r = []
            e.with_index(10) { |v, i| r << [v, i, v.equal?(a)] }
            e.each_with_index { |v, i| r << [v, i] }
            e.with_object(:m) { |v, m| r << [v, m] }
            r
            "#,
    );
    // Sources the Ruby half does not call directly.
    run_test(
        r#"
            r = []
            { a: 1 }.each.with_index { |(k, v), i| r << [k, v, i] }
            r << (1..3).each.with_index(1).to_a
            r << [1, 2, 3].each_slice(2).with_index.map { |v, i| [v, i] }
            r << [1, 2, 3].each_with_index.with_index(1).map { |(v, i), j| [v, i, j] }
            r << [1, 2, 3].select.with_index { |v, i| i != 1 }
            r << "abc".each_char.with_index.map { |c, i| c * (i + 1) }
            r << [1, 2, 3].each.with_index.with_index(5).to_a
            r << [1, 2].lazy.with_index.map { |v, i| v * i }.to_a
            r << [4, 5].each_with_index.with_object([]) { |(v, i), m| m << v + i }
            r
            "#,
    );
    // `Lazy` overrides `with_index`, not `each_with_index`, which
    // stays the eager one (#2038).
    run_test(
        r#"
            r = []
            x = [1, 2, 3].lazy.each_with_index { |v, i| r << [v, i] }
            [x, r, [1, 2, 3].lazy.each_with_index.to_a, [1, 2, 3].lazy.with_index(2).to_a,
             [1, 2, 3].lazy.each_with_object([]) { |v, m| m << v }]
            "#,
    );
}

#[test]
fn with_index_without_a_block_records_its_argument() {
    // The Enumerator records the argument as given — it is converted
    // when the block form runs — and an uninitialized receiver is
    // wrapped without being looked at (#2034, #2036).
    run_test(
        r#"
            e = [1, 2].each
            o = Object.new
            def o.to_int = 7
            [e.with_index.inspect, e.with_index(nil).inspect, e.with_index(2.9).inspect,
             e.with_index("x").inspect, e.with_index(o).inspect.sub(/0x\h+/, "XX"),
             e.with_index(2.9).to_a, e.with_index(nil).to_a, e.with_index(o).to_a,
             (e.with_index("x").to_a rescue $!.class),
             e.with_index.size, e.with_index(3).size,
             e.each_with_index.inspect, e.with_object(:m).inspect, e.each_with_object(:m).inspect,
             1.step(10, 3).with_index(1).inspect, 1.step(10, 3).each_with_index.inspect,
             1.step(10, 3).with_index.size,
             Enumerator.allocate.with_index.inspect,
             (Enumerator.allocate.with_index { } rescue $!.message),
             (Enumerator.allocate.with_object(1) { } rescue $!.message)]
            "#,
    );
}

#[test]
fn with_index_and_with_object_run_without_a_fiber() {
    // Return values: `#with_index` gives back the source's, whereas
    // `#with_object` gives back the memo.
    run_test(r#"[1, 2].each.with_index { |v, i| }"#);
    run_test(r#"[1, 2].each.with_object(:m) { |v, m| }"#);
    run_test(r#"[1, 2, 3].each.with_object([]) { |v, m| m << v * 2 }"#);
    // Offset handling: default, explicit, nil (== 0), Float
    // (truncated), and a #to_int-able object.
    run_test(r#"r = []; [1, 2].each.with_index { |v, i| r << [v, i] }; r"#);
    run_test(r#"r = []; [1, 2].each.with_index(5) { |v, i| r << [v, i] }; r"#);
    run_test(r#"r = []; [1, 2].each.with_index(nil) { |v, i| r << [v, i] }; r"#);
    run_test(r#"r = []; [1, 2].each.with_index(2.9) { |v, i| r << [v, i] }; r"#);
    run_test(
        r#"o = Object.new
               def o.to_int; 3; end
               r = []; [1, 2].each.with_index(o) { |v, i| r << [v, i] }; r"#,
    );
    // The blockless form keeps the offset / memo and the source size.
    run_test(r#"[1, 2].each.with_index(5).to_a"#);
    run_test(r#"[1, 2].each.with_object(:m).to_a"#);
    run_test(r#"[[1, 2].each.with_index.size, [1, 2].each.with_object(:m).size]"#);
    // Source yields are packed the way rb_enum_values_pack does.
    run_test(
        r#"[Enumerator.new { |y| y.yield },
                Enumerator.new { |y| y.yield :v },
                Enumerator.new { |y| y.yield 1, 2 }].map { |e|
                  r = []; e.with_index { |v, i| r << [v, i] }; r
                }"#,
    );
    run_test(r#"r = []; ({a: 1, b: 2}).each.with_index { |v, i| r << [v, i] }; r"#);
    // `break` leaves the enumerator method with the block's value.
    run_test(r#"[1, 2, 3].each.with_index { |v, i| break [v, i] if i == 1 }"#);
    run_test(r#"[1, 2, 3].each.with_object(:m) { |v, m| break v if v == 2 }"#);
    // Running the source on the caller's stack (no fiber) means its
    // `ensure` fires and its frames are on the backtrace.
    run_test(
        r#"
            log = []
            begin
              Enumerator.new { |y| begin; y << 1; ensure; log << :ensured; end }
                        .with_index { |v, i| raise "boom" }
            rescue => e
              log << e.message
            end
            log
            "#,
    );
    run_test(
        r#"r = []; Enumerator.new { |y| y << caller.empty? }.with_index { |v, i| r << v }; r"#,
    );
    // Nested enumerator calls keep their own state.
    run_test(
        r#"out = []
               [10, 20].each.with_index do |a, i|
                 [1, 2].each.with_index(100) { |b, j| out << [a, i, b, j] }
               end
               out"#,
    );
}

#[test]
fn generator_each_runs_on_the_callers_stack() {
    // `#each` must not push the generator body onto a fiber: it has
    // to see the caller's frames and unwind through them.
    // `ensure` in the body runs when the consumer block raises.
    run_test(
        r#"
            log = []
            begin
              Enumerator.new { |y| begin; y << 1; ensure; log << :ensured; end }
                        .each { |v| raise "boom" }
            rescue => e
              log << e.message
            end
            log
            "#,
    );
    // The body is part of the caller's backtrace.
    run_test(r#"Enumerator.new { |y| y << caller.empty? }.first"#);
    // A body that yields the current fiber sees the caller's, so
    // `Fiber.yield` is an error exactly as in CRuby (it used to hit
    // the enumerator's private fiber and abort the process).
    run_test(
        r#"
            begin
              Enumerator.new { |y| Fiber.yield; y << 1 }.each { }
            rescue FiberError => e
              e.class.to_s
            end
            "#,
    );
    // `break` / exception propagation out of the consumer block.
    run_test(r#"Enumerator.new { |y| y << 1; y << 2 }.each { |v| break v * 10 }"#);
    run_test(r#"(Enumerator.new { |y| raise "gen" }.each { }) rescue $!.message"#);
}

#[test]
fn generator_value_packing_and_yielder_returns() {
    // `Enumerator#each` reproduces the source yield verbatim; the
    // packing into one value is Enumerable's job.
    run_test(r#"r = []; Enumerator.new { |y| y.yield }.each { |*a| r << a }; r"#);
    run_test(r#"r = []; Enumerator.new { |y| y.yield :v }.each { |*a| r << a }; r"#);
    run_test(r#"r = []; Enumerator.new { |y| y.yield 1, 2 }.each { |*a| r << a }; r"#);
    run_test(r#"Enumerator.new { |y| y.yield }.each { |a| a }.nil?"#);
    // rb_enum_values_pack, as seen through Enumerable consumers.
    run_test(
        r#"[Enumerator.new { |y| y.yield },
                Enumerator.new { |y| y.yield :v },
                Enumerator.new { |y| y.yield 1, 2 }].map { |e|
                  a = nil; e.reject { false }.each { |*x| a = x }; a
                }"#,
    );
    run_test(
        r#"[Enumerator.new { |y| y.yield },
                Enumerator.new { |y| y.yield 1, 2 }].map { |e| e.take_while { true } }"#,
    );
    // `#yield` returns the consumer block's value; `<<` returns the
    // yielder so it chains.
    run_test(r#"r = []; Enumerator.new { |y| r << y.yield(1) }.each { |v| :from_block }; r"#);
    run_test(r#"Enumerator.new { |y| y << 1 << 2 }.to_a"#);
    // Nested generators resolve to their own yielder.
    run_test(
        r#"Enumerator.new { |y|
                 Enumerator.new { |z| z << [:inner, 9] }.each { |v| y << v }
                 y << :outer
               }.to_a"#,
    );
    // Struct#each_pair picks its yield shape from the block arity,
    // which is what makes the enumerator form pack correctly.
    run_test(
        r#"S = Struct.new(:a, :b)
               s = S.new(1, 2)
               r = []
               s.each_pair { |k, v| r << [k, v] }
               s.each_pair { |x| r << x }
               [r, s.each_pair.map { |v| v }, s.each_pair.to_a]"#,
    );
}

#[test]
fn yielder_yield_returns_nil() {
    // Issue #905: `Yielder#yield` must return nil (the value fed back on
    // resume), not the Yielder itself. Previously the generator driver
    // resumed the fiber with the yielder, so `y.yield(x)` returned the
    // Yielder; capturing it (`r << y.yield(1)`) leaked a Yielder into user
    // data, and inspecting it aborted the process (Array#inspect ->
    // Value::as_array on a non-array Yielder).
    run_test(
        r##"
            r = []
            Enumerator.new { |y| r << y.yield(1) }.to_a
            r
            "##,
    );
    run_test("Enumerator.new { |y| y.yield(1) }.first; :ok");
    // Yielder is an Object subclass (as in CRuby), and inspecting one no
    // longer crashes.
    run_test("Enumerator::Yielder.superclass.to_s");
    run_test(
        r##"
            y = nil
            Enumerator.new { |yy| y = yy; yy.yield 1 }.first
            [y.class.to_s, y.is_a?(Enumerator::Yielder)]
            "##,
    );
}

#[test]
fn enumerator_with_object() {
    run_tests(&[
        // block form returns the memo
        r##"
            r = [:a, :b, :c].each.with_object("") { |x, m| m << x.to_s }
            "##,
        // memo is the same identity across yields
        r##"
            seen = []
            memo = Object.new
            [1, 2, 3].each.with_object(memo) { |_, m| seen << m.equal?(memo) }
            seen
            "##,
        // block-less returns an Enumerator that yields [elem, memo]
        r##"
            [:a, :b].each.with_object("hi").to_a
            "##,
        // each_with_object on Array (Enumerable delegation)
        r##"
            [1, 2, 3].each_with_object([]) { |x, m| m << x * 10 }
            "##,
    ]);
}

#[test]
fn enumerator_peek_values() {
    run_tests(&[
        // Single-arg yield ⇒ [v]; multi-arg yield ⇒ [a, b, ...].
        r##"
            o = Object.new
            def o.each
              yield :a
              yield :b1, :b2
              yield
            end
            e = o.to_enum
            [e.peek_values, e.next, e.peek_values, e.next, e.peek_values, e.next]
            "##,
        // Repeated peek_values without advancing is stable.
        r##"
            e = [10, 20].each
            [e.peek_values, e.peek_values, e.next, e.peek_values]
            "##,
    ]);
}

#[test]
fn enumerable_first_arg_validation() {
    run_tests(&[
        // no arg / explicit count
        r#"(1..5).first"#,
        r#"(1..5).first(0)"#,
        r#"(1..5).first(3)"#,
        r#"(1..5).first(100)"#,
        // #to_int coercion
        r#"o = Object.new; def o.to_int; 2; end; (10..20).first(o)"#,
        // negative -> ArgumentError; explicit nil / non-numeric -> TypeError
        r#"begin; (1..3).first(-1); rescue ArgumentError; :ae; end"#,
        r#"begin; (1..3).first(nil); rescue TypeError; :te; end"#,
        r#"begin; (1..3).first("a"); rescue TypeError; :te; end"#,
        r#"begin; [].first(2 ** 70); rescue RangeError; :re; end"#,
        r#"begin; (1..3).first(1, 2); rescue ArgumentError; :ae; end"#,
        // laziness: consumes only what is needed
        r#"
            e = Enumerator.new { |y| y << 1; y << 2; raise "boom"; y << 3 }
            e.first(2)
            "#,
    ]);
}

#[test]
fn enumerator2() {
    run_test_no_result_check(
        r##"
            a = Enumerator.new do |y|
                3.times do |i|
                    y << i
                end
            end
            [a.inspect, a.to_s]
        "##,
    );
}

#[test]
fn enumerator3() {
    run_test(
        r#"
        p = []
        o = Object.new
        def o.each
          yield
          yield 1
          yield 1, 2
          yield nil
          yield [1, 2]
        end
        e = o.to_enum
        5.times do
            p << e.next_values
        end
        e = o.to_enum
        5.times do
            p << e.next
        end
        p
        "#,
    );
}

#[test]
fn enum_free() {
    run_tests(&[
        r##"
            20.times do
                a = Enumerator.new do |y|
                    3.times do |i|
                        y << i
                    end
                end
                a.next
                a.next
            end
        "##,
        r##"
            fib = Enumerator.new do |y|
                a = b = 1
                loop do
                    y << a
                    a, b = a + b, a
                end
            end
            30.times do fib.next end
            fib.next
        "##,
    ]);
}

#[test]
fn fib_each1() {
    run_test_with_prelude(
        r##"
            ans = []
            ans << fib.each {|x| ans << x}
        "##,
        r##"
            fib = Enumerator.new do |y|
                a = b = 1
                loop do
                    y << a
                    a, b = a + b, a
                    if a > 30 then break end
                end
            end"##,
    );
}

#[test]
fn fib_each2() {
    run_test_with_prelude(
        r##"
            ans = []
            ans << fib.with_index {|x, i| ans << x; ans << i}
        "##,
        r##"
            fib = Enumerator.new do |y|
                a = b = 1
                loop do
                    y.<< a
                    a, b = a + b, a
                    if a > 100 then break end
                end
            end"##,
    );
}

#[test]
fn fib_each3() {
    run_test_with_prelude(
        r##"
            ans = []
            ans << fib.with_index(1000) {|x, i| ans << x; ans << i}
            ans
        "##,
        r##"
            fib = Enumerator.new do |y|
                a = b = 1
                loop do
                    y.<< a
                    a, b = a + b, a
                    if a > 100 then break end
                end
            end"##,
    );
}

#[test]
fn each() {
    run_tests(&[
        r##"
            res = []
            e = [1,2,3,4].to_enum
            e.each do |x|
                res << x.to_s
            end
            res
        "##,
        r##"
            res = []
            e = [1,2,3,4].to_enum
            res << e.next
            res << e.next
            res << e.next
            e.rewind
            res << e.next
            res << e.next
            e.rewind
            res << e.next
            res
        "##,
    ]);
}

#[test]
fn generator() {
    run_test_with_prelude(
        r##"
            res = []
            fib.each do |num|
                if num > 1000
                    break
                end
                res << num
            end
            res
        "##,
        r##"
            fib = Enumerator::Generator.new do |y|
                a = b = 1
                loop do
                    y << a
                    a, b = a + b, a
                end
            end
            "##,
    );
}

#[test]
fn enum_chain() {
    run_test_with_prelude(
        r##"
        res = []
        e.with_index.with_index do |(num, idx2), idx1|
            res << num
            res << idx1
            res << idx2
            if num > 1000
                break
            end
        end
        res
        "##,
        r##"
        e = Enumerator.new do |y|
            a = b = 1
            loop do
                y << a
                a, b = a + b, a
            end
        end
        "##,
    );
}

// Note: Enumerator::Lazy is defined in Ruby (enumerable.rb) but
// monoruby has a block variable capture limitation that prevents
// nested block forwarding from working correctly. Tests are
// disabled until the underlying issue is fixed.

#[test]
fn one_() {
    run_tests(&[
        r##"
            res = []
            res << ['ant', 'bear', 'cat'].one? {|word| word.length == 4}  # => true
            res << ['ant', 'bear', 'cat'].one? {|word| word.length == 3}  # => false
            res << ['ant', 'bear', 'cat'].one? {|word| word.length > 4}   # => false
            res << ['ant', 'bear', 'cat'].one?(/t/)                       # => false
            res << [nil, true, 99].one?                                   # => false
            res << [nil, true, false].one?                                # => true
            res << [nil, true, nil].one?                                  # => false
            res << [nil, true, 99].one?(Integer)                          # => true
            res << [nil, true, "99"].one?(Integer)                        # => false
            res << [nil, 7, 99].one?(Integer)                             # => false
            res << [].one?                                                # => true
            res
        "##,
        r##"
            f = [nil, true, false]
            t = [nil, false, nil]
            a = ["ant", "bear", "cat"]
            res = []
            res << a.none? {|word| word.length == 4}  # => false
            res << a.none? {|word| word.length > 4}   # => true
            res << t.none?                            # => true
            res << f.none?                            # => false
            res << a.none?(Integer)                   # => true
            res << [].none?                           # => true
            res
        "##,
        r##"
            res = []
            a = %w(albatross dog horse)
            # res << a.min_by                    # => #<Enumerator: ["albatross", "dog", "horse"]:min_by>
            res << a.min_by { |x| x.length }   # => "dog"
            # res << a.min_by(2)                 # => #<Enumerator: ["albatross", "dog", "horse"]:min_by(2)>
            # res << a.min_by(2) {|x| x.length } # => ["dog", "horse"]
            res
        "##,
        r##"
            res = []
            res << Enumerator.new { |y| y << 1 }.size
            res
        "##,
        "1.upto(5).size",
        "5.downto(1).size",
        "3.times.size",
    ]);
}

#[test]
fn to_enum_keywords() {
    // `to_enum` / `enum_for` carry keyword arguments through to the
    // replayed call, instead of dropping them (#1467).
    run_tests(&[
        r##"
            class A
              def foo(a, k: 0)
                return to_enum(:foo, a, k: k) unless block_given?
                yield a
                yield k
              end
            end
            A.new.foo(1, k: 2).to_a
            "##,
        r##"
            class B
              def bar(**opts)
                return enum_for(:bar, **opts) unless block_given?
                opts.each { |k, v| yield [k, v] }
              end
            end
            B.new.bar(a: 1, b: 2).to_a
            "##,
        // A keyword-only replay still reports arity-appropriate errors.
        r##"
            class C
              def baz(k:)
                return to_enum(:baz, k: k) unless block_given?
                yield k
              end
            end
            [C.new.baz(k: :v).to_a, C.new.baz(k: 1).next]
            "##,
        // An explicit Hash positional stays positional.
        r##"
            class D
              def qux(h)
                return to_enum(:qux, h) unless block_given?
                yield h
              end
            end
            D.new.qux({ k: 2 }).to_a
            "##,
    ]);
}

#[test]
fn enumerator_inspect_keywords() {
    // `Enumerator#inspect` renders recorded keywords as `key: value`,
    // with `to_s` (not `inspect`) applied to each half — so a String
    // value loses its quotes and `nil` renders as the empty string.
    // Receiver addresses differ run to run, so mask them.
    run_tests(&[
        r##"
            class A
              def foo(*a, **k) = to_enum(:foo, *a, **k)
            end
            o = A.new
            [
              o.foo(1, k: 2),
              o.foo(k: nil),
              o.foo(k: "x"),
              o.foo(k: :v),
              o.foo(k: [1, 2]),
              o.foo(a: 1, b: 2),
              o.foo(1, 2),
              o.foo,
              o.foo("x"),
            ].map { |e| e.inspect.gsub(/0x[0-9a-f]+/, "0xXX") }
            "##,
        // A non-Symbol key anywhere makes the whole hash one positional.
        r##"
            class A
              def foo(*a, **k) = to_enum(:foo, *a, **k)
            end
            [A.new.foo(:k => 2, "s" => 3), A.new.foo("s" => 3)]
              .map { |e| e.inspect.gsub(/0x[0-9a-f]+/, "0xXX") }
            "##,
        // Built-in enumerators keep rendering as before.
        r##"
            [[1, 2].each.inspect, [1, 2].each_slice(2).inspect, 3.times.inspect]
            "##,
        // An uninitialized Enumerator has no argument list at all.
        r##"
            Enumerator.allocate.inspect
            "##,
    ]);
}

#[test]
fn enumerator_records_the_invoked_alias() {
    // CRuby names the Enumerator with `rb_frame_this_func()` — the
    // name at the call site — so an alias shows as itself rather
    // than as the method it aliases (#1496).
    run_tests(&[
        r##"
            a = [1, 2]
            [a.map, a.collect, a.flat_map, a.collect_concat, a.filter, a.select,
             a.find_all, a.find, a.detect, a.reject, a.sort_by, a.group_by,
             a.filter!, a.select!, a.map!, a.collect!, a.partition].map(&:inspect)
            "##,
        r##"
            r = (1..3)
            [r.map, r.collect, r.flat_map, r.collect_concat, r.filter, r.select,
             r.find_all, r.find, r.detect].map(&:inspect)
            "##,
        r##"
            h = { a: 1 }
            [h.each, h.each_pair, h.map, h.collect, h.flat_map, h.collect_concat,
             h.select, h.filter, h.find_all, h.find, h.detect].map(&:inspect)
            "##,
        // A user-level `alias` was already right and stays right.
        r##"
            class UA
              def foo; return to_enum(__callee__) unless block_given?; yield 1; end
              alias bar foo
            end
            o = UA.new
            [o.foo, o.bar].map { |e| e.inspect.gsub(/0x[0-9a-f]+/, "0xXX") }
            "##,
    ]);
}

#[test]
fn lazy_step_records_the_invoked_alias() {
    // `Enumerator::Lazy#inspect` names each step the same way.
    run_tests(&[
        r##"
            l = [1, 2, 3].lazy
            [l.map { |x| x }, l.collect { |x| x },
             l.select { |x| x }, l.filter { |x| x }, l.find_all { |x| x },
             l.flat_map { |x| [x] }, l.collect_concat { |x| [x] },
             l.reject { |x| x }].map(&:inspect)
            "##,
        // The step still does its job.
        r##"
            l = [1, 2, 3].lazy
            [l.collect { |x| x * 2 }.force,
             l.collect { |x| x }.find_all { |x| x > 1 }.force,
             l.collect_concat { |x| [x, -x] }.first(4)]
            "##,
    ]);
}

#[test]
fn enumerator_each_with_index_names_itself() {
    // `Enumerator#each_with_index` / `#each_with_object` forwarded to
    // `#with_index` / `#with_object` and let *those* build the
    // Enumerator, so it recorded the delegate's name and its
    // argument. A bare `#with_index` records no argument either:
    // CRuby hands `argc` / `argv` to `RETURN_SIZED_ENUMERATOR`.
    run_tests(&[
        r##"
            e = [1, 2].each
            [e.each_with_index, e.with_index, e.with_index(5),
             e.each_with_object([]), e.with_object([])].map(&:inspect)
            "##,
        // The offset still does its job when one is given.
        r##"
            e = [10, 20].each
            [e.with_index(5).to_a, e.each_with_index.to_a, e.with_index.to_a,
             e.each_with_object([]).to_a, e.with_object(:m).to_a]
            "##,
    ]);
}

#[test]
fn enumerator_to_s() {
    // `Enumerator#to_s` is `Object#to_s`, not `#inspect`.
    run_tests(&[
        r##"
            [1, 2].each.to_s.sub(/0x[0-9a-f]+/, "0xXX")
            "##,
        r##"
            Enumerator.new { |y| y << 1 }.to_s.sub(/0x[0-9a-f]+/, "0xXX")
            "##,
    ]);
}

#[test]
fn dir_foreach_enumerator_keywords() {
    // `Dir.foreach` / `Dir.each_child` replay their `encoding:` keyword
    // as a keyword, so neither needs (nor accepts) a spare positional.
    run_test_once_live(
        r##"
            require "tmpdir"
            Dir.mktmpdir do |d|
              File.write(File.join(d, "a.txt"), "x")
              [
                Dir.foreach(d).to_a.sort,
                Dir.each_child(d).to_a.sort,
                Dir.foreach(d, encoding: "ASCII-8BIT").to_a.map { |s| s.encoding.name }.uniq,
                Dir.each_child(d, encoding: "ASCII-8BIT").to_a.map { |s| s.encoding.name }.uniq,
                Dir.foreach(d).inspect.sub(d, "DIR"),
                Dir.foreach(d, encoding: "ASCII-8BIT").inspect.sub(d, "DIR"),
                Dir.each_child(d, encoding: "ASCII-8BIT").inspect.sub(d, "DIR"),
              ]
            end
            "##,
    );
}

#[test]
fn enumerator_differences_of_2708() {
    // #2708: the sizes of `upto` / `downto` with a limit that is no
    // Integer and of the block-less Set iterators, a frozen Enumerator
    // under external iteration, and the call `IO#each_line` records.
    run_test(
        r##"
        res = [1.upto(4.5).size, 4.downto(1.5).size, 1.upto(4).size, 4.downto(1).size]
        res << 1.upto(0.5).size << 1.downto(1.5).size << 1.upto(7r/2).size << 4.downto(3r/2).size
        res << 1.upto(Float::INFINITY).size << 1.downto(-Float::INFINITY).size
        res << (2**70).upto(2**70 + 2.5).size << 1.upto(4.5).to_a << 4.downto(1.5).to_a
        res << (1.upto("a").size rescue $!.message) << (1.downto(nil).size rescue $!.message)
        res
        "##,
    );
    run_test_once(
        r##"
        require "set"
        s = Set[1, 2, 3]
        res = %i[reject! select! filter! delete_if keep_if map! collect! classify divide each].map { |m| s.send(m).size }
        e = s.delete_if
        s << 4
        res << e.size << e.inspect
        %i[next peek rewind next_values peek_values].each do |m|
          res << ([1].each.freeze.send(m) rescue [$!.class, $!.message])
        end
        res << ([1].each.freeze.feed(1) rescue [$!.class, $!.message])
        res << (1.step(3).freeze.next rescue [$!.class, $!.message])
        res << ([1].lazy.freeze.peek rescue [$!.class, $!.message])
        e = [1, 2].each.freeze
        res << e.size << e.to_a << e.with_index.to_a << e.frozen?
        res << $stdin.each_line.inspect << $stdin.each.inspect
        res << $stdin.each_line("x", chomp: true).inspect << $stdin.each(nil, 2, chomp: false).inspect
        res << $stdin.each_line(0).inspect
        res
        "##,
    );
}
