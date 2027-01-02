use crate::tests::*;

#[test]
fn array_add_hot_dispatch() {
    run_test_once(
        r#"
        def combine(a, b) = a + b
        a = [1, 2]
        500.times { combine(a, [3]) }
        class Conversion
          def initialize(a) = @a = a
          def to_ary
            @a << 4
            GC.start
            [5]
          end
        end
        converted = combine(a, Conversion.new(a))
        invalid = begin
          combine(a, Object.new)
        rescue TypeError
          :type_error
        end
        class Child < Array; end
        child = combine(Child.new(a), [6])
        class Array
          alias old_add +
          def +(other) = :changed
        end
        [converted, invalid, child.class.name, child, combine(a, [7]), a.old_add([7])]
        "#,
    );
}

#[test]
fn array_add_hot_views_and_aliasing() {
    run_test_once(
        r#"
        def combine(a, b) = a + b
        root = (0...64).to_a.freeze
        view = root[8, 24]
        other = root[16, 24]
        500.times { combine(view, other) }
        result = combine(view, other)
        result[0] = :modified
        view[1] = :left
        other[2] = :right
        obj = Object.new
        a = [obj].freeze
        doubled = combine(a, a)
        copy = combine(a, [])
        GC.start
        [result.size, result[1], result[26], view[0], root[8], doubled.size,
         doubled[1].equal?(obj), copy.equal?(a), copy.frozen?, copy[0].equal?(obj)]
        "#,
    );
}

#[test]
fn array_first_last_ruby() {
    // `first` / `last` are Ruby over `__aref` and the native
    // `__first` / `__last`: no argument, an Integer count, a coerced
    // count, errors, an Array subclass overriding `[]` (not
    // consulted, as in CRuby), and the method's signature.
    run_test(
        r##"
            class S < Array
              def [](*) = :overridden
              def size = 100
            end
            class N; def to_int = 2; end
            def e = (yield rescue "#{$!.class}: #{$!.message}")
            a = [1, 2, 3]
            s = S[4, 5, 6]
            [a.first, a.last, [].first, [].last, a.first(0), a.first(2), a.last(2),
             a.first(9), a.last(9), a.first(2.9), a.last(N.new), s.first, s.last,
             s.first(2), s.first(2).class, s.last(1).class,
             e { a.first(-1) }, e { a.last(-1) }, e { a.first("x") }, e { a.first(1, 2) },
             a.method(:first).parameters, a.method(:last).arity]
            "##,
    );
}

#[test]
fn array_new_via_class_new() {
    // `Array` no longer overrides `self.new`; it inherits the Ruby
    // `Class#new`. Cover every argument form, the error cases, and —
    // the semantic difference from the old override, which dispatched
    // the public `allocate` — that a subclass's `allocate` override is
    // NOT called (CRuby bypasses it in `Array.new`).
    run_test(
        r#"
            class MyA < Array
              def self.allocate; $called = true; super; end
            end
            $called = false
            res = []
            res << Array.new
            res << Array.new(3)
            res << Array.new(3, :x)
            res << Array.new(3) { |i| i * 2 }
            res << (begin; Array.new(-1); rescue ArgumentError => e; e.message; end)
            res << (begin; Array.new(1, 2, 3); rescue ArgumentError => e; e.message; end)
            a = MyA.new(2, :z)
            res << [a.class.to_s, a.to_a, $called]
            res
            "#,
    );
}

#[test]
fn array_new_with_block_write_barrier() {
    // `Array#initialize`'s block form installs every element at once
    // by swapping the payload of the (already rooted, and therefore
    // possibly promoted-and-armed) receiver. Without a write barrier
    // on that swap the array never enters the remembered set, a minor
    // GC skips scanning it, and all of its elements are swept while
    // still reachable — a later read then trips `Dead object`. The
    // allocation churn after the build is what forces that minor GC.
    //
    // The large sizes exist only to trigger that GC organically in a
    // normal build; under gc-stress every safepoint already collects,
    // and marking a 300k-element array per safepoint would take >10min
    // on CI, so the stress build uses a small workload instead.
    let (build, churn) = if cfg!(feature = "gc-stress") {
        (2_000, 1_000)
    } else {
        (300_000, 200_000)
    };
    run_test_once(&format!(
        r#"
            a = Array.new({build}) {{ |i| [i % 1000] }}
            {churn}.times {{ [1] }}
            a.map {{ |x| x[0] }}.sum
            "#
    ));
}

#[test]
fn sort_bang_rooted_merge_buffer() {
    // `sort!`'s comparator allocates (and so collects) in the middle
    // of every merge: each element has to stay reachable from the
    // receiver throughout. (A merge used to overwrite the receiver's
    // slots while its buffer held the only reference to one run, so
    // that buffer had to be GC-visible; the merge now completes in
    // the buffer before it is copied back.)
    //
    // As above: the large size makes a GC land in that window by
    // chance in a normal build, while under gc-stress every safepoint
    // collects anyway and a large sort would run for >10min on CI.
    let n = if cfg!(feature = "gc-stress") {
        2_000
    } else {
        200_000
    };
    run_test_once(&format!(
        r#"
            a = []
            {n}.times {{ |i| a << [(i * 7919) % 1000] }}
            a.sort! {{ |x, y| [x[0]] <=> [y[0]] }}
            [a.size, a.first[0], a.last[0]]
            "#
    ));
}

#[test]
fn array_literal_chunked() {
    // An Array literal longer than LITERAL_CHUNK_LEN (256 elements) is
    // built in chunks (issue #706). Elements must be non-constant: a
    // constant-only Array literal is folded into a single deep-copied
    // Literal and never reaches the chunked construction path. Cover
    // ordering across the chunk boundary and splats in chunked literals;
    // `run_test`'s warm-up loop exercises the JIT lowering (ArrayConcat).
    let elems = (0..600)
        .map(|i| format!("n + {i}"))
        .collect::<Vec<_>>()
        .join(", ");
    run_test(&format!(
        "n = 1; a = [{elems}]; [a.size, a[0], a[255], a[256], a[-1]]"
    ));
    run_test_once(&format!(
        "n = 1; x = [-1, -2]; a = [*x, {elems}, *x]; [a.size, a[0], a[1], a[2], a[-1]]"
    ));
}

#[test]
fn array_literal_huge() {
    // issue #706: keep frame register usage bounded for huge literals.
    // The leading `n` keeps the literal non-constant (see above).
    let elems = std::iter::once("n".to_string())
        .chain((1..4000).map(|i| i.to_string()))
        .collect::<Vec<_>>()
        .join(", ");
    run_test_once(&format!("n = 0; a = [{elems}]; [a.size, a[3999]]"));
}

#[test]
fn array_new() {
    run_test_with_prelude(
        r##"
        a = A.new(4, 42)
        a << 4
        a[2] = 5
        [a, a.class]
        "##,
        r##"
        class A < Array
        end
        "##,
    );
    run_test_with_prelude(
        r##"
        a = A.new(10)
        a << 4
        a[2] = 5
        [a, a.class]
        "##,
        r##"
        class A < Array
        end
        "##,
    );
    run_test_with_prelude(
        r##"
        a = A.new([1,2,3])
        a << 4
        a[2] = 5
        [a, a.class]
        "##,
        r##"
        class A < Array
        end
        "##,
    );
    run_test_with_prelude(
        r##"
        mul = 3
        a = A.new(5) {|i| i * mul }
        a << 4
        a[2] = 5
        [a, a.class]
        "##,
        r##"
        class A < Array
        end
        "##,
    );
    run_test_no_result_check("[].hash");
    run_test_error("Array.new(-5)");
    run_test_error("Array.new(:r, 42)");
}

#[test]
fn array_new_to_int_coercion() {
    // Array.new should call to_int on size argument
    run_test_with_prelude(
        r#"Array.new(o)"#,
        r#"class C; def to_int; 3; end; end; o = C.new"#,
    );
    run_test_with_prelude(
        r#"Array.new(o, "x")"#,
        r#"class C; def to_int; 2; end; end; o = C.new"#,
    );
}

#[test]
fn to_a() {
    run_tests(&[r##"[].to_a"##, r##"[1,2,3].to_a"##]);
}

#[test]
fn to_h() {
    run_tests(&[
        r##"[[:foo, :bar], [1, 2]].to_h"##,
        r##"["foo", "bar"].to_h {|s| [s.ord, s]}"##,
    ]);
    run_test_error(r##"[[:foo, :bar], 3].to_h"##);
    run_test_error(r##"[[:foo, :bar], [1,2,3]].to_h"##);
}

#[test]
fn size() {
    run_tests(&[r##"[].size"##, r##"[].length"##, r##"[1,2,3].size"##]);
    run_test_with_prelude(
        r##"
        a = A.new
        a << 100
        a << 42
        a << 2
        a.size
        "##,
        r##"
        class A < Array
        end
        "##,
    );
}

#[test]
fn count() {
    run_tests(&[
        r##"ary = [1, 2, 4, 2.0]; ary.count"##,
        r##"ary = [1, 2, 4, 2.0]; ary.count(2)"##,
        r##"ary = [1, 2, 4, 2.0]; ary.count{|x| x % 2 == 0 }"##,
        r##"ary = [1, 2, 4, 5]; ary.count(&:even?)"##,
        r##"[].empty?"##,
        r##"[1,2,3].empty?"##,
    ]);
}

#[test]
fn shift() {
    run_tests(&[
        r##"
            a = [1,2,3,4]
            [a.shift, a]
        "##,
        r##"
            a = [1,2,3,4]
            [a.shift(3), a]
        "##,
        r##"
            a = [1,2,3,4]
            [a.shift(10), a]
        "##,
        r##"[].shift"##,
        r##"[].shift(2)"##,
    ]);
    run_test_error(r##"[1,2,3].shift(:e)"##);
    run_test_error(r##"[1,2,3].shift(-2)"##);
}

#[test]
fn unshift() {
    run_tests(&[
        r##"
            res = []
            arr = [1,2,3]
            arr.unshift 0
            res << arr
            arr.unshift [0]
            res << arr
            arr.unshift 1,2
            res << arr
            res
        "##,
        r##"["a", "b"].concat ["c", "d"]"##,
        r##"["a"].concat(["b"], ["c", "d"])"##,
        r##"a = [1,2]; a.concat(a, a)"##,
        r##"[1,2,3] + [4]"##,
        r##"
        a = [1,2,3]
        res = a + [4,5,6,7,8]
        [a, res]
        "##,
        r##"[1,2,3] - [2,5]"##,
        r##"
        a = [:a,:b,:c]
        res = a - [:b,:d]
        [a, res]
        "##,
        r##"[1,2,3] * 4"##,
        r##"
        a = [1,2,3]
        res = a * 4
        [a, res]
        "##,
        r##"[] * "|""##,
        r##"[1] * "|""##,
        r##"[1,2,3,4] * "|""##,
    ]);
}

#[test]
fn and() {
    run_test(r##"[] & []"##);
    run_test_error(r##"[] & 100"##);
    run_tests(&[
        r##"[1,1,2,3,5,7,2,1,7] & []"##,
        r##"[1,1,2,3,5,7,2,1,7] & [1]"##,
        r##"[1,1,2,3,5,7,2,1,7] & [1,2]"##,
        r##"[1,1,2,3,5,7,2,1,7] & [1,3,7]"##,
        r##"[1,1,2,3,5,7,2,1,7] & [1,3,7,2]"##,
    ]);
}

#[test]
fn or() {
    run_test(r##"[] | []"##);
    run_test_error(r##"[] | 100"##);
    run_tests(&[
        r##"[1,1,2,3,5,7,2,1,7] | []"##,
        r##"[1,1,2,3,5,7,2,1,7] | [1]"##,
        r##"[1,1,2,3,5,7,2,1,7] | [1,2]"##,
        r##"[1,1,2,3,5,7,2,1,7] | [1,3,7]"##,
        r##"[1,1,2,3,5,7,2,1,7] | [1,3,7,2]"##,
    ]);
}

#[test]
fn shl() {
    run_tests(&[
        r##"a = [1,2,3]; a << 10; a"##,
        r##"a = [1,2,3]; a.<<(10); a"##,
        r##"
        res = []
        array = [1, [2, 3], 4]
        res << array.pop      # => 4
        res << array.pop      # => [2, 3]
        res << array          # => [1]
        res << array.pop      # => 1
        res << array.pop      # => nil
        res << array          # => []
        res
        "##,
        r##"
        array = [1, 2, 3]
        array.push 4
        array.push [5, 6]
        array.push 7, 8
        array 
        "##,
        r##"["a","c"] == ["a","c",7]"##,
        r##"["a","c"] === ["a","c",7]"##,
        r##"["a","c",7] == ["a","c",7]"##,
        r##"["a","c",7] === ["a","c",7]"##,
        r##"["a","c",7] == ["a","c","7"]"##,
        r##"["a","c",7] === ["a","c","7"]"##,
        r##"["a","c",7] == "a""##,
        r##"["a","c",7] === "a""##,
        r##"[ 1, 2, 3 ] <=> [ 1, 3, 2 ] "##,
        r##"[ 1, 2, 3 ] <=> [ 1, 2, 3 ] "##,
        r##"[ 1, 2, 3 ] <=> [ 1, 2 ] "##,
        r##"[ 1, 2 ] <=> [ 1, 2, 3 ] "##,
        // Self-referencing array: a == a should return true, not stack overflow
        "a = []; a << a; a == a",
        "a = [1]; a << a; a == a",
        // Two distinct recursive arrays with same structure
        "a = [1]; a << a; b = [1]; b << b; a == b",
        // Cross-recursive: a contains b, b contains a
        "a = [1]; b = [1]; a << b; b << a; a == b",
        // Different lengths: recursive but not equal
        "a = [1]; a << a; b = [1, 2]; b << b; a == b",
        // Non-recursive element differs
        "a = [1]; a << a; b = [2]; b << b; a == b",
        // Empty self-referencing
        "a = []; a << a; b = []; b << b; a == b",
        // Self-referencing array: a <=> a should return 0, not stack overflow
        "a = []; a << a; (a <=> a)",
        "a = [1]; a << a; (a <=> a)",
        // Cross-recursive same structure
        "a = [1]; b = [1]; a << b; b << a; (a <=> b)",
        // Different lengths with recursive element — returns nil, not ArgumentError
        "a = [1]; a << a; b = [1, 2]; b << b; (a <=> b)",
        "a = [1, 2]; a << a; b = [1]; b << b; (b <=> a)",
        // Incomparable elements return nil instead of ArgumentError
        "[1, :a] <=> [1, 2]",
        "[1, 2] <=> [1, :a]",
        // Guard must be cleaned up after use: non-recursive comparison after recursive
        r#"
            a = [1]; a << a
            r1 = a == a
            r2 = [1, 2] == [1, 2]
            [r1, r2]
            "#,
        // Multiple recursive operations in sequence
        r#"
            a = []; a << a
            r1 = a == a
            r2 = (a <=> a)
            r3 = a == a
            [r1, r2, r3]
            "#,
        r##"["a", "b", "c"].eql? ["a", "b", "c"]"##,
        r##"["a", "b", "c"].eql? ["a", "c", "b"]"##,
        r##"["a", "b", 1].eql? ["a", "b", 1.0]"##,
        // Self-referencing array eql?
        "a = []; a << a; a.eql?(a)",
        "a = [1]; a << a; b = [1]; b << b; a.eql?(b)",
        // Cross-recursive via hash
        r#"
            x, y, z = [], [], []
            a = {foo: x, bar: 42}; b = {foo: y, bar: 42}; c = {foo: z, bar: 42}
            x << a; y << c; z << b
            y.eql?(z)
            "#,
    ]);
}

#[test]
fn array_index_tagged_fixnum() {
    run_test_once(
        r##"
        def at_index(a, i) = a[i]
        def masked_index(a, i) = a[i & 7]
        parent = (10...40).to_a
        view = parent[4, 16]
        1200.times do |i|
          at_index(view, i & 15)
          masked_index(view, i)
        end
        res = []
        [[], [42], [1,2,3,4,5], (1..6).to_a, view].each do |a|
          n = a.length
          [-4611686018427387904, -n-1, -n, -1, 0, n-1, n, 4611686018427387903].each do |i|
            res << at_index(a, i) << masked_index(a, i)
          end
          res << a[0] << a[65535]
        end
        res
        "##,
    );
}

#[test]
fn array_index_assign_tagged_fixnum() {
    run_test_once(
        r##"
        def set_index(a, i, v) = a[i] = v
        def set_masked(a, i, v) = a[i & 7] = v
        warm = (0...16).to_a
        1200.times do |i|
          set_index(warm, (i & 31) - 16, i)
          set_masked(warm, i, i)
        end
        out = [warm]
        parent = (10...40).to_a
        makers = [-> { [] }, -> { [42] }, -> { [1,2,3,4,5] }, -> { (1..6).to_a },
                  -> { (1..20).to_a }, -> { parent[4, 16] }, -> { [1,2,3].freeze }]
        makers.each do |make|
          n = make.call.length
          indices = [-4611686018427387904, -n-1, -n, -1, 0, n-1, n, n+3]
          # CRuby reports an index before the start ahead of the frozen
          # receiver; monoruby checks the receiver first, in every tier.
          indices.shift(2) if make.call.frozen?
          indices.each do |i|
            [:set_index, :set_masked].each do |m|
              a = make.call
              begin
                out << [send(m, a, i, :x), a]
              rescue IndexError, FrozenError => e
                out << [e.class, e.message, a]
              end
            end
          end
        end
        out << parent
        out
        "##,
    );
}

#[test]
fn index() {
    run_tests(&[
        r##"
        a = [1,2,3];
        a[2] = 42;
        a[4] = 99;
        a[-1] = 14;
        a
        "##,
        r##"
        ary = [0, 1, 2, 3]
        ary[1, 2] = ["a", "b", "c", "d"]
        ary
        "##,
        r##"
        ary = [0, 1, 2]
        ary[5, 1] = "Z"
        ary
        "##,
        r##"
        ary = [0, 1, 2, 3]
        ary[0, 10] = ["a"]
        ary
        "##,
        r##"
        ary = [0, 1, 2, 3]
        ary[-1, 10] = ["a"]
        ary
        "##,
    ]);
    run_test_error(
        r##"
        ary = [0, 1, 2, 3]
        ary[0, -1] = ["a"]
        ary
        "##,
    );
    run_tests(&[
        r##"
        a = [1,2,3];
        a.[]=(2, 42);
        a.[]=(4,99);
        a.[]=(-2, 14);
        a
        "##,
        r##"
        a = ["a","b","c","d","e"];
        [a[0..1], a[0...1], a[0..-1], a[-2..-1], a[-2..4], a[0..10], a[10..11], a[2..1], a[-1..-2], a[5..10]]
        "##,
        r##"
        a = [ "a", "b", "c", "d", "e" ];
        [a.[](0), a.[](1), a.[](-1), a.[](-2), a.[](10)]
        "##,
        r##"
        a = [ "a", "b", "c", "d", "e" ];
        [a.[](0..1), a.[](0...1), a.[](0..-1), a.[](-2..-1), a.[](-2..4), a.[](0..10), a.[](10..11), a.[](2..1), a.[](-1..-2), a.[](5..10)]
        "##,
        r##"
        a = [ "a", "b", "c", "d", "e" ];
        [a[0, 1], a[-1, 1], a[0, 10], a[0, 0], a[0, -1], a[10, 1], a[5], a[5, 1], a[5..10]]
        "##,
        r##"
        a = [*(0..10)];
        x = (a[5..8] = [6,7,8,9,10,11])
        y = (a[2...-2] = 6)
        [a, x, y]
        "##,
        r##"
        a = [*(0..10)];
        x = (a[8..6] = 7)
        [a, x]
        "##,
        r##"
        a = [*(0..10)];
        x = (a[8..-6] = [:a,:b,:c])
        [a, x]
        "##,
    ]);
}

#[test]
fn index_and_slice_are_one_method() {
    run_test_once(
        r#"
        class Indexed < Array
          alias lookup []
        end
        a = Indexed[10, 20, 30]
        index = Array.instance_method(:[])
        slice = Array.instance_method(:slice)
        bound = a.method(:[])
        methods = [index, slice, bound, a.method(:slice), a.method(:lookup),
                   Indexed.instance_method(:lookup)]
        info = methods.map { |m| [m.name, m.original_name] }
        procs = [bound, a.method(:lookup)].map { |m| m.to_proc.call(1) }
        [info, procs, index == slice, bound == a.method(:slice),
         (a[] rescue $!.message), (a.slice(1, 2, 3) rescue $!.message)]
        "#,
    );
}

#[test]
fn index_ignores_private_helpers_on_a_subclass() {
    run_test_once(
        r#"
        class Hooked < Array
          private
          def __aref(*) = :aref
          def __range_slice(*) = :range
          def __index_fixnum?(*) = raise("unexpected type check")
          def __read(*) = :read
          def __sequence?(*) = raise("unexpected sequence check")
          def __slice_array(*) = :stride
        end
        a = Hooked[10, 20, 30]
        o = Object.new
        def o.to_int = -1
        [a[0], a.slice(-1), a[1..2], a.slice(0...2), a[1, 1], a.slice(2, 3),
         a[o], a.send(:[], o), a[(0..2).step(2)]]
        "#,
    );
}

#[test]
fn index_recognizes_arithmetic_sequences_without_dispatch() {
    run_test_once(
        r#"
        class Enumerator::ArithmeticSequence
          def self.===(*) = raise("unexpected ===")
          private
          def __slice_array(*) = :intercepted
        end
        a = [10, 20, 30, 40]
        step = (0..3).step(2)
        seq = (1..3) % 2
        [a[0..2], a[step], a.slice(seq), a.send(:[], seq)]
        "#,
    );
}

#[test]
fn index_does_not_compare_the_slice_result_in_ruby() {
    run_test_once(
        r#"
        class FalseClass
          def equal?(other) = raise("unexpected comparison")
        end
        o = Object.new
        def o.to_int = -1
        a = [10, 20, 30]
        [a[o], a.slice(o), a[0..1], a[5..], a[3..]]
        "#,
    );
}

#[test]
fn index_operator_keeps_the_callers_frame_during_conversion() {
    run_test_once(
        r#"
        class IndexProbe
          def to_int
            $frames << caller_locations(0, 2).map(&:base_label)
            0
          end
        end
        def read_element(a, i) = a[i]
        def read_span(a, i) = a[i, 1]
        def bad_index(a)
          a[nil]
        rescue TypeError => e
          e.backtrace_locations.first.base_label
        end
        $frames = []
        a = [1]
        read_element(a, IndexProbe.new)
        read_span(a, IndexProbe.new)
        [$frames, bad_index(a)]
        "#,
    );
}

#[test]
fn index_integer_fast_path_observes_type_changes_and_redefinition() {
    run_test_once(
        r#"
        def read(a, i) = [a[i], a.slice(i)]
        a = [10, 20, 30]
        160.times { read(a, 1) }
        o = Object.new
        def o.to_int = 1
        reads = [read(a, -1), read(a, o), read(a, 0..1), (read(a, 2**70) rescue $!.class)]
        def integer_site(a, i) = [a[i], a.slice(i)]
        160.times { integer_site(a, 1) }
        class Array
          def [](i) = [:mine, i]
        end
        [reads, integer_site(a, 0)]
        "#,
    );
}

#[test]
fn index_uses_the_range_protocol_before_to_int() {
    run_test_once(
        r#"
        class Bounds
          def begin = 1
          def end = 3
          def exclude_end? = true
          def to_int = 0
        end
        def read(a, i) = [a[i], a.slice(i), a.send(:[], i)]
        a = [0, 1, 2, 3]
        i = Bounds.new
        160.times { read(a, i) }
        result = [read(a, i), a[i, 1], a.slice(i, 1), read(a, (0..3).step(2)),
                  read(a, (0..3) % 2)]
        a[i] = [:x]
        b = [0, 1, 2, 3]
        b[i, 1] = [:x]
        [result, a, b]
        "#,
    );
}

#[test]
fn index_rechecks_bounds_after_conversion() {
    run_test_once(
        r#"
        class Bound
          def initialize(n) = @n = n
          def to_int = ($log << @n; @n)
        end
        class Shrink
          def initialize(a, i) = (@a, @i = a, i)
          def begin = Bound.new(@i)
          def end = (@a.pop; GC.start; Bound.new(5))
          def exclude_end? = (GC.start; false)
          def to_int = raise("unexpected fallback")
        end
        $log = []
        reads = [1, 2, 3, 4, -1, -4].map do |i|
          a = [0, 1, 2]
          b = a.dup
          [a[Shrink.new(a, i)], b.slice(Shrink.new(b, i))]
        end
        [reads, $log]
        "#,
    );
}

#[test]
fn index_assign_converts_the_replacement_and_returns_the_original() {
    run_test_once(
        r#"
        class ArrayReplacement
          def initialize(value) = @value = value
          def to_ary = (GC.start; @value)
        end
        [[1..1], [1, 1]].map do |args|
          [[], [nil], [[7]], [7, 8], nil, :bad, :self].map do |value|
            a = [1, 2, 3]
            x = ArrayReplacement.new(value == :self ? a : value)
            result = (a.send(:[]=, *args, x).equal?(x) rescue $!.class)
            [result, a.map { |v| v.equal?(x) ? :original : v }]
          end
        end
        "#,
    );
}

#[test]
fn index_assign_observes_conversion_order_and_receiver_mutation() {
    run_test_once(
        r#"
        [[-1, 1], [-1..-1], [-4, 1], [-4..1], [-9, -1], [1, 0], [1]].map do |args|
          a = [1, 2, 3]
          x = Object.new
          x.define_singleton_method(:to_ary) { a << 4; [:x] }
          result = (a.send(:[]=, *args, x).equal?(x) rescue $!.class)
          b = [1, 2, 3]
          x.define_singleton_method(:to_ary) { b.freeze; [:x] }
          frozen = (b.send(:[]=, *args, x).equal?(x) rescue $!.class)
          [result, a.map { |v| v.equal?(x) ? :original : v },
           frozen, b.frozen?, b.map { |v| v.equal?(x) ? :original : v }]
        end
        "#,
    );
}

#[test]
fn index_assign_slice_used_result() {
    // The inline store has no result register. Explicit calls can use
    // the result even when the length is an inlineable literal.
    run_test_once(
        r#"
        def direct(a, x) = a.[]=(0, 1, x)
        def indirect(a, x) = a.send(:[]=, 0, 1, x)
        a = [0]
        x = [9]
        200.times { direct(a, x); indirect(a, x) }
        [direct(a, x).equal?(x), indirect(a, x).equal?(x), a]
        "#,
    );
}

#[test]
fn index_nil_range() {
    run_tests(&[
        // Array#[] with beginless range (nil..n)
        r##"[1,2,3,4,5][nil..2]"##,
        r##"[1,2,3,4,5][nil...2]"##,
        // Array#[] with endless range (n..nil)
        r##"[1,2,3,4,5][2..nil]"##,
        r##"[1,2,3,4,5][2...nil]"##,
        // Array#[] with nil..nil
        r##"[1,2,3,4,5][nil..nil]"##,
        // Array#[] with beginless/endless using .. syntax
        r##"[1,2,3,4,5][..2]"##,
        r##"[1,2,3,4,5][...2]"##,
        r##"[1,2,3,4,5][2..]"##,
        // Array#[]= with beginless range
        r##"
        a = [1,2,3,4,5]
        a[nil..2] = [10,20]
        a
        "##,
        // Array#[]= with endless range
        r##"
        a = [1,2,3,4,5]
        a[2..nil] = [10,20]
        a
        "##,
        // Array#[]= with nil..nil
        r##"
        a = [1,2,3,4,5]
        a[nil..nil] = [10,20]
        a
        "##,
        // values_at with beginless/endless ranges
        r##"[1,2,3,4,5].values_at(..2)"##,
        r##"[1,2,3,4,5].values_at(2..)"##,
        r##"[1,2,3,4,5].values_at(nil..nil)"##,
        // Negative index beyond array size with count returns nil
        "[1, 2, 3][-10, 2]",
        // Negative index within range works normally
        "[1, 2, 3][-2, 2]",
        // Positive index beyond array size with count returns nil
        "[1, 2, 3][4, 2]",
        // At end returns empty
        "[1, 2, 3][3, 2]",
    ]);
}

#[test]
fn fill() {
    run_tests(&[
        r##"
            a = [2, 3, 4, 5]
            a.fill(100)
            a"##,
        r##"
            a = [1, 2, 3, 4]
            a.fill("a", 0..3)
            a"##,
        r##"
            a = [1, 2, 3, 4]
            a.fill("x", 1, 2)
            a"##,
        r##"
            a = [1, 2, 3, 4]
            a.fill { |i| i * 10 }
            a"##,
        r##"
            a = [1, 2, 3, 4]
            a.fill(-2) { |i| i * 10 }
            a"##,
    ]);
    // Without a block the item is required.
    run_test_error(
        r#"
            a = [1, 2, 3]
            a.fill
            a
            "#,
    );
    run_tests(&[
        // fill with range (non-block form)
        r##"
            a = [1, 2, 3, 4, 5]
            a.fill("z", 1..3)
            a"##,
        // fill with block and range
        r##"
            a = [1, 2, 3, 4]
            a.fill(0..2) { |i| i * 100 }
            a"##,
        // fill extending the array
        r##"
            a = [1, 2]
            a.fill("x", 0, 5)
            a"##,
        // fill with negative start
        r##"
            a = [1, 2, 3, 4]
            a.fill("y", -3, 2)
            a"##,
        // fill with beginless range
        r##"
            a = [1, 2, 3, 4, 5]
            a.fill("x", ..2)
            a"##,
        // fill with endless range
        r##"
            a = [1, 2, 3, 4, 5]
            a.fill("x", 2..)
            a"##,
        // fill with nil..nil range
        r##"
            a = [1, 2, 3, 4, 5]
            a.fill("x", nil..nil)
            a"##,
        // fill with block and beginless range
        r##"
            a = [1, 2, 3, 4, 5]
            a.fill(..2) { |i| i * 10 }
            a"##,
        // fill(val, start, nil) means fill to end
        r##"
            a = [0, 1, 2, 3, 4]
            a.fill(:a, 1, nil)
            a"##,
        // fill with block(start, nil) means fill to end
        r##"
            a = [0, 1, 2, 3, 4]
            a.fill(1, nil) { |i| i * 10 }
            a"##,
    ]);
}

#[test]
fn drop() {
    run_tests(&[r##"
            a = [2, 3, 4, 5]
            [a.drop(2), a.drop(100), a]
            a"##]);
}

#[test]
fn zip() {
    run_tests(&[
        r##"[1,2,3].zip([4,5,6], [7,8,9])"##,
        r##"[1,2].zip([:a,:b,:c], [:A,:B,:C,:D])"##,
        r##"[1,2,3,4,5].zip([:a,:b,:c], [:A,:B,:C,:D])"##,
        r##"
            a = []
            [1,2,3].zip([4,5,6], [7,8,9]) { |ary| a << ary }
            a
        "##,
        // zip with enumerator / non-array enumerable (uses #each fallback)
        "[1, 2, 3].zip((4..6))",
        // zip with infinite enumerator (must not hang)
        "[1, 2].zip(10.upto(Float::INFINITY))",
        // zip with shorter #each-based enumerable fills nil
        r##"
            o = Object.new
            def o.each; yield 10; end
            [1, 2].zip(o)
        "##,
    ]);
    // zip raises TypeError for non-enumerable
    run_test_error(r##"[1, 2].zip(42)"##);
}

/// Array#flatten's element probe follows CRuby's rb_check_funcall
/// protocol (respond_to? veto, respond_to_missing? gate, user
/// method_missing consult, NoMethodError re-raise rule).
#[test]
fn flatten_check_funcall_protocol() {
    run_tests(&[
        // plain BasicObject: no probe, not converted
        "bo = BasicObject.new; [bo].flatten.equal?(nil); [[bo].flatten.size, [bo].flatten[0].equal?(bo)]",
        // a user method_missing supplies to_ary
        r##"
            bo = BasicObject.new
            def bo.method_missing(name, *) = [1, 2]
            [bo].flatten
            "##,
        // a user respond_to? returning false vetoes even that
        r##"
            bo = BasicObject.new
            def bo.method_missing(name, *) = [1, 2]
            def bo.respond_to?(name, *) = false
            r1 = [bo].flatten.size
            def bo.respond_to?(name, *) = true
            [r1, [bo].flatten]
            "##,
        // respond_to_missing? => false gates the missing-dispatch
        r##"
            o = Object.new
            def o.respond_to_missing?(name, priv) = false
            def o.method_missing(name, *) = [3]
            [[o].flatten.size, [o].flatten[0].equal?(o)]
            "##,
        // respond_to_missing? => true + user method_missing converts
        r##"
            o = Object.new
            def o.respond_to_missing?(name, priv) = true
            def o.method_missing(name, *) = name == :to_ary ? [4, 5] : super
            [o].flatten
            "##,
    ]);
    // respond_to_missing? => true with only the default
    // method_missing: the default one is not consulted, so the
    // object does not convert
    run_test(
        r##"
            o = Object.new
            def o.respond_to_missing?(name, priv) = true
            [[o].flatten.size, [o].flatten[0].equal?(o)]
            "##,
    );
    // a to_ary that returns neither Array nor nil is a TypeError
    run_test_error(
        r##"
            o = Object.new
            def o.to_ary = 42
            [o].flatten
            "##,
    );
    // a to_ary returning nil means "not convertible"
    run_test(
        r##"
            o = Object.new
            def o.to_ary = nil
            [[o].flatten.size, [o].flatten[0].equal?(o)]
            "##,
    );
    // a user respond_to? => true with a real to_ary calls it
    run_test(
        r##"
            o = Object.new
            def o.respond_to?(name, *) = true
            def o.to_ary = [7, 8]
            [o].flatten
            "##,
    );
    // a method_missing raising NoMethodError for :to_ary means
    // "not convertible" when nothing claimed the object responds
    run_test(
        r##"
            o = Object.new
            def o.method_missing(name, *) = raise(NoMethodError.new("nope", name))
            [[o].flatten.size, [o].flatten[0].equal?(o)]
            "##,
    );
}

/// Array.new with a block fills the receiver incrementally: break
/// keeps the values produced so far (and returns the break value).
#[test]
fn initialize_block_break() {
    run_tests(&[
        r##"
            a = [1, 2, 3]
            a.send(:initialize, 3) { |i| break if i == 2; i.to_s }
            a
            "##,
        "Array.new(3) { break :bv }",
        "Array.new(3) { |i| i * 2 }",
    ]);
}

/// The sign of a Bignum comparator result is read natively — a
/// redefined Integer#<=> cannot interfere (rb_cmpint).
#[test]
fn sort_bignum_comparator() {
    run_test(
        r##"
            class Integer
              alias old_spaceship <=>
              def <=>(other) = raise("no")
            end
            r = [1, 2, 5, 10, 7, -4, 12].sort { |n, m| (n - m) * (2 ** 200) }
            class Integer
              alias <=> old_spaceship
            end
            r
            "##,
    );
}

/// shuffle/sample draw from the seeded global PRNG with CRuby's
/// exact consumption, so srand-seeded runs match CRuby.
#[test]
fn shuffle_sample_srand() {
    run_tests(&[
        "srand(123); %w[a b c d e f g h i j k].shuffle",
        "srand(123); a = (1..30).to_a; a.shuffle!; a",
        "srand(7); [[1,2,3,4,5,6].sample, [1,2,3].sample]",
        "%w[a b c].shuffle(random: Random.new(1))",
    ]);
}

/// `random:` is honoured by both `shuffle` and `shuffle!` — they share
/// one Fisher-Yates body, so the destructive form can no longer ignore
/// the keyword and silently draw from the global PRNG.
#[test]
fn shuffle_random_keyword() {
    run_tests(&[
        "(1..10).to_a.shuffle!(random: Random.new(1))",
        "[(1..10).to_a.shuffle(random: Random.new(1)), (1..10).to_a.shuffle!(random: Random.new(1))]",
        // One instance drives a whole shuffle and stays in step with
        // its own subsequent draws.
        "r = Random.new(42); [(1..20).to_a.shuffle(random: r), (1..20).to_a.shuffle(random: r), r.rand(100)]",
        "r = Random.new(42); [(1..20).to_a.shuffle!(random: r), (1..20).to_a.shuffle!(random: r), r.rand(100)]",
        // `Random` itself is CRuby's default argument: the global PRNG.
        "srand(9); [[1,2,3,4,5].shuffle(random: Random), [1,2,3,4,5].shuffle!(random: Random)]",
        "srand(9); [[1,2,3,4,5].shuffle, [1,2,3,4,5].shuffle!]",
        // A `Random` subclass is drawn from directly, so a redefined
        // `#rand` is bypassed (CRuby's `try_get_rnd`)...
        "class R < Random; def rand(n) = 0; end; [1,2,3,4,5].shuffle(random: R.new(1))",
        // ...while an unrelated object is duck-typed through `#rand`.
        "class Q; def initialize; @i = 0; end; def rand(n) = (@i += 1) % n; end; [1,2,3,4,5].shuffle(random: Q.new)",
        // `nil` is an argument, not "not given": `Kernel#rand` is
        // private, so the public-only dispatch raises.
        "begin; [1,2].shuffle(random: nil); rescue => e; [e.class, e.message]; end",
        "begin; [1,2].shuffle!(random: nil); rescue => e; [e.class, e.message]; end",
        // Out-of-range draws are rejected at both ends.
        "o = Object.new; def o.rand(n) = 999; begin; [1,2,3].shuffle(random: o); rescue => e; [e.class, e.message]; end",
        "o = Object.new; def o.rand(n) = -1; begin; [1,2,3].shuffle(random: o); rescue => e; [e.class, e.message]; end",
        "o = Object.new; def o.rand(n) = 'x'; begin; [1,2,3].shuffle(random: o); rescue => e; [e.class, e.message]; end",
        // A `#rand` that truncates to a valid index is accepted.
        "o = Object.new; def o.rand(n) = 0.9; [1,2,3].shuffle(random: o)",
        // Resizing self from inside `#rand` is caught; `shuffle` works
        // on a private copy and so is unaffected.
        r##"
            a = [1,2,3,4,5,6,7,8]
            o = Object.new
            o.define_singleton_method(:rand) { |n| a.clear; 0 }
            begin; a.shuffle!(random: o); rescue => e; [e.class, e.message]; end
            "##,
        r##"
            b = [1,2,3,4,5,6,7,8]
            o = Object.new
            o.define_singleton_method(:rand) { |n| b.clear; 0 }
            b.shuffle(random: o)
            "##,
        // Degenerate receivers never draw at all.
        "[[].shuffle, [1].shuffle, [].shuffle!(random: Random.new(1)), [1].shuffle!(random: Random.new(1))]",
        "begin; [1,2,3].freeze.shuffle!; rescue => e; [e.class, e.message]; end",
        "[1,2,3].freeze.shuffle.sort",
    ]);
}

#[test]
fn zip_propagates_each_errors() {
    // Pulling from an `#each`-based argument stops on StopIteration —
    // that is exhaustion — but any *other* exception is the argument's
    // own `each` failing and must reach the caller. Swallowing it padded
    // the row with nils and returned silently wrong data instead of
    // raising, which also disguised an unrelated GC failure as a bad
    // result rather than an error.
    run_test(
        r##"
            o = Object.new
            def o.each; raise "boom"; end
            begin; [1, 2].zip(o); rescue => e; [e.class, e.message]; end
            "##,
    );
    // ...including when it raises part-way through the iteration.
    run_test(
        r##"
            o = Object.new
            def o.each; yield 1; raise ArgumentError, "mid"; end
            begin; [1, 2].zip(o); rescue => e; [e.class, e.message]; end
            "##,
    );
    // A StopIteration raised by the argument's own `each` propagates
    // too: the pull collects with `each` + break (CRuby's rb_ary_zip
    // protocol), so there is no Enumerator end-of-iteration signal to
    // confuse it with.
    run_test(
        r##"
            o = Object.new
            def o.each; yield 1; raise StopIteration; end
            begin; [1, 2, 3].zip(o); rescue => e; [e.class, e.message]; end
            "##,
    );
    // Multi-value yields pack into an Array element, single values
    // stay bare, and an empty self never invokes `each` at all.
    run_tests(&[
        r##"
            o = Object.new
            def o.each; yield 1, 2; yield 3; end
            [10, 20].zip(o)
            "##,
        r##"[].zip(1.step)"##,
    ]);
}

#[test]
fn clear() {
    run_tests(&[
        r##"
            a = [2, 3, 4, 5]
            a.clear
            a"##,
        r##"[2, 3, 4, 5].inject(0) {|result, item| result + item }"##,
        r##"[2, 3, 4, 5].inject {|result, item| result + item }"##,
        r##"[2, 3, 4, 5].inject(5) {|result, item| result + item**2 }"##,
        r##"[1, 2, 3, 4, 5].inject(:+)"##,
        r##"[1, 2, 3, 4, 5].inject(10, :+)"##,
        // method name given as a String.
        r##"[10, 1, 2, 3].inject("-")"##,
        r##"[1, 2, 3].inject(10, "-")"##,
        // method name coerced with #to_str.
        r##"(n=Object.new; def n.to_str; "-"; end; [10,1,2,3].inject(n))"##,
        r##"(n=Object.new; def n.to_str; "-"; end; [1,2,3].inject(10, n))"##,
        // non-Symbol/String, no #to_str -> TypeError.
        r##"begin; [10,1,2,3].inject(Object.new); :no; rescue TypeError; :te; end"##,
        r##"begin; [1,2,3].inject(10, Object.new); :no; rescue TypeError; :te; end"##,
        // two args + block: block ignored, symbol form used.
        r##"[1, 2, 3].inject(10, :-) { raise "unused" }"##,
        // Enumerable receiver mirrors the same rules.
        r##"(class E1; include Enumerable; def each; yield 10; yield 1; yield 2; end; end; begin; E1.new.inject(Object.new); :no; rescue TypeError; :te; end)"##,
        r##"[[1,2],[3,4]].flat_map { |x| x }"##,
        r##"[1, 2, 3].flat_map { |x| x }"##,
        // block result responding to #to_ary is flattened one level.
        r##"(o=Object.new; def o.to_ary; [:a,:b]; end; [1,2].flat_map { o })"##,
        // non-Array, non-to_ary result is kept as-is.
        r##"[1, 2].flat_map { |x| x * 2 }"##,
        r##"[1, 2].collect_concat { |x| [x, x] }"##,
        // #to_ary returning non-Array, non-nil -> TypeError.
        r##"begin; o=Object.new; def o.to_ary; 5; end; [1].flat_map { o }; :no; rescue TypeError; :te; end"##,
        r##"[2, 3, 4, 5].join"##,
        r##"[2, 3, 4, 5].join("-")"##,
        // BINARY ⊔ BINARY = BINARY: rgba blob (the doom regression repro).
        // 0xFF must NOT be lossily replaced with U+FFFD.
        r##"
            s = [255, 0, 0, 255].pack("CCCC")
            v = [s, s].join
            [v.bytes, v.length, v.encoding.name]
            "##,
        // BINARY separator forces BINARY result.
        r##"
            sep = [0xff].pack("C")
            r = ["a", "b", "c"].join(sep)
            [r.bytes, r.encoding.name]
            "##,
        // BINARY ⊔ UTF-8 = BINARY (CRuby promotes to the wider, lossless one).
        r##"
            bin = [0xff, 0x80].pack("CC")
            r = [bin, "x"].join
            [r.bytes, r.encoding.name]
            "##,
        // UTF-8 (multibyte) stays UTF-8 byte-for-byte.
        r##"["あ","い","う"].join("-")"##,
        r##"["あ","い","う"].join("-").encoding.name"##,
        // Numbers (via to_s): byte content matches CRuby (don't pin encoding,
        // CRuby reports US-ASCII for ASCII-only output and we keep UTF-8).
        r##"[1,2,3].join(",")"##,
        // Single-element binary array preserves binary encoding.
        r##"[[0xff].pack("C")].join.encoding.name"##,
        // The full doom rendering pipeline shape: palette table + index map.
        r##"
            pal = [[255, 0, 0, 255].pack("CCCC"),
                   [0, 255, 0, 255].pack("CCCC"),
                   [0, 0, 255, 255].pack("CCCC")]
            indices = [0, 1, 2, 0, 1, 2]
            blob = indices.map { |i| pal[i] }.join
            [blob.bytes, blob.bytesize, blob.encoding.name]
            "##,
        // Array#* with a string argument delegates to join — same encoding rule.
        r##"
            s = [255, 0, 0, 255].pack("CCCC")
            v = [s, s] * ""
            [v.bytes, v.encoding.name]
            "##,
        r##"
            sep = [0xff].pack("C")
            r = ["a", "b"] * sep
            [r.bytes, r.encoding.name]
            "##,
        r##"[[0,1,2,3].first, [].first]"##,
        r##"
        a = [0,1,2]
        [a.first(0), a.first(1), a.first(2), a.first(3), a.first(4)]
        "##,
        r##"[[0,1,2,3].last, [].last]"##,
        r##"
        a = [0,1,2]
        [a.last(0), a.last(1), a.last(2), a.last(3), a.last(4)]
        "##,
    ]);
}

#[test]
fn flat_map_gc_safety() {
    // Regression: the accumulator used to be an unrooted Rust `Vec`, so
    // every value produced by the block was invisible to a GC triggered
    // by a later iteration. Under `gc-stress` (a collection at every
    // safepoint) the returned Array was full of freed RValues — this is
    // the optcarrot palette build (`Palette.defacto_palette`) reduced.
    run_test_once(
        r##"
        src = [[1.0, 1.0, 1.0], [1.0, 0.8, 0.81], [0.78, 0.94, 0.66], [0.79, 0.77, 0.63],
               [0.82, 0.83, 1.12], [0.81, 0.71, 0.87], [0.68, 0.79, 0.79], [0.70, 0.70, 0.70]]
        res = src.flat_map do |rf, gf, bf|
          (0...64).map { |i| [(i * rf).floor, (i * gf).floor, (i * bf).floor] }
        end
        GC.start
        [res.size, res.map { |a| a.sum }.sum]
        "##,
    );
}

#[test]
fn fetch() {
    run_tests(&[
        r##"[0,1,2,3].fetch(1)"##,
        r##"[0,1,2,3].fetch(-1)"##,
        r##"[0,1,2,3].fetch(-4)"##,
        r##"[0,1,2,3].fetch(4, 999)"##,
        r##"[0,1,2,3].fetch(-5, 999)"##,
        r##"[0,1,2,3].fetch(4) { |i| i * 10 }"##,
    ]);
    run_test_error(r##"[0,1,2,3].fetch(4)"##);
    run_test_error(r##"[0,1,2,3].fetch(-5)"##);
}

#[test]
fn take() {
    run_test_error(r##"[0,1,2,3].take(-5)"##);
    run_test_error(r##"[0,1,2,3].take(:a)"##);
    run_tests(&[
        r##"[0,1,2,3,4,5].take(3)"##,
        r##"[0,1,2,3,4,5].take(100)"##,
        r##"[0,1,2,3,4,5].take(0)"##,
        r##"
            a = [0,1,2,3,4,5];
            [a.take(3) << 5, a]
            "##,
    ]);
}

#[test]
fn sum() {
    run_test(
        r##"[[].sum, [].sum(0.0), [1, 2, 3].sum, [3, 5.5].sum, [2.5, 3.0].sum(0.0) {|e| e * e }, ["a", "b", "c"].sum("")]"##,
    );
    run_test_error("[Object.new].sum");
}

#[test]
fn array_literal_minmax_fusion() {
    // The JIT elides the Array of `[a, b].min`/`.max` and compares in
    // place (`doc/escape_analysis.md`); these run hot loops so
    // the fused code path is what's being compared against CRuby.
    run_test(
        r#"
            a, b, c = 3, 9, 5
            f, g = 1.5, -2.5
            s1, s2 = "abc", "abd"
            r = nil
            100.times do
              r = [
                [a, b].min, [b, a].min, [a, b].max, [b, a].max,
                [a].min, [].min, [].max,
                [f, g].min, [f, g].max, [a, f].min, [a, f].max,
                [s1, s2].min, [s1, s2].max,
                [a, b, c].min, [a, b, c].max,
                [1.0, 1].min.class.to_s, [1, 1.0].max.class.to_s,
              ]
            end
            r
            "#,
    );
    // Incomparable elements raise; the error must fire from the
    // fused path too.
    run_test(
        r#"
            r = nil
            100.times do
              begin
                [1, "x"].min
              rescue ArgumentError
                r = :raised
              end
            end
            r
            "#,
    );
    // Non-fusable shapes keep the normal builtin: a named receiver,
    // a block, a splat.
    run_test(
        r#"
            a, b = 3, 9
            x = [b, a]
            r = nil
            100.times do
              r = [x.min, x.max, [a, b].min { |p, q| q <=> p }, [*x, 1].min]
            end
            r
            "#,
    );
    // Redefinition takes effect (class-version deopt).
    run_test_once(
        r#"
            a, b = 3, 9
            r = []
            50.times { r << [a, b].min }
            class Array
              def min = :redefined
            end
            50.times { r << [a, b].min }
            [r.first, r.last]
            "#,
    );
}

#[test]
fn min() {
    run_test(
        r##"
            [[].min, [1,2,-42].min, [-42.4242, 100, 9999999999999999999999999999999].min]
            "##,
    );
    run_test_error("[1,:hh].min");
    run_test_error("[Float::NAN, Float::NAN].min");
}

#[test]
fn max() {
    run_test(
        r##"
            [[].max, [1,2,-42].max, [-42.4242, 100, 9999999999999999999999999999999].max]
            "##,
    );
    run_test_error("[1,:hh].max");
    run_test_error("[Float::NAN, Float::NAN].max");
}

#[test]
fn partition() {
    run_tests(&[r##"[10, 9, 8, 7, 6, 5, 4, 3, 2, 1, 0].partition {|i| i % 3 == 0 }"##]);
}

#[test]
#[cfg_attr(
    target_os = "macos",
    ignore = "CRuby's Array#sort is documented unstable (introsort tie-breaking); \
                  monoruby uses a stable merge sort. They diverge on equal Integer/\
                  Float pairs like [100, 100, 100.0] — verified against CRuby 4.0.2 \
                  as well, so it is not a Ruby-version drift. The test input is \
                  inherently order-sensitive; the Linux CI Ruby happens to land on \
                  monoruby's order for these specific values."
)]
fn sort() {
    run_tests(&[
        r##"
            res = []
            a = []
            a.sort!
            res << a
            a = [1,2,-42]
            a.sort!
            res << a
            a = [999999999999999999999999999999, -42.4242, 100, 100.001, -555, 0.0, 100, 76543, 100.0, -12, 25.24, 777777777, 0.0, 29.2, -1, 13, 5790, -17.58, -852, 0.1, 6.66, -100, -7890123]
            a.sort!
            res << a
            res
            "##,
        r##"
            a = [999999999999999999999999999999, -42.4242, 100, 100.001, -555, 0.0, 100, 76543, 100.0]
            res = a.sort
            [res, a]
            "##,
    ]);
    run_test_error("[1,:hh].sort!");
    run_test_error("[1,:hh].sort");
    run_test_error("[Float::NAN, Float::NAN].sort!");
    run_test_error("[Float::NAN, Float::NAN].sort");
    run_tests(&[
        r#"
        fruits = %w{apple pear fig}
        fruits.sort_by! { |word| word.length }
        fruits
        "#,
        r#"
        fruits = %w{apple pear fig}
        new_fruits = fruits.sort_by { |word| word.length }
        [fruits, new_fruits]
        "#,
        r##"
        ary2 = ["9", "7", "10", "11", "8"]
        [ary2.sort{|a, b| a.to_i <=> b.to_i }, ary2]
        "##,
        r##"
        ary2 = ["9", "7", "10", "11", "8"]
        [ary2.sort, ary2]
        "##,
        r##"
        ary2 = ["9", "7", "10", "11", "8"]
        ary2.sort!{|a, b| a.to_i <=> b.to_i }
        ary2
        "##,
        r##"
        ary2 = ["9", "7", "10", "11", "8"]
        ary2.sort!
        ary2
        "##,
        // Enumerable#sort (delegates to to_a.sort)
        "[1,2,3].permutation(2).to_a.sort",
        "[1,2].repeated_combination(2).to_a.sort",
        "[1,2].repeated_permutation(2).to_a.sort",
        "[3,1,2].each.sort { |a,b| b <=> a }",
    ]);
}

#[test]
fn group_by() {
    run_tests(&[
        r##"
            [*(1..6)].group_by {|i| i%3}
        "##,
        // GC-rooting regression: when keys and bucket arrays returned by
        // the block are heap-allocated, every block invocation can
        // trigger a collection (under `--features gc-stress`). Previously
        // the partial result Hash was held only in a Rust local and the
        // builtin worked around it by disabling GC; the rooted version
        // must keep both the Hash and freshly-allocated bucket arrays
        // alive throughout.
        r##"
            (1..50).to_a.group_by { |i| "k#{i % 7}" }
        "##,
        // GC-rooting regression: each `to_s` call returns a freshly
        // allocated heap String. Under `--features gc-stress` the old
        // `pairs: Vec<(Value, Value)>` collection loop would let GC
        // reclaim earlier keys before sorting saw them.
        r##"
            (1..50).to_a.sort_by { |i| i.to_s }
        "##,
        r##"
            ary = (1..50).to_a
            ary.sort_by! { |i| (i * 31).to_s }
            ary
        "##,
        // sort with comparator block where the block also allocates;
        // exercises the temp_push of the freshly-built copy in
        // Array#sort.
        r##"
            ary = (1..30).to_a.shuffle(random: Random.new(42))
            ary.sort { |a, b| a.to_s <=> b.to_s }
        "##,
        r##"
        x = 100
        [2, 3, 4, 5].each do |y|
          x += y
        end
        x
        "##,
        r##"
        x = []
        [2, 3, 4, 5].reverse_each do |y|
          x << y
        end
        x
        "##,
        r##"
        x = 100
        [2, 3, 4, 5].each_with_index do |item, index|
          x += item * 7 + index
        end
        x
        "##,
        r##"[1,2,3,4,5].select { |num| num.even? }"##,
        r##"[1,2,3,4,5].select(&:even?)"##,
        r##"[1,2,3,4,5].reject { |num| num.even? }"##,
        r##"[1,2,3,4,5].reject { true }"##,
        r##"[1,2,3,4,5].reject(&:even?)"##,
        r##"a=[1,2,3,4,5]; a.reject! { |num| num.even? }; a"##,
        r##"a=[1,2,3,4,5]; a.reject! { true }; a"##,
        r##"a=[1,2,3,4,5]; a.reject! { false }; a"##,
        r##"a=[1,2,3,4,5]; a.reject!(&:even?); a"##,
        r##"a=[1,2,3,4,5]; a.delete_if { |num| num.even? }; a"##,
        r##"a=[1,2,3,4,5]; a.delete_if { true }; a"##,
        r##"a=[1,2,3,4,5]; a.delete_if { false }; a"##,
        r##"a=[1,2,3,4,5]; a.delete_if(&:even?); a"##,
        r##"
        a = %w{ a b c d e f }
        b = a.select! {|v| v =~ /[a-z]/ }   # => nil
        [a, b] # => [["a", "b", "c", "d", "e", "f"], nil]
        "##,
        r##"
        a = %w{ a b c d e f }
        b = a.select! {|v| v =~ /[c-e]/ }
        [a, b]
        "##,
        r##"
        x = 10
        a = [2, 3, 4, 5, 6, 7, 8]
        res = a.map do |y|
          x + y
        end
        [res, a]
        "##,
        r##"
        x = 10
        a = [2, 3, 4, 5, 6, 7, 8]
        res = a.map! do |y|
          x + y
        end
        [res, a]
        "##,
        // Size == receiver length for the "yield once per element"
        // family. `run_tests` compares each expression's result
        // against CRuby.
        "[1,2,3,4].each.class",
        "[1,2,3,4].each.size",
        "[1,2,3,4].reverse_each.class",
        "[1,2,3,4].reverse_each.size",
        "[1,2,3,4].each_with_index.class",
        "[1,2,3,4].each_with_index.size",
        "[1,2,3,4].each_index.class",
        "[1,2,3,4].each_index.size",
        "[1,2,3,4].map.class",
        "[1,2,3,4].map.size",
        "[1,2,3,4].collect.size",
        "[1,2,3,4].map!.class",
        "[1,2,3,4].map!.size",
        "[1,2,3,4].collect!.size",
        "[1,2,3,4].select.class",
        "[1,2,3,4].select.size",
        "[1,2,3,4].filter.size",
        "[1,2,3,4].find_all.size",
        "[1,2,3,4].select!.class",
        "[1,2,3,4].select!.size",
        "[1,2,3,4].filter!.size",
        "[1,2,3,4].reject.class",
        "[1,2,3,4].reject.size",
        "[1,2,3,4].reject!.class",
        "[1,2,3,4].reject!.size",
        "[1,2,3,4].delete_if.class",
        "[1,2,3,4].delete_if.size",
        "[1,2,3,4].keep_if.class",
        "[1,2,3,4].keep_if.size",
        "[1,2,3,4].sort_by.class",
        "[1,2,3,4].sort_by.size",
        "[1,2,3,4].sort_by!.class",
        "[1,2,3,4].sort_by!.size",
        "[1,2,3,4].group_by.class",
        "[1,2,3,4].group_by.size",
        "[1,2,3,4].filter_map.class",
        "[1,2,3,4].filter_map.size",
        // `find_index` short-circuits, so CRuby reports `nil` size.
        "[1,2,3,4].find_index.size",
        // Empty receiver still returns an Enumerator with size 0.
        "[].each.size",
        "[].map.size",
        "[].select.size",
        // combination / repeated_combination: binomial coefficients
        // with the CRuby edge cases (k < 0 ⇒ 0, k == 0 ⇒ 1, k > size
        // ⇒ 0 for combination but k > size is valid for
        // repeated_combination).
        // C(4, k)
        "[1,2,3,4].combination(0).size",
        // => 1
        "[1,2,3,4].combination(1).size",
        // => 4
        "[1,2,3,4].combination(2).size",
        // => 6
        "[1,2,3,4].combination(3).size",
        // => 4
        "[1,2,3,4].combination(4).size",
        // => 1
        "[1,2,3,4].combination(5).size",
        // => 0 (k > size)
        "[1,2,3,4].combination(-1).size",
        // => 0
        "[].combination(0).size",
        // => 1
        "[].combination(1).size",
        // => 0
        // repeated_combination: C(size + k - 1, k)
        "[1,2,3].repeated_combination(0).size",
        // => 1
        "[1,2,3].repeated_combination(1).size",
        // => 3
        "[1,2,3].repeated_combination(2).size",
        // => 6
        "[1,2,3].repeated_combination(3).size",
        // => 10
        "[1,2,3].repeated_combination(-1).size",
    ]);
}

#[test]
fn group_by_2() {
    run_tests(&[
        // => 0
        "[].repeated_combination(0).size",
        // => 1
        "[].repeated_combination(1).size",
        // permutation / repeated_permutation: descending factorial /
        // size**k. `Array#permutation` argument is optional (defaults
        // to size).
        // P(4, k)
        "[1,2,3,4].permutation.size",
        // => 24
        "[1,2,3,4].permutation(0).size",
        // => 1
        "[1,2,3,4].permutation(1).size",
        // => 4
        "[1,2,3,4].permutation(2).size",
        // => 12
        "[1,2,3,4].permutation(3).size",
        // => 24
        "[1,2,3,4].permutation(4).size",
        // => 24
        "[1,2,3,4].permutation(5).size",
        // => 0 (k > size)
        "[1,2,3,4].permutation(-1).size",
        // => 0
        "[].permutation(0).size",
        // => 1
        "[].permutation(2).size",
        // => 0
        // repeated_permutation: size ** k
        "[1,2,3].repeated_permutation(0).size",
        // => 1
        "[1,2,3].repeated_permutation(1).size",
        // => 3
        "[1,2,3].repeated_permutation(2).size",
        // => 9
        "[1,2,3].repeated_permutation(4).size",
        // => 81
        "[1,2,3].repeated_permutation(-1).size",
        // => 0
        "[].repeated_permutation(0).size",
        // => 1
        "[].repeated_permutation(2).size",
        // Block-less Enumerator round-trips: `.each` should iterate
        // back to the original array so the size and yields stay in
        // sync — guards against the size hint accidentally short-
        // circuiting the actual iteration.
        "[1,2,3].each.to_a",
        "[1,2,3].map.each.to_a",
        "[1,2,3].select.to_a",
        "[1,2,3].combination(2).to_a",
        "[1,2,3].permutation(2).to_a.sort",
        r#"[5,  6, 7].all? {|v| v > 0 }"#,
        r#"[5, -1, 7].all? {|v| v > 0 }"#,
        r#"[5, -1, 7].all?"#,
        r#"[5, nil, 7].all?"#,
        r#"[5, -1, false].all?"#,
        r#"[nil, false].all?"#,
        r#"[1, 2, 3].all?(Integer)"#,
        r#"[1, "a", 3].all?(Integer)"#,
        r#"[].all?(Integer)"#,
        r#"[5,  6, 7].any? {|v| v > 0 }"#,
        r#"[5, -1, 7].any? {|v| v > 0 }"#,
        r#"[5, -1, 7].any?"#,
        r#"[5, nil, 7].any?"#,
        r#"[5, -1, false].any?"#,
        r#"[nil, false].any?"#,
        r#"[1, "a", 3].any?(String)"#,
        r#"[1, 2, 3].any?(String)"#,
        r##"
            a = [1, 2, 3, 4, 5]
            [a.pop(2), a]"##,
        r##"
            a = [1, 2, 3]
            [a.pop(0), a]"##,
        r##"
            a = [1, 2, 3]
            [a.pop(10), a]"##,
        r#"[1, 2, 3, 4, 5].find {|i| i % 3 == 0 }"#,
        r#"[2, 2, 2, 2, 2].find {|i| i % 3 == 0 }"#,
        r#"['aa', 'bb', 'cc', 'dd', 'ee'].grep(/[bc]/)"#,
        //run_test(r#"Array.instance_methods.grep(/gr/)"#);
        r#"['aa', 'bb', 'cc', 'dd', 'ee'].grep(/[bc]/) {|s| s.upcase }"#,
        r#"[1, 2, 3, 4, 5].grep(Integer) {|n| n * 2 }"#,
        r#"[1, 'a', 2, 'b'].grep(String)"#,
    ]);
}

#[test]
fn detect_find_ifnone() {
    run_tests(&[
        // ifnone proc is called (with no args) when nothing matches.
        r#"[].find(-> { "yay" }) { |e| true }"#,
        r#"[1, 2, 3].detect(-> { 99 }) { |e| e > 5 }"#,
        // A matching element short-circuits before ifnone.
        r#"[1, 2, 3].find(-> { 99 }) { |e| e == 2 }"#,
        // nil ifnone behaves like the no-arg form (returns nil).
        r#"[1, 2, 3].find(nil) { |e| e > 5 }.inspect"#,
        r#"[].find { |e| true }.inspect"#,
    ]);
}

#[test]
fn rfind() {
    run_tests(&[
        // Scans from the end, returns the last match.
        r#"[1, 2, 3, 4, 5].rfind { |x| x % 2 == 0 }"#,
        r#"[1, 2, 3].rfind { |x| false }.inspect"#,
        // Reverse iteration order and short-circuit from the end.
        r#"v = []; [1, 2, 3].rfind { |x| v << x; false }; v"#,
        r#"v = []; [1, 2, 3, 4, 5].rfind { |x| v << x; x == 3 }; v"#,
        // ifnone proc: called (once) only when nothing matches.
        r#"[1, 2, 3].rfind(-> { "z" }) { |x| false }"#,
        r#"[1, 2, 3].rfind(-> { raise }) { |x| x == 3 }"#,
        r#"[1, 2, 3].rfind(nil) { |x| false }.inspect"#,
        // Does not destructure array elements.
        r#"[[1, 2], [3, 4]].rfind { |e| e == [1, 2] }"#,
        // Rechecks the array size: clearing mid-iteration stops it.
        r#"a = [4, 2, 1, 5, 1, 3]; seen = []; a.rfind { |x| seen << x; a.clear; false }; seen"#,
    ]);
}

#[test]
fn find_rfind_no_block_enumerator() {
    run_tests(&[
        // No block → Enumerator (size nil), replaying find/rfind.
        r#"[1, 2, 3].find.class.name"#,
        r#"[1, 2, 3].rfind.class.name"#,
        r#"[1, 2, 3].find.size.inspect"#,
        r#"[1, 2, 3].find { |x| x == 2 }"#,
        r#"[1, 2, 3].rfind.each { |x| x == 2 }"#,
        // The ifnone proc is carried by the enumerator.
        r#"[1, 2, 3].rfind(-> { "z" }).each { |x| false }"#,
        r#"[1, 2, 3].find(-> { "z" }).each { |x| false }"#,
    ]);
}

#[test]
fn each_with_object_enumerator_forwards_memo() {
    // Without a block, `each_with_object(memo)` returns an
    // Enumerator that still threads `memo` through `.each`.
    run_test(
        r#"
            acc = []
            initial = []
            e = [1, 2, 3].each_with_object(initial)
            r = e.each { |elem, obj| acc << elem }
            [r.equal?(initial), acc]
            "#,
    );
}

#[test]
fn include() {
    run_test_with_prelude(
        r#"
            [a.include?("b"), a.include?("z")]
        "#,
        r#"
            a = ["a","b","c"]
        "#,
    );
}

#[test]
fn reverse() {
    run_tests(&[
        r#"
            a = [1, 2, 3, 4, 5]
            [a.reverse, a]
        "#,
        r#"
            a = [1, 2, 3, 4, 5]
            a.reverse!
            a
        "#,
    ]);
}

#[test]
fn transpose() {
    run_tests(&[r#"[[1,2],[3,4],[5,6]].transpose"#, r#"[].transpose"#]);
    run_test_error(r#"[1,2,3].transpose"#);
    run_test_error(r#"[[1,2],[3,4,5],[6,7]].transpose"#);
}

#[test]
fn rotate() {
    run_tests(&[
        r#"
        a = ["a","b","c","d"]
        [a.rotate, a]
        "#,
        r#"
        a = ["a","b","c","d"]
        [a.rotate(2), a]
        "#,
        r#"
        a = ["a","b","c","d"]
        [a.rotate(-3), a]
        "#,
        r#"
        a = []
        b = a.rotate
        [a, b, a.object_id == b.object_id]
        "#,
        r#"
        a = ["a","b","c","d"]
        [a.rotate!, a]
        "#,
        r#"
        a = ["a","b","c","d"]
        [a.rotate!(2), a]
        "#,
        r#"
        a = ["a","b","c","d"]
        [a.rotate!(-3), a]
        "#,
        r#"
        a = []
        b = a.rotate!
        [a, b, a.object_id == b.object_id]
        "#,
    ]);
}

#[test]
fn product() {
    run_tests(&[
        r#"[1,2,3].product([4,5])"#,
        r#"[1,2].product([1,2])"#,
        r#"[1,2].product([3,4],[5,6])"#,
        r#"[1,2].product()"#,
        r#"[1,2].product([])"#,
        r#"
            a = []
            [1,2,3].product([4,5]) {|e| a << e} # => [1,2,3]
            a # => [[1,4],[1,5],[2,4],[2,5],[3,4],[3,5]]
            "#,
    ]);
    run_test_error(r#"[1,2].product(1,2,3)"#);
}

#[test]
fn hash_mixes_element_hash_value() {
    run_tests(&[
        // Array#hash sends `#hash` to each element and mixes the resulting
        // integer, so an element whose `#hash` returns another object is
        // coerced via `#to_int` and hashes identically to the underlying
        // value. A numeric element must therefore mix its `Integer#hash` /
        // `Float#hash` digest (of the value), not its raw tagged bits.
        r#"
            x = 1.hash
            o = Object.new
            o.define_singleton_method(:hash) { x }
            [1].hash == [o].hash
            "#,
        r#"
            x = 2.5.hash
            o = Object.new
            o.define_singleton_method(:hash) { x }
            [2.5].hash == [o].hash
            "#,
        // Structural equality still implies hash equality for numeric content.
        r#"[[1, 2.0, 3].hash == [1, 2.0, 3].hash, [1].hash != [2].hash]"#,
    ]);
}

#[test]
fn product_coerces_arg_via_method_missing() {
    // An argument that answers `#to_ary` only through `method_missing`
    // (no defined `to_ary`) is still coerced, matching CRuby.
    run_test(
        r#"
            ar = Object.new
            def ar.method_missing(name, *a); name == :to_ary ? [2, 3] : super; end
            [1].product(ar)
            "#,
    );
    // A non-coercible argument is still a TypeError.
    run_test(r#"begin; [1].product(5); rescue TypeError; :te; end"#);
    // An argument whose `#to_ary` returns a non-Array raises a TypeError.
    run_test(
        r#"ar = Object.new; def ar.to_ary; 5; end; begin; [1].product(ar); rescue TypeError; :te2; end"#,
    );
}

#[test]
fn intersect() {
    run_tests(&[
        r#"
            a = [ "1", "2", "3" ]
            b = [ "3", "4", "5" ]
            c = [ "5", "6", "7" ]
            [
                a.intersect?(b),  # => true
                a.intersect?(c)   # => false
            ]
        "#,
        r#"["a", "b", "c"].intersect?([ "c", "d", "e" ])"#,
        r#"["a", "b", "c"].intersect?([ "d", "e", "f" ])"#,
    ]);
}

#[test]
fn union() {
    run_tests(&[
        r#"["a", "b", "c"].union([ "c", "d", "a" ])"#,
        r#"["a"].union(["e", "b"], ["a", "c", "b"])"#,
        r#"["a"].union"#,
    ]);
    run_test_error(r#"["a"].union([], 100)"#);
}

#[test]
fn uniq() {
    run_tests(&[
        r#"
        a = [1, 3, 2, 2.0, "2", "3", 3]
        b = a.uniq
        [a, b]
        "#,
        r#"
        a = [1, 3, 2, 2.0, "2", "3", 3]
        b = a.uniq {|n| n.to_s }
        [a, b]
        "#,
        r#"
        a = [1, 3, 2, 2.0, "2", "3", 3]
        a.uniq!
        a
        "#,
        r#"
        a = [1, 3, 2, 2.0, "2", "3", 3]
        a.uniq! {|n| n.to_s }
        a
        "#,
        r#"[*(0..20)].shuffle!.shuffle!().sum"#,
        r#"
        a = [ "a", "b", "c", "d", "e", "f", "g", "h" ]
        b = a.slice!(2, 3)
        [a, b]
        "#,
        r#"
        a = [ "a", "b", "c", "d", "e", "f", "g", "h" ]
        b = a.slice!(-5, 3)
        [a, b]
        "#,
        r#"
        a = [ "a", "b", "c", "d", "e", "f", "g", "h" ]
        b = a.slice!(-200, 3)
        [a, b]
        "#,
        r#"
        a = [ "a", "b", "c", "d", "e", "f", "g", "h" ]
        b = a.slice!(2, -200)
        [a, b]
        "#,
        r#"
        a = [ "a", "b", "c", "d", "e", "f", "g", "h" ]
        b = a.slice!(2..3)
        [a, b]
        "#,
        r#"
        a = [ "a", "b", "c", "d", "e", "f", "g", "h" ]
        b = a.slice!(2...5)
        [a, b]
        "#,
        r#"
        a = [ "a", "b", "c", "d", "e", "f", "g", "h" ]
        b = a.slice!(-100..3)
        [a, b]
        "#,
        r#"
        a = [ "a", "b", "c", "d", "e", "f", "g", "h" ]
        b = a.slice!(2..-100)
        [a, b]
        "#,
        r#"
        a = [ "a", "b", "c", "d", "e", "f", "g", "h" ]
        b = a.slice!(2..1)
        [a, b]
        "#,
        r#"
        a = [ "a", "b", "c", "d", "e", "f", "g", "h" ]
        b = a.slice!(-100..-30)
        [a, b]
        "#,
        // slice! with beginless range
        r#"
        a = [ "a", "b", "c", "d", "e" ]
        b = a.slice!(..2)
        [a, b]
        "#,
        // slice! with endless range
        r#"
        a = [ "a", "b", "c", "d", "e" ]
        b = a.slice!(2..)
        [a, b]
        "#,
        // slice! with nil..nil
        r#"
        a = [ "a", "b", "c", "d", "e" ]
        b = a.slice!(nil..nil)
        [a, b]
        "#,
        // `Array#[]` and `Array#slice` accept an
        // `Enumerator::ArithmeticSequence` as a stride-aware index
        // (the native sequence slice takes precedence over to_int).
        "[10, 20, 30, 40, 50][(0..).step(2)]",
        "[10, 20, 30, 40, 50][(0..-1).step(2)]",
        "[10, 20, 30, 40, 50][(1..3).step(1)]",
        "[10, 20, 30, 40, 50][(0..3).step(2)]",
        // Negative step walks backwards from begin.
        "[10, 20, 30, 40, 50][(4..0).step(-1)]",
        // Same dispatch via `Array#slice`.
        "[10, 20, 30, 40, 50].slice((0..3).step(2))",
        "[1, 2, 3].slice((0..).step(2))",
        // `Range#%` produces the same kind of AS.
        "[10, 20, 30, 40, 50][(0..-1).%(2)]",
        // Manually-attached singleton method on a plain AS.
        r#"
              aseq = (0..-1).step(2)
              aseq.define_singleton_method(:foo) { :foo }
              [10, 20, 30, 40, 50][aseq]
            "#,
        // `Range#%` already calls `define_singleton_method(:inspect)`
        // internally, so this is the natural-occurring version of
        // the case above.
        "[10, 20, 30, 40, 50][(0..-1).%(2)]",
        r#"[*(0..100)].pack("C*")"#,
        r#"[0x12345678].pack("I")"#,
        r#"[0x12345678].pack("N")"#,
        r#"
            buf = "hello".b
            [3.14].pack("E", buffer: buf)
            [buf.bytesize, buf[0, 5]]
            "#,
        r#"
            buf = "".b
            buf << 0x08
            [42].pack("C", buffer: buf)
            buf.bytes.to_a
            "#,
        r#"[1,2,3].pack("L3").unpack("L3")"#,
        r#"[1,2,3,4,5].pack("L*").unpack("L*")"#,
        r#"[1,2,3].pack("S3").unpack("S3")"#,
        r#"[1,2,3,4].pack("C4").unpack("C4")"#,
        r#"[1,2,3].pack("Q2").unpack("Q2")"#,
        r#"[0x1234, 0x5678].pack("n2").unpack("n2")"#,
        r#"[0x12345678, 0xdeadbeef].pack("V2").unpack("V2")"#,
        r#"[0x1234].pack("s<").unpack("s<")"#,
        r#"[0x1234].pack("s>").unpack("s>")"#,
        r#"[0x12345678].pack("l<").unpack("l<")"#,
        r#"[0x12345678].pack("l>").unpack("l>")"#,
        r#"[0x123456789ABCDEF0].pack("q<").unpack("q<")"#,
        r#"[0x123456789ABCDEF0].pack("q>").unpack("q>")"#,
        r#"[0x1234].pack("S<").unpack("S<")"#,
        r#"[0x1234].pack("S>").unpack("S>")"#,
        r#"[0x12345678].pack("L<").unpack("L<")"#,
        r#"[0x12345678].pack("L>").unpack("L>")"#,
        // l!/L! — native long is 64-bit on x86-64
        r#"[0x123456789ABCDEF0].pack("l!").unpack("l!")"#,
        r#"[0x123456789ABCDEF0].pack("L!").unpack("L!")"#,
        // s!/S! — native short is still 16-bit
        r#"[0x1234].pack("s!").unpack("s!")"#,
        r#"[0x1234].pack("S!").unpack("S!")"#,
        // i!/I! — native int is still 32-bit
        r#"[0x12345678].pack("i!").unpack("i!")"#,
        r#"[0x12345678].pack("I!").unpack("I!")"#,
        // _ modifier is equivalent to !
        r#"[0x123456789ABCDEF0].pack("l_").unpack("l_")"#,
        r#"[0x123456789ABCDEF0].pack("L_").unpack("L_")"#,
        // j/J — pointer-sized integer (64-bit on x86-64)
        r#"[42].pack("j").unpack("j")"#,
        r#"[42].pack("J").unpack("J")"#,
        r#"[-1].pack("j").unpack("j")"#,
        r#"[123456789].pack("J").unpack("J")"#,
        // Whitespace between directives should be ignored
        r#"[1, 2].pack("C C").unpack("C C")"#,
        r#"[1, 2, 3].pack("C  C\tC").unpack("CCC")"#,
        // Comments should be ignored (# to end of line)
        r#"[1, 2].pack("C #comment\nC").unpack("CC")"#,
        r#"["10110001"].pack("b8").unpack("b8")"#,
        r#"["10110001"].pack("B8").unpack("B8")"#,
        r#"["1011"].pack("b4").unpack("b8")"#,
        r#"["1011"].pack("B4").unpack("B8")"#,
        r#"["10110001010"].pack("b*").unpack("b*")"#,
        r#"["10110001010"].pack("B*").unpack("B*")"#,
        r#"[65, 66, 67].pack("U3")"#,
        r#"[0x3042, 0x3044].pack("U*")"#,
        r#"[65, 0x3042, 0x1F600].pack("U*").unpack("U*")"#,
        r#""ABC".unpack("U3")"#,
        // `U` produces UTF-8; `M` / `m` / `u` produce US-ASCII;
        // mixing a binary directive with text falls to ASCII-8BIT
        // (the only encoding compatible with arbitrary bytes);
        // pure-binary template stays ASCII-8BIT.
        r#"[65, 0x3042].pack("U*").encoding.name"#,
        r#"[128].pack("U").encoding.name"#,
        r#"["abc"].pack("M").encoding.name"#,
        r#"["abc"].pack("m").encoding.name"#,
        r#"["abc"].pack("u").encoding.name"#,
    ]);
}

#[test]
fn uniq_2() {
    run_tests(&[
        r#"["x", 65].pack("a*U").encoding.name"#,
        r#"[65, 66, 67].pack("CCC").encoding.name"#,
        // `pack("U")` extends past U+10FFFF using the extended
        // UTF-8 byte pattern (CRuby parity). 4-byte form covers
        // up to 0x1FFFFF; 5-/6-byte forms cover up to 2^31-1 /
        // 2^32-1.
        r#"[0x110000].pack("U").bytes"#,
        r#"[0x1FFFFF].pack("U").bytes"#,
    ]);
}

#[test]
fn pack_utf8_range_errors() {
    // CRuby raises `RangeError` (not `ArgumentError`) for
    // negative input or values > 2^32-1.
    run_test_error(r#"[-1].pack("U")"#);
    run_test_error(r#"[0x100000000].pack("U")"#);
}

#[test]
fn pack_base64_uuencode_line_length() {
    run_tests(&[
        // Counts of `1` and `2` are smaller than the 3-byte
        // Base64/uuencode group and CRuby clamps them to the
        // default 45. `0` means "no line breaks". `>= 3` is
        // honoured verbatim.
        r#"["abcdef"].pack("m1")"#,
        r#"["abcdef"].pack("m2")"#,
        r#"["abcdef"].pack("m3")"#,
        r#"["abcdef"].pack("m0")"#,
        r#"["abcdef"].pack("u1")"#,
        r#"["abcdef"].pack("u3")"#,
    ]);
}

#[test]
fn pack_hex_alpha_and_x_star() {
    run_tests(&[
        // H/h: an ASCII letter contributes `(c + 9) & 0x0F`, so a
        // non-hex letter like 'H' (⇒ 1) wraps like a-f/A-F do.
        r#"["H"].pack("H")"#,
        r#"["H"].pack("h")"#,
        r#"["z"].pack("H")"#,
        r#"["G"].pack("h")"#,
        // Non-letters keep using their low nibble.
        r#"[":"].pack("H")"#,
        r#"["^"].pack("H")"#,
        // `X*` is a no-op; `X`/`Xn` remove bytes.
        r#"[1, 2, 3].pack("C2X*C")"#,
        r#"[1, 2, 3].pack("C3X")"#,
        r#"[1, 2, 3].pack("C3X2")"#,
    ]);
}

#[test]
fn pack_w_bignum_and_u_line_length() {
    run_tests(&[
        // `w` (BER) handles Bignums, not just longs.
        r#"[2 ** 65].pack("w").bytes"#,
        r#"[0].pack("w").bytes"#,
        r#"[9999].pack("w").bytes"#,
        r#"[2 ** 128 + 12345].pack("w").bytes"#,
        // `u` per-line byte count floors to a multiple of 3.
        r#"["abcdefghijklm"].pack("u7")"#,
        r#"["abcdefghijklmnop"].pack("u5")"#,
        r#"["abcdefghijklmnop"].pack("u9")"#,
    ]);
}

#[test]
fn pack_buffer_append_fast_path() {
    run_tests(&[
        // Append-only templates (no `@`/`X`) take the fast path that
        // extends the buffer in place instead of rebuilding it.
        r#"[65, 66].pack("cc", buffer: "abc".dup)"#,
        r#"[3.14].pack("E", buffer: "".b).bytes"#,
        r#"b = "".b; 100.times { [3.14].pack("E", buffer: b) }; b.bytesize"#,
        // The buffer's encoding is preserved; appending a byte that is
        // invalid in it degrades valid_encoding?, appending ASCII keeps it.
        r#"b = "あ".dup; [255].pack("C", buffer: b); [b.encoding.to_s, b.valid_encoding?]"#,
        r#"b = "あ".dup; [65].pack("C", buffer: b); [b, b.valid_encoding?]"#,
        // `X` with a count reaches back into the buffer's own bytes
        // (the seeded slow path).
        r#"[65].pack("X2C", buffer: "12345".dup)"#,
        // `X*` is a no-op (count 0) and keeps the fast path.
        r#"[65].pack("X*C", buffer: "123".dup)"#,
        // `@*` means `@0` in CRuby: rewind to position 0, discarding
        // the seeded buffer content.
        r#"[65].pack("@*C", buffer: "123".dup)"#,
        r#"["ab", 65].pack("a2@*C")"#,
        r#"["abc"].pack("a3@*")"#,
    ]);
}

#[test]
fn pack_buffer_offset_and_type() {
    run_tests(&[
        // The buffer seeds the output; `@` rewinds within it.
        r#"[65, 66, 67].pack("@3ccc", buffer: "123456".dup)"#,
        r#"[65, 66, 67].pack("@6ccc", buffer: "123".dup)"#,
        r#"[65, 66, 67].pack("@3ccc", buffer: "1234567890".dup)"#,
        r#"[65, 66, 67].pack("ccc", buffer: "123".dup)"#,
        // Returns the same buffer object.
        r#"b = +"x"; [65].pack("C", buffer: b).equal?(b)"#,
        // A non-String buffer is a TypeError with CRuby's message.
        r#"begin; [1].pack("C", buffer: []); rescue TypeError => e; e.message; end"#,
    ]);
}

#[test]
fn pack_base64_uuencode_nil_raises() {
    // `m` and `u` reject nil with TypeError (used to silently
    // treat nil as "").
    run_test_error(r#"[nil].pack("m")"#);
    run_test_error(r#"[nil].pack("u")"#);
}

#[test]
fn pack_hex_non_hex_low_nibble() {
    run_tests(&[
        // CRuby contributes the low nibble of non-hex characters
        // (`s[i] & 0x0F`), not zero. `^` is 0x5E → low nibble 0xE.
        // `["^"].pack("H")` ⇒ `"\xE0"` (was `"\x00"`).
        r#"["^"].pack("H").bytes"#,
        r#"["^"].pack("h").bytes"#,
        r##"a = [1,2,[3,4,[5,6],7],8]; [a.flatten, a]"##,
        r##"[1,2,[3,4,[5,6],7],8].flatten(nil)"##,
        r##"[1,2,[3,4,[5,6],7],8].flatten(-1)"##,
        r##"[1,2,[3,4,[5,6],7],8].flatten(0)"##,
        r##"[1,2,[3,4,[5,6],7],8].flatten(1)"##,
        r##"a = [1,2,[3,4,[5,6],7],8]; [a.flatten!, a]"##,
        r##"a = [1,2,[3,4,[5,6],7],8]; [a.flatten!(nil), a]"##,
        r##"a = [1,2,[3,4,[5,6],7],8]; [a.flatten!(-1), a]"##,
        r##"a = [1,2,[3,4,[5,6],7],8]; [a.flatten!(0), a]"##,
        r##"a = [1,2,[3,4,[5,6],7],8]; [a.flatten!(1), a]"##,
        r##"
        ary = [1, nil, 2, nil, 3, nil]
        [ary.compact, ary]
        "##,
        r##"
        ary = [1, nil, 2, nil, 3, nil]
        [ary.compact!, ary]
        "##,
        r##"
        ary = [1, 2, 3]
        [ary.compact!, ary]
        "##,
        r##"
        res = []
        a = [1, 2, 3, 2.0, 1]
        res << a.delete(2)
        res << a
        res << a.delete(1) {"wow"}
        res << a.delete(1) {"wow"}
        res << a
        res
        "##,
        r##"
        res = []
        a = [1, 2, 3, 2.0, 1]
        res << a.delete_at(7)
        res << a.delete_at(-10)
        res << a.delete_at(3)
        res << a.delete_at(-1)
        res << a
        res
        "##,
        r##"[1, 0, 0, 1, 0].index(1) "##,
        r##"[1, 0, 0, 0, 0].index(1) "##,
        r##"[0, 0, 0, 0, 0].index(1)"##,
        r##"[0, 1, 0, 1, 0].index {|v| v > 0}"##,
        r##"
        res = []
        ary = [1, 2, 3]
        res << ary.insert(2, "a", "b")
        res << ary.insert(-2, "X")
        res << ary.insert(30, 5, 9)
        res
        "##,
        r##"
        res = []
        ary = [0, 4, 7, 10, 12]
        res << ary.bsearch {|x| x >=   4 } # => 4
        res << ary.bsearch {|x| x >=   6 } # => 7
        res << ary.bsearch {|x| x >=  -1 } # => 0
        res << ary.bsearch {|x| x >= 100 } # => nil

        ary = [0, 4, 7, 10, 12]
        # 4 <= v < 8 になる要素を検索
        res << ary.bsearch {|x| 1 - x / 4 } # => 4 or 7
        # 8 <= v < 10 になる要素を検索
        res << ary.bsearch {|x| 4 - x / 2 } # => nil
        
        res
        "##,
        r##"
        a = [1, 2]
        a << a
        begin
          a.flatten
          false
        rescue ArgumentError
          true
        end
        "##,
        // Self-containing array
        r##"
        a = [1, 2]
        a << a
        a.to_s
        "##,
        // Same object appearing multiple times (not recursive)
        r#"a = [1]; b = [a, a]; b.to_s"#,
        r#"h = {x: 1}; [h, h].to_s"#,
        // User-defined inspect on custom objects inside arrays
        r##"
        class Foo
          def inspect
            "custom_foo"
          end
        end
        [Foo.new, 1, "hello"].inspect
        "##,
        // Empty array
        r#"[].inspect"#,
        r#"[].to_s"#,
        // Single element
        r#"[1].inspect"#,
        // Various types
        r#"[1, 2.5, "str", :sym, nil, true, false].inspect"#,
        // Nested arrays
        r#"[[1, 2], [3, [4, 5]]].inspect"#,
        // Array containing hash
        r#"[{a: 1, b: 2}, {c: 3}].inspect"#,
        // Mixed nesting
        r#"[1, [2, {a: 3}], "hello", :world].inspect"#,
        // Array with string containing special characters
        r#"["hello\nworld", "tab\there"].inspect"#,
        // Array with Range
        r#"[1..5, 1...5].inspect"#,
        // to_s is aliased to inspect
        r#"[1, 2, 3].to_s"#,
        // User-defined to_s should NOT affect inspect output
        // (inspect uses inspect, not to_s, for each element)
        r##"
        class Baz
          def to_s
            "baz_to_s"
          end
          def inspect
            "baz_inspect"
          end
        end
        [Baz.new].inspect
        "##,
        // User-defined inspect inside nested structures
        r##"
        class MyObj
          def inspect
            "<my>"
          end
        end
        [[MyObj.new], {k: MyObj.new}].inspect
        "##,
    ]);
}

#[test]
fn product_size_check() {
    // A billion combinations: more objects than the heap can hold
    // (CRuby runs out of memory part way; not something to run there).
    let res = run_test_no_result_check(
        r##"
        begin
          ([0] * 1000).product([0] * 1000, [0] * 1000)
          false
        rescue NoMemoryError
          true
        end
        "##,
    );
    assert_eq!(res, crate::Value::bool(true));
}

#[test]
fn slice_bang_integer() {
    run_tests(&[r##"
        a = [1, 2, 3, 4, 5]
        [a.slice!(2), a]
        "##]);
}

/// `Array#<<` is JIT-inlined by `array_shl` / `emit_array_shl`: an append
/// with spare capacity becomes a two-load / one-store sequence, in both
/// the inline (`SmallVec`) and spilled residencies, and only a full buffer
/// calls `ary_shl` to reallocate. A splat call site is not `simple` and
/// keeps the generic path; a frozen receiver must deopt so the interpreter
/// can raise (the inline store bypasses `Array::push`'s caller, which is
/// where the check lives).
#[test]
fn shl_jit_inline() {
    run_test(
        r##"
        def app(a, v) = a << v
        def app_blk(a, v, &b) = a.<<(v, &b)
        50.times { app([], 1); app_blk([], 1) }
        res = []
        # Grows out of the inline buffer, spills, then reallocates repeatedly.
        a = []
        20.times { |i| app(a, i) }
        res << a
        # Already spilled, with spare capacity: `<<` returns the receiver.
        b = [0, 1, 2, 3, 4, 5]
        res << (app(b, 6).object_id == b.object_id)
        res << b
        # Heap children go through the write barrier.
        c = []
        6.times { |i| app(c, [i, "s#{i}"]) }
        res << c
        res << app_blk([0, 1], 2)
        begin
          app([1, 2].freeze, 3)
        rescue => e
          res << e.class
        end
        res
        "##,
    );
}

/// `Array#rotate!` from compiled code: `wrap_rotate_count` skips the `%`
/// when the count is already in range. Covers both arities, all four
/// `wrap_rotate_count` branches, the empty receiver, a splat call site, a
/// non-Integer count and a frozen receiver.
#[test]
fn rotate_jit() {
    run_test(
        r##"
        class Cnt; def to_int = 2; end
        def rot0(a) = a.rotate!
        def rot(a, n) = a.rotate!(n)
        def rot_splat(a, args) = a.rotate!(*args)
        def rot_obj(a, n) = a.rotate!(n)
        50.times do
          rot0([1, 2, 3]); rot([1, 2, 3], 2); rot([1, 2, 3], -2); rot([1, 2, 3], 0)
          rot_splat([1, 2, 3], [2]); rot_obj([1, 2, 3], Cnt.new)
        end
        res = []
        res << rot([0, 1, 2, 3, 4, 5, 6, 7], 3)     # 0 < cnt < len
        res << rot([0, 1, 2, 3], 4)                 # cnt == len
        res << rot([0, 1, 2, 3], 10)                # cnt > len
        res << rot([0, 1, 2, 3, 4, 5, 6, 7], -3)    # -len < cnt < 0
        res << rot([0, 1, 2, 3], -10)               # cnt < -len
        res << rot([0, 1, 2, 3], -4611686018427387904)
        res << rot([0, 1, 2, 3], 0)
        res << rot([], 5)                           # empty receiver
        res << rot0([1, 2, 3, 4])
        res << rot0([])
        res << rot_splat([0, 1, 2, 3], [2])
        res << rot_obj([0, 1, 2, 3], Cnt.new)
        a = [1, 2, 3]
        res << (rot(a, 1).object_id == a.object_id)
        begin
          rot([1, 2].freeze, 1)
        rescue => e
          res << e.class
        end
        res
        "##,
    );
}

/// The slice form `ary[start, len] = other` is JIT-inlined by
/// `array_slice_assign` when `len` is a literal in `0..=8`: an in-bounds
/// replacement by an equally long `Array` is a plain copy. Covers the
/// inline copy in all four buffer combinations (inline/spilled × source,
/// receiver), and every run-time condition that has to fall back to
/// `set_array_slice_pure` or, past it, the interpreter — a negative
/// start (in and out of range), a non-`Array` right-hand side, one
/// that answers `#to_ary`, a length
/// mismatch, a run that reaches past the end, and self-assignment —
/// plus the compile-time refusals (a start proven non-Integer, a
/// non-literal or out-of-range length, a splat call site).
#[test]
fn index_assign_slice_jit_inline() {
    run_test(
        r##"
        class ToAry; def to_ary = [:x, :y, :z, :w]; end
        def sl0(a, i, v) = a[i, 0] = v
        def sl1(a, i, v) = a[i, 1] = v
        def sl4(a, i, v) = a[i, 4] = v
        def sl6(a, i, v) = a[i, 6] = v
        def sl_var(a, i, n, v) = a[i, n] = v      # `len` is not a literal
        def sl_wide(a, i, v) = a[i, 20] = v       # `len` > the unroll bound
        def sl_float(a, v) = a[1.5, 2] = v        # start proven non-Integer
        def sl_splat(a, args) = a.[]=(*args)      # not a `simple` call site
        def sl_arity(a, v) = a[1, 2, 3] = v       # neither the 2- nor 3-arg form
        def sl_range(a, r, v) = a[r] = v          # 2-arg form, index not an Integer
        50.times do
          sl_range([1, 2, 3], 0..1, [0])
          sl0([1], 0, []); sl1([1], 0, [0]); sl4([1, 2, 3, 4], 0, [0, 0, 0, 0])
          sl6([1, 2, 3, 4, 5, 6], 0, [0, 0, 0, 0, 0, 0])
          sl_var([1, 2], 0, 1, [0]); sl_wide([1, 2], 0, [0])
          sl_float([1, 2, 3], [0]); sl_splat([1, 2, 3], [0, 1, [0]])
          begin; sl_arity([1, 2], 0); rescue ArgumentError; end
        end
        res = []
        # --- the inline copy ---
        res << (a = [0, 1, 2]; sl1(a, 1, [:a]); a)                     # inline/inline
        res << (a = [*0..9]; sl4(a, 2, [:a, :b, :c, :d]); a)           # spilled/inline
        res << (a = [*0..9]; sl6(a, 1, [*:a..:f]); a)                  # spilled/spilled
        res << (a = [0, 1, 2]; sl0(a, 1, []); a)                       # zero-length
        res << (a = [*0..9]; sl4(a, 6, [:a, :b, :c, :d]); a)           # ends exactly at len
        # --- run-time fall-backs into `set_array_slice_pure` ---
        res << (a = [*0..9]; sl4(a, -5, [:a, :b, :c, :d]); a)          # negative start
        res << (a = [*0..9]; sl4(a, 0, [:a, :b]); a)                   # shorter -> shrinks
        res << (a = [*0..9]; sl4(a, 0, [*:a..:f]); a)                  # longer -> grows
        res << (a = [*0..9]; sl4(a, 8, [:a, :b, :c, :d]); a)           # runs past the end
        res << (a = [*0..9]; sl4(a, 20, [:a, :b, :c, :d]); a)          # start past the end
        res << (a = [*0..9]; sl4(a, 2, 42); a)                         # not an Array
        res << (a = [*0..9]; sl4(a, 2, ToAry.new); a)                  # answers #to_ary
        res << (a = [*0..9]; sl4(a, 2, nil); a)
        res << (a = [*0..7]; sl4(a, 2, a); a)                          # self-assignment
        res << (a = [0, 1, 2]; sl4(a, 0, [:a, :b, :c, :d]); a)         # inline receiver grows
        begin
          sl4([*0..9], -100, [:a, :b, :c, :d])
        rescue => e
          res << e.class
        end
        begin
          sl4([*0..9].freeze, 0, [:a, :b, :c, :d])
        rescue => e
          res << e.class
        end
        # --- shapes that never reach the inline path ---
        res << (a = [*0..9]; sl_var(a, 1, 3, [:a, :b, :c]); a)
        res << (a = [*0..9]; sl_wide(a, 1, [:a]); a)
        res << (a = [*0..9]; sl_float(a, [:a, :b]); a)
        res << (a = [*0..9]; sl_splat(a, [1, 2, [:a, :b]]); a)
        res << (a = [*0..9]; sl_range(a, 2..5, [:a, :b]); a)
        begin
          sl_arity([*0..9], 0)
        rescue => e
          res << e.class
        end
        begin
          a = [*0..9]
          a[1, -1] = [:a]
        rescue => e
          res << e.class
        end
        res
        "##,
    );
}

/// Issue #1838: an out-of-range negative start in the `[start, len] =`
/// form reports `minimum: -size`, as the single-index form does — both
/// from the builtin and from the JIT-compiled site, whose helper
/// (`set_array_slice_pure`) leaves the raise to the interpreter.
#[test]
fn index_assign_slice_too_small_message() {
    run_test(
        r##"
        def sl2(a, i, v) = a[i, 2] = v
        def sln(a, i, n, v) = a[i, n] = v
        res = []
        [-100, -9].each do |i|
          a = [0] * 8
          begin; sl2(a, i, [1]); rescue IndexError => e; res << e.message; end
          begin; sln(a, i, 2, [1]); rescue IndexError => e; res << e.message; end
          begin; a[i] = 1; rescue IndexError => e; res << e.message; end
          begin; [][i, 0] = 1; rescue IndexError => e; res << e.message; end
        end
        res
        "##,
    );
}

#[test]
fn index_assign_negative() {
    run_tests(&[
        r##"a = [1,2,3,4,5]; a[-2, 2] = []; a"##,
        r##"a = [1,2,3,4,5]; a[-3, 1] = [99]; a"##,
        r##"a = [1,2,3,4,5]; a[-5, 3] = [:a, :b]; a"##,
        r##"a = [1,2,3,4,5]; a[-1, 1] = [:x, :y, :z]; a"##,
        r##"a = [1,2,3]; a[-3, 0] = [:a]; a"##,
    ]);
    run_test_error(r##"a = [1,2,3]; a[-4, 1] = []"##);
}

#[test]
fn index_assign_range_out_of_bounds() {
    // A negative range start that is still out of bounds after wrapping
    // raises RangeError (not IndexError).
    run_test(r##"a = [1,2,3,4]; begin; a[-5..-5] = ""; rescue RangeError; :re; end"##);
    run_test(r##"a = [1,2,3,4]; begin; a[-5...-4] = ""; rescue RangeError; :re; end"##);
    run_test(r##"a = [1,2,3,4]; begin; a[-5..10] = ""; rescue RangeError; :re; end"##);
    // A beginless range whose negative end is out of bounds inserts at the
    // beginning rather than raising.
    run_tests(&[
        r##"a = [1,2,3]; a[(..-7)] = [4]; a"##,
        r##"a = [1,2,3]; a[(...-10)] = [6]; a"##,
        r##"a = [1,2,3,4]; a[0..-9] = [1]; a"##,
    ]);
}

#[test]
fn index_assign_self() {
    run_tests(&[
        // Self-assignment: b[start, length] = b
        r##"b = [1, 2, 3, 4, 5]; b[1, 0] = b; b"##,
        r##"b = [1, 2, 3, 4, 5]; b[0, 5] = b; b"##,
        r##"b = [1, 2, 3, 4, 5]; b[2, 2] = b; b"##,
        r##"b = [1, 2, 3]; b[0, 0] = b; b"##,
        r##"b = [1]; b[0, 1] = b; b"##,
        // Self-assignment via range
        r##"b = [1, 2, 3, 4, 5]; b[1..2] = b; b"##,
        r##"b = [1, 2, 3]; b[0..0] = b; b"##,
        // end < start with range: treated as zero-length insert at start
        r##"a = [1, 2, 3, 4, 5]; a[3..1] = [:a, :b]; a"##,
        // start beyond array size: fills with nil then inserts
        r##"a = [1, 2, 3]; a[5..2] = [99]; a"##,
        r##"a = [1, 2, 3]; a[5..2] = 42; a"##,
        r##"a = [1,2,3]; b = [4,5]; a.replace(b); [a, b]"##,
        r##"a = [1,2,3]; a.replace([]); a"##,
        r##"a = []; a.replace([1,2,3]); a"##,
        r##"a = [1,2,3]; a.replace(a); a"##,
        r##"
            res = []
            [1,2,3].cycle(2) { |x| res << x }
            res
            "##,
        r##"
            res = []
            [1,2].cycle(0) { |x| res << x }
            res
            "##,
        "[].cycle(3) { |x| x }",
        r##"
            res = []
            [1,2,3,4].combination(2) { |c| res << c }
            res
            "##,
        r##"
            res = []
            [1,2,3].combination(0) { |c| res << c }
            res
            "##,
        r##"
            res = []
            [1,2,3].combination(1) { |c| res << c }
            res
            "##,
        "[1,2,3,4,5].bsearch_index { |x| x >= 3 }",
        "[1,2,3,4,5].bsearch_index { |x| x >= 6 }",
        "[1,3,5,7,9].bsearch_index { |x| x <=> 5 }",
    ]);
}

#[test]
fn implicit_type_conversions() {
    // to_int conversions
    run_test_with_prelude(
        "[1,2,3,4,5].first(n)",
        "class MyNum; def to_int; 3; end; end\nn = MyNum.new",
    );
    run_test_with_prelude(
        "[1,2,3,4,5].drop(n)",
        "class MyNum; def to_int; 2; end; end\nn = MyNum.new",
    );
    run_test_with_prelude(
        "[1,2,3,4,5].fetch(n)",
        "class MyNum; def to_int; 2; end; end\nn = MyNum.new",
    );
    run_test_with_prelude(
        "[1,2,3,4,5].delete_at(n)",
        "class MyNum; def to_int; 2; end; end\nn = MyNum.new",
    );
    run_test_with_prelude(
        "[[1,[2]],3].flatten(n)",
        "class MyNum; def to_int; 1; end; end\nn = MyNum.new",
    );
    run_test_with_prelude(
        "a = [1,2,3]; a.insert(n, 99); a",
        "class MyNum; def to_int; 1; end; end\nn = MyNum.new",
    );
    // to_ary conversions
    run_test_with_prelude(
        "([1,2,3] <=> obj)",
        "class MyAry; def to_ary; [1,2,3]; end; end\nobj = MyAry.new",
    );
    run_test_with_prelude(
        "a = [1]; a.concat(obj); a",
        "class MyAry; def to_ary; [4,5]; end; end\nobj = MyAry.new",
    );
    // to_int in []=
    run_test_with_prelude(
        "a = [1,2,3,4,5]; a[n] = 99; a",
        "class MyNum; def to_int; 2; end; end\nn = MyNum.new",
    );
    // cycle with to_int
    run_test_with_prelude(
        "res = []; [1,2].cycle(n) { |x| res << x }; res",
        "class MyNum; def to_int; 2; end; end\nn = MyNum.new",
    );
    // combination with to_int
    run_test_with_prelude(
        "res = []; [1,2,3].combination(n) { |c| res << c }; res",
        "class MyNum; def to_int; 2; end; end\nn = MyNum.new",
    );
}

#[test]
fn permutation() {
    run_tests(&[
        r##"
            res = []
            [1,2,3].permutation(2) { |p| res << p }
            res
            "##,
        r##"
            res = []
            [1,2,3].permutation { |p| res << p }
            res
            "##,
        r##"
            res = []
            [1,2,3].permutation(0) { |p| res << p }
            res
            "##,
        r##"
            res = []
            [1,2,3].permutation(1) { |p| res << p }
            res
            "##,
        "[1,2,3].permutation(4).to_a",
        "[1,2,3].permutation(-1).to_a",
        r##"
            res = []
            [1,2,3].repeated_combination(2) { |c| res << c }
            res
            "##,
        r##"
            res = []
            [1,2].repeated_combination(3) { |c| res << c }
            res
            "##,
        "[1,2,3].repeated_combination(0).to_a",
        "[1,2,3].repeated_combination(1).to_a",
    ]);
}

#[test]
fn array_implicit_conversions() {
    // Array#+ calls to_ary
    run_test_with_prelude(
        "[1, 2] + o",
        "class C; def to_ary; [3, 4]; end; end; o = C.new",
    );
    // Array#- calls to_ary
    run_test_with_prelude(
        "[1, 2, 3] - o",
        "class C; def to_ary; [2]; end; end; o = C.new",
    );
    // Array#* with to_str joins
    run_test_with_prelude(
        "[1, 2, 3] * o",
        r#"class C; def to_str; ","; end; end; o = C.new"#,
    );
    // Array#* with to_int repeats
    run_test_with_prelude("[1, 2] * o", "class C; def to_int; 3; end; end; o = C.new");
    // Array#[] with to_int
    run_test_with_prelude(
        "[10, 20, 30][o]",
        "class C; def to_int; 1; end; end; o = C.new",
    );
    // Array#last with to_int
    run_test_with_prelude(
        "[1,2,3,4,5].last(o)",
        "class C; def to_int; 2; end; end; o = C.new",
    );
    // Array#take with to_int
    run_test_with_prelude(
        "[1,2,3,4,5].take(o)",
        "class C; def to_int; 3; end; end; o = C.new",
    );
}

#[test]
fn array_new_huge_size() {
    run_test_error(r##"Array.new(2**62)"##);
    // Under `ARY_MAX_SIZE`, so the allocator is asked: a size no
    // address space holds, never one a machine with enough memory
    // and overcommit would grant (and then have to fill).
    run_test_error(r##"Array.new(1 << 59)"##);
}

#[test]
fn pack_hex() {
    run_tests(&[
        r#"["6162"].pack("h4")"#,
        r#"["6162"].pack("H4")"#,
        r#"["6162636465"].pack("h*")"#,
        r#"["6162636465"].pack("H*")"#,
        r#""\x16\x26".unpack("h4")"#,
        r#""\x61\x62".unpack("H4")"#,
    ]);
}

// ===== Tests for new methods =====
#[test]
fn array_class_bracket() {
    run_tests(&["Array[1, 2, 3]", "Array[]", "Array[42]"]);
    // Subclass support
    run_test_with_prelude("A[1, 2, 3]", "class A < Array; end");
    run_test_with_prelude("A[1, 2, 3].class", "class A < Array; end");
}

#[test]
fn array_try_convert() {
    run_tests(&[
        "Array.try_convert([1, 2])",
        "Array.try_convert(nil)",
        r#"Array.try_convert("string")"#,
    ]);
    // Object with to_ary
    run_test_with_prelude(
        "Array.try_convert(C.new)",
        "class C; def to_ary; [1, 2]; end; end",
    );
    // Object without to_ary returns nil
    run_test_with_prelude("Array.try_convert(C.new)", "class C; end");
    // to_ary returns non-Array raises TypeError
    run_test_error("class C; def to_ary; 'not array'; end; end; Array.try_convert(C.new)");
}

#[test]
fn array_at() {
    run_tests(&[
        "[1, 2, 3].at(0)",
        "[1, 2, 3].at(1)",
        "[1, 2, 3].at(-1)",
        "[1, 2, 3].at(5)",
        // With value argument
        "[1, 2, 3, 2, 1].rindex(2)",
        "[1, 2, 3].rindex(4)",
        // With block
        "[1, 2, 3, 4].rindex {|x| x > 2}",
        "[1, 2, 3].rindex {|x| x > 10}",
        "res = []; [10, 20, 30].each_index {|i| res << i}; res",
        "[].each_index {|i| i}",
        "[1, 2, 3, 4, 5].difference([2, 4])",
        "[1, 2, 3].difference([1], [3])",
        "[1, 2, 3].difference([])",
        "[1, 2, 3].difference()",
        // Duplicates preserved from self
        "[1, 1, 2, 2, 3].difference([1])",
        "[1, 2, 3, 4].intersection([2, 3, 5])",
        "[1, 2, 3].intersection([2, 3], [3, 4])",
        "[1, 2, 3].intersection([])",
        // Duplicates removed
        "[1, 1, 2, 2].intersection([1, 2])",
        "[1, 2].repeated_permutation(2).to_a.sort",
        "[1, 2, 3].repeated_permutation(0).to_a",
        "[1, 2].repeated_permutation(1).to_a.sort",
        "[].repeated_permutation(2).to_a",
        "[1, 2, 3].join(nil)",
        "[1, 2, 3].join",
        r#"[1, 2, 3].join("-")"#,
        "[].join(nil)",
        // nested arrays use same separator
        r#"[[1, [2]], 3].join("-")"#,
        // * with string acts like join
        r#"[1, 2, 3] * ",""#,
        r#"[[1, 2], [3, 4]] * "-""#,
    ]);
}

#[test]
fn join_conversion_order() {
    // to_str is tried first
    run_test_with_prelude(
        r#"[C.new].join"#,
        r#"class C; def to_s; "s"; end; def to_str; "str"; end; end"#,
    );
    // to_ary causes recursive join
    run_test_with_prelude(
        r#"[C.new].join("-")"#,
        r#"class C; def to_ary; [1, 2]; end; end"#,
    );
}

/// An element that is neither a String nor an Array goes through
/// `rb_obj_as_string`: its `to_s` is called as `rb_funcall` calls it (a
/// private one is reachable, and so is one that only `method_missing`
/// answers, whatever `respond_to_missing?` says), and an answer that is
/// not a String is replaced by the default `#<Class:0x…>` rendering — a
/// BINARY String, unless the class name is not ASCII.
#[test]
fn join_to_s_is_a_function_call() {
    run_test_with_prelude(
        r##"
        res = [
          [mm].join, [1, mm].join("-"), [mm, [mm, [mm]]].join("-"), [mm] * ",",
          [priv, 1].join("/"), [rm].join,
          [five].join, ["あ", five].join, [mm5].join, [JoinToSÉ.new].join, ["a", JoinToSÉ.new].join,
          [mm_str].join, [mm_ary].join("-"),
        ].map { |s| [s.gsub(/0x\h+/, "0x"), s.encoding.to_s] }
        res << (([BasicObject.new].join) rescue [$!.class, $!.message])
        res << (([undefd].join) rescue [$!.class, $!.message.gsub(/0x\h+/, "0x")])
        res << (([raiser, 1].join) rescue [$!.class, $!.message])
        res
        "##,
        r##"
        mm = BasicObject.new
        def mm.method_missing(name, *) = name == :to_s ? "mm" : super
        priv = Object.new
        class << priv; private def to_s = "priv"; end
        rm = Object.new
        class << rm
          undef to_s
          def respond_to_missing?(name, priv) = false
          def method_missing(name, *) = name == :to_s ? "rm" : super
        end
        five = Object.new
        def five.to_s = 5
        mm5 = BasicObject.new
        def mm5.method_missing(name, *) = name == :to_s ? 5 : super
        class JoinToSÉ; def to_s = nil; end
        # `to_str` and `to_ary` come first, through `method_missing` too.
        mm_str = BasicObject.new
        def mm_str.method_missing(name, *) = name == :to_str ? "str" : name == :to_s ? "s" : super
        mm_ary = BasicObject.new
        def mm_ary.method_missing(name, *) = name == :to_ary ? [1, 2] : name == :to_s ? "s" : super
        undefd = Object.new
        class << undefd; undef to_s; end
        raiser = BasicObject.new
        def raiser.method_missing(name, *) = ::Kernel.raise(::ArgumentError, "boom #{name}")
        "##,
    );
}

#[test]
fn join_takes_an_empty_piece_as_no_piece_at_all() {
    // `enc_compatible_latter`'s two empty-string rules: an empty
    // piece leaves the accumulator alone even when its encoding
    // is incompatible, and an empty accumulator takes the piece's
    // encoding unless it is ASCII-compatible and the piece 7-bit.
    crate::tests::run_test_once(
        r##"
            u16 = "a".encode("UTF-16LE"); j = "\u3042"
            [[u16].join("").encoding.to_s, [u16, u16].join.encoding.to_s, u16.chars.join == u16,
             ["".encode("EUC-JP"), j].join.encoding.to_s, ["".encode("EUC-JP"), "a"].join.encoding.to_s,
             [""].join.encoding.to_s, [].join.encoding.to_s, ["a", ""].join.encoding.to_s,
             (["a".b, "\xff".b, j].join rescue $!.class), ["abc".b, j].join.encoding.to_s, [j, ""].join.encoding.to_s,
             ["", "".b].join.encoding.to_s, [u16, ""].join.encoding.to_s, [u16, "".b].join.encoding.to_s,
             ["", u16].join.encoding.to_s, ([u16, "a"].join rescue $!.class)]
            "##,
    );
}

#[test]
fn join_result_code_range_is_trusted() {
    // The join adopts its buffer with the code range it tracked
    // while appending, instead of re-scanning the result, so the
    // tracked value has to be right — in particular a broken piece
    // completed by the next one must be re-classified, not recorded
    // as broken.
    run_tests(&[
        r#"a = ["\xE3".b.force_encoding("UTF-8"), "\x81\x82".b.force_encoding("UTF-8")]; j = a.join; [j.valid_encoding?, j.ascii_only?, j == "あ", j.encoding.name]"#,
        r#"a = ["a", "\xE3".b.force_encoding("UTF-8"), "\x81\x82".b.force_encoding("UTF-8"), "b"]; j = a.join("-"); [j.valid_encoding?, j.ascii_only?, j.bytes]"#,
        r#"j = ["abc", "あ", "def"].join; [j.valid_encoding?, j.ascii_only?, j.encoding.name, j.length]"#,
        r#"j = ["abc", "def"].join(", "); [j.valid_encoding?, j.ascii_only?, j.encoding.name]"#,
        r#"j = ["abc", "\xff".b.force_encoding("UTF-8")].join; [j.valid_encoding?, j.ascii_only?]"#,
        r#"j = ["abc", "\xff".b].join; [j.valid_encoding?, j.ascii_only?, j.encoding.name]"#,
        // Non-String elements (the size estimate is only a guess
        // for these) and results longer than the inline buffer.
        r#"j = [1, :sym, nil, 2.5, "x" * 40, [3, [4]]].join("/"); [j, j.bytesize, j.valid_encoding?, j.ascii_only?]"#,
        r#"j = (["あいう"] * 20).join("、"); [j.bytesize, j.length, j.valid_encoding?, j.ascii_only?]"#,
        r#"j = ["x"].join("あ"); [j, j.ascii_only?, j.encoding.name]"#,
    ]);
}

#[test]
fn join_empty_array_us_ascii() {
    run_tests(&[
        // CRuby tags `[].join` (and `[].join(sep)`) as US-ASCII
        // — the universal "no content" encoding — not UTF-8.
        r#"[].join.encoding.name"#,
        r#"[].join("xxx").encoding.name"#,
        r#"[].join.bytes"#,
    ]);
}

#[test]
fn join_empty_array_skips_separator_to_str() {
    // `[].join(sep)` must not call `sep.to_str` — short-
    // circuit before separator coercion.
    run_test_with_prelude(
        r#"[].join(C.new); :ok"#,
        r#"
            class C
              def to_str
                raise "to_str called on empty join separator"
              end
            end
            "#,
    );
}

#[test]
fn join_left_wins_on_seven_bit() {
    run_tests(&[
        // The first emitted fragment seeds the running encoding,
        // so a UTF-8 head + US-ASCII tail (both 7-bit clean) stays
        // UTF-8 (used to drop to US-ASCII). Pure US-ASCII stays
        // US-ASCII.
        r#"["bar", "foo".dup.force_encoding("US-ASCII")].join.encoding.name"#,
        r#"a = "x".dup.force_encoding("US-ASCII"); b = "y".dup.force_encoding("US-ASCII"); [a, b].join.encoding.name"#,
    ]);
}

#[test]
fn join_incompatible_encoding_raises() {
    // BINARY with real high bytes ⊔ UTF-8 with real multibyte
    // ⇒ no compatible encoding. CRuby raises
    // `Encoding::CompatibilityError`; we used to silently
    // collapse to ASCII-8BIT.
    run_test_error(
        r#"
            ["báz", "f\xff".dup.force_encoding("BINARY")].join
            "#,
    );
}

#[test]
fn join_undef_to_s_raises_nomethod() {
    // An element that lacks `to_str`, `to_ary`, *and* `to_s`
    // raises NoMethodError instead of silently falling back to
    // the Rust-side `Value::to_s`.
    run_test_error(
        r#"
            obj = Object.new
            class << obj; undef :to_s; end
            [obj].join("-")
            "#,
    );
}

#[test]
fn bsearch_nil_result() {
    run_tests(&[
        // nil block result treated as find-minimum (false)
        "[1, 2, 3].bsearch { nil }",
        "[1, 2, 3].bsearch_index { nil }",
        // empty block => nil
        "[1, 2, 3, 4].bsearch { |x| nil }",
    ]);
}

#[test]
fn sort_block_nil_and_cmp() {
    // block returning nil raises ArgumentError
    run_test_error("[1, 2].sort {}");
    // block with <=> comparison
    run_test("[1, 2, 5, 10, 7, -4, 12].sort { |n, m| n - m }");
}

#[test]
fn transpose_to_ary() {
    run_test("[[1, 2], [3, 4]].transpose");
    run_test_with_prelude(
        "[[1, 2], C.new].transpose",
        "class C; def to_ary; [3, 4]; end; end",
    );
}

#[test]
fn index_ignores_block_with_arg() {
    run_tests(&[
        "[1, 2, 3].index(2) { |x| false }",
        "[1, 2, 3].rindex(2) { |x| false }",
    ]);
}

#[test]
fn map_bang_frozen() {
    run_test_error("[1, 2, 3].freeze.map! { |x| x }");
    run_test_error("[].freeze.map! { |x| x }");
}

#[test]
fn values_at_range_padding() {
    run_tests(&[
        "[1, 2, 3].values_at(1..5)",
        "[].values_at(0..2)",
        "[1, 2, 3, 4, 5].values_at(1..3)",
        // endless range
        "[1, 2, 3, 4].values_at(1..)",
        "[1, 2, 3, 4].values_at(3...)",
        "[1, 2, 3].values_at(0...5)",
    ]);
}

#[test]
fn cycle_to_int_and_size() {
    run_tests(&[
        "[1, 2, 3].cycle(2).to_a",
        "[1, 2, 3].cycle(0).to_a",
        "[].cycle(5).to_a",
        // Enumerator size
        "[1, 2, 3].cycle(2).size",
        "[1, 2, 3].cycle(0).size",
        "[].cycle(2).size",
    ]);
    run_test_no_result_check("[1, 2].cycle.size");
    // A `to_int` that returns a non-Integer is a TypeError, not a
    // downstream NoMethodError.
    run_test(
        r#"
            o = Object.new
            def o.to_int; "2"; end
            begin; [1, 2].cycle(o) { |x| }; rescue TypeError; :type_error; end
            "#,
    );
}

#[test]
fn fill_start_length_edge_cases() {
    run_tests(&[
        // No length / nil length never grows the array; a start past
        // the end is a no-op (only an explicit length extends).
        r#"[].fill("a", 1)"#,
        r#"[1, 2, 3].fill("x", 5)"#,
        r#"[1, 2, 3].fill("x", 5, nil)"#,
        r#"[].fill("a", 1, nil)"#,
        r#"[].fill("a", 1, 2)"#,
        // nil start means 0.
        r#"[1, 2, 3].fill("y", nil)"#,
        // A block with three positional args is an ArgumentError.
        r#"begin; [1, 2].fill(1, 2, 3) { |i| i }; rescue ArgumentError; :ae; end"#,
        // A Range start plus a length argument is a TypeError.
        r#"begin; [1, 2, 3].fill("x", 1..2, 5); rescue TypeError; :te; end"#,
    ]);
}

#[test]
fn fill_location_with_and_without_block() {
    run_test(
        r#"
        def attempt = (yield rescue $!.class)
        [[nil], [nil, 1], [3, nil], [3, 0], [3, -1], [-9, 1],
         [1...4], [0..1, 1], [0..1, nil]].map do |args|
          [attempt { [1, 2].fill(:x, *args) }, attempt { [1, 2].fill(*args) { :x } }]
        end
        "#,
    );
}

#[test]
fn fill_checks_frozen_after_arguments_and_length_after_yield() {
    run_test(
        r#"
        def attempt = (yield rescue $!.class)
        frozen = [1].freeze
        result = [attempt { frozen.fill }, attempt { frozen.fill(1, 2, 3) { :x } },
                  attempt { frozen.fill(:x, :bad) }, attempt { frozen.fill(-9..2) { :x } },
                  attempt { frozen.fill(:x, 0, -1) }, attempt { frozen.fill(0, 0) { :x } }]
        a = [1, 2, 3]
        seen = []
        a.fill { |i| seen << i; a.clear if i == 1; :x }
        [result, a, seen]
        "#,
    );
}

#[test]
fn fill_range_protocol_and_conversion_order() {
    // The freshly returned endpoints must survive the next Ruby call.
    run_test_once(
        r#"
        $log = []
        class Bound
          def initialize(n) = @n = n
          def to_int = ($log << @n; @n)
        end
        class Span
          def begin = ($log << :begin; Bound.new(1))
          def end = ($log << :end; GC.start; Bound.new(3))
          def exclude_end? = ($log << :exclude; GC.start; true)
          def to_int = ($log << :start; 0)
        end
        span = Span.new
        a = [0, 0, 0, 0].fill(:x, span)
        b = [0, 0, 0, 0].fill(span) { |i| i }
        c = [0, 0].fill(span, Bound.new(1)) { :x }
        [a, b, c, $log]
        "#,
    );
}

#[test]
fn fill_uses_the_length_at_each_conversion() {
    run_test_once(
        r#"
        a = [1, 2, 3]
        index = Object.new
        index.define_singleton_method(:to_int) { a << 4; -1 }
        length = Object.new
        length.define_singleton_method(:to_int) { a.clear; 1 }
        a.fill(:x, index, length)

        b = [1, 2, 3]
        span = Object.new
        span.define_singleton_method(:begin) { b << 4; -1 }
        def span.end = nil
        def span.exclude_end? = true
        b.fill(span) { |i| i }
        [a, b]
        "#,
    );
}

#[test]
fn fill_checks_size_without_overflow() {
    run_test(
        r#"
        max = 2**63 - 1
        def attempt = (yield rescue [$!.class, $!.message])
        [attempt { [1].fill(9, max, 0) }, attempt { [1].fill(2, max) { :x } },
         attempt { [1].fill(9, 0..max) }, attempt { [1].fill(1..max) { :x } }]
        "#,
    );
}

#[test]
fn fill_and_slice_range_boundaries() {
    run_test(
        r#"
        def attempt = (yield rescue $!.class)
        ranges = [..1, -2...-1, 1..., 1..6, 3..3, 5..1, 5.., -4..1,
                  0...0, 0..-9, (1..3).step(2)]
        ranges.map do |range|
          a = [1, 2, 3]
          removed = attempt { a.slice!(range) }
          [removed, a, attempt { [1, 2, 3].fill(:x, range) },
           attempt { [1, 2, 3].fill(range) { |i| i } }]
        end
        "#,
    );
}

#[test]
fn fill_and_slice_range_fallback_and_errors() {
    run_test_once(
        r#"
        $log = []
        class Index
          def begin = ($log << :begin; -9)
          def to_int = ($log << :index; 1)
        end
        class Span < Index
          def end = self
          def exclude_end? = false
          def to_int = ($log << :end; 2)
          def inspect = ($log << :inspect; "span")
        end
        a = [1, 2, 3].fill(:x, Index.new)
        b = a.slice!(Span.new)
        c = (a.fill(:z, Span.new) rescue [$!.class, $!.message])
        d = (a.slice!(-9, nil) rescue $!.class)
        [a, b, c, d, $log]
        "#,
    );
}

#[test]
fn slice_bang_rechecks_frozen_only_when_removing() {
    run_test_once(
        r#"
        [0, 1, 9].map do |n|
          a = [1, 2, 3]
          span = Object.new
          span.define_singleton_method(:begin) { a.freeze; n }
          def span.end = 1
          def span.exclude_end? = true
          [(a.slice!(span) rescue $!.class), a]
        end
        "#,
    );
}

#[test]
fn slice_before_enumerator_size_is_nil() {
    // The chunk count isn't derivable from the source size, so the
    // returned Enumerator reports a nil size (CRuby parity); the
    // chunks themselves are still produced.
    run_tests(&[
        "[1, 2, 3].slice_before(2).size.inspect",
        "[1, 2, 3, 4].slice_before { |x| x.even? }.to_a",
        "[1, 2, 3].slice_before(2).to_a",
    ]);
}

#[test]
fn sum_kahan_and_growth() {
    // Kahan–Neumaier compensated summation: precise float sum.
    run_test_once(
        r#"[2.7800000000000002, 5.0, 2.5, 4.44, 3.89, 3.89, 4.44, 7.78, 5.0, 2.7800000000000002, 5.0, 2.5].sum"#,
    );
    run_test_once(r#"[1.0, 1e100, 1.0, -1e100].sum"#);
    // Ordinary / mixed / block / non-numeric paths unaffected.
    run_tests(&[
        r#"[1, 2, 3].sum"#,
        r#"[1, 2, 3].sum(10)"#,
        r#"[1.0, 2, 3].sum"#,
        r#"[1, 2, 3].sum { |x| x * 2 }"#,
        r#"[[1], [2]].sum([])"#,
    ]);
    // A block that grows the receiver mid-sum sees the appended
    // elements too (CRuby tolerates the size increase).
    run_test_once(
        r#"
            a = [1, 2, 3]
            seen = []
            i = 0
            a.sum(0) do |e|
              seen << e
              a << (10 + i) if i < 5
              i += 1
              0
            end
            seen
            "#,
    );
}

#[test]
fn cmp_returns_raw_element_result() {
    run_tests(&[
        r#"[1, 2, 3] <=> [1, 2, 3]"#,
        r#"[1, 2, 3] <=> [1, 2, 4]"#,
        r#"[1, 2, 3] <=> [1, 2]"#,
        r#"[1, 2] <=> [1, 2, 3]"#,
        // The first non-zero element `<=>` result is returned raw —
        // including `nil` and non-Integer values — and later elements
        // are not compared.
        r#"a = Object.new; def a.<=>(o); "foobar"; end; [1, a, 1] <=> [1, a, 1]"#,
        r#"a = Object.new; def a.<=>(o); nil; end; ([1, a] <=> [1, a]).inspect"#,
        r#"a = Object.new; def a.<=>(o); 1; end; [a] <=> [a]"#,
        // A non-Array, non-coercible rhs is nil.
        r#"([1, 2] <=> 5).inspect"#,
    ]);
}

#[test]
fn subclass_return_types() {
    run_test_with_prelude("C[1,2,3].sort.class", "class C < Array; end");
    run_test_with_prelude("(C[1,2] + [3]).class", "class C < Array; end");
    run_test_with_prelude("(C[1,2,2] & [2,3]).class", "class C < Array; end");
    run_test_with_prelude("(C[1,2] | [3]).class", "class C < Array; end");
    run_test_with_prelude("C[1,2,2].uniq.class", "class C < Array; end");
    run_test_with_prelude("C[1,nil,2].compact.class", "class C < Array; end");
    run_test_with_prelude("C[3,1,2].rotate.class", "class C < Array; end");
    run_test_with_prelude("C[1,2].union([3]).class", "class C < Array; end");
    run_test_with_prelude("C[1,2,3].to_a.class", "class C < Array; end");
    run_test_with_prelude("C[1,2,3].map { |x| x }.class", "class C < Array; end");
}

#[test]
fn pattern_arg_ignores_block() {
    run_tests(&[
        "[1, 2, 3].all?(Integer) { |x| false }",
        "[1, 2, 3].any?(String) { |x| true }",
        "[1, 2, 3].count(1) { |x| true }",
        "[1, 2, 3].none?(String) { |x| true }",
        "[1, 2, 3].one?(1) { |x| false }",
        "[1, 3, 2].minmax",
        "[1, 3, 2].minmax { |a, b| b <=> a }",
        "[].minmax",
        "[5].minmax",
    ]);
}

#[test]
fn sample() {
    run_tests(&[
        // sample without arguments returns a single element
        "[1].sample",
        "[].sample",
        // sample(n) returns an array of n elements
        "[1, 2, 3, 4, 5].sample(0)",
        "[1, 2, 3].sample(1).size",
        "[1, 2, 3].sample(5).sort",
    ]);
    run_test_no_result_check("[1, 2, 3, 4, 5].sample(3).size");
    // sample with negative n raises error
    run_test_error("[1, 2, 3].sample(-1)");
}

/// `sample(n)` reproduces CRuby element for element, not merely
/// "n distinct elements": each of CRuby's branches maps the same draws
/// onto a different result, so an `srand`-seeded run pins the branch
/// boundaries as well as the draw sequence.
#[test]
fn sample_cruby_parity() {
    // Every n across the special cases (0..=3), the sorted-index
    // branch (4..=10) and the general branch, on receivers short
    // enough that n saturates at len.
    let mut codes = vec![];
    for len in [0usize, 1, 2, 3, 5, 10, 11, 12, 25] {
        for n in 0..=len + 2 {
            codes.push(format!("srand(9876); (1..{len}).to_a.sample({n})"));
        }
        codes.push(format!("srand(9876); (1..{len}).to_a.sample"));
    }
    // The `memo_threshold` branch, and the len boundaries at which
    // that threshold changes divisor.
    for len in [2559usize, 2560, 5119, 5120, 10239, 10240] {
        for n in [11usize, 20, 21, 41, 81, 161, 321] {
            codes.push(format!("srand(31); (1..{len}).to_a.sample({n})"));
        }
    }
    run_tests(&codes.iter().map(String::as_str).collect::<Vec<_>>());
}

/// `random:` reaches `sample` through the same resolver as `shuffle`.
#[test]
fn sample_random_keyword() {
    run_tests(&[
        "(1..20).to_a.sample(random: Random.new(7))",
        "(1..20).to_a.sample(5, random: Random.new(7))",
        // One instance drives several samples and stays in step with
        // its own subsequent draws.
        "r = Random.new(3); [(1..20).to_a.sample(4, random: r), (1..20).to_a.sample(4, random: r), (1..20).to_a.sample(random: r), r.rand(1000)]",
        // `Random` itself is CRuby's default argument: the global PRNG.
        "srand(5); [(1..20).to_a.sample(4, random: Random), (1..20).to_a.sample(random: Random)]",
        "srand(5); [(1..20).to_a.sample(4), (1..20).to_a.sample]",
        // A `Random` subclass is drawn from directly, bypassing a
        // redefined `#rand`; an unrelated object is duck-typed.
        "class R < Random; def rand(n) = 0; end; (1..20).to_a.sample(4, random: R.new(2))",
        "class Q; def initialize; @i = 0; end; def rand(n) = (@i += 1) % n; end; [(1..20).to_a.sample(5, random: Q.new), (1..20).to_a.sample(random: Q.new)]",
        // `nil` is an argument, not "not given".
        "begin; [1,2].sample(random: nil); rescue => e; [e.class, e.message]; end",
        "begin; [1,2].sample(2, random: nil); rescue => e; [e.class, e.message]; end",
        "o = Object.new; def o.rand(n) = 999; begin; (1..20).to_a.sample(2, random: o); rescue => e; [e.class, e.message]; end",
        "o = Object.new; def o.rand(n) = -1; begin; (1..20).to_a.sample(2, random: o); rescue => e; [e.class, e.message]; end",
        // Shrinking self from inside `#rand` voids indices drawn
        // against the old length rather than reading out of bounds.
        r##"
            b = (1..20).to_a
            m = Object.new
            m.define_singleton_method(:rand) { |n| b.replace([1, 2]); 0 }
            b.sample(4, random: m)
            "##,
        r##"
            c = (1..20).to_a
            m = Object.new
            m.define_singleton_method(:rand) { |n| c.replace((1..3).to_a); 0 }
            c.sample(15, random: m)
            "##,
        // `n` is `to_int`-coerced; a subclass receiver still samples
        // into a plain Array.
        "class N; def to_int = 3; end; (1..20).to_a.sample(N.new).size",
        "class C < Array; end; [C.new([1,2,3]).sample(2).class, C.new([1,2,3]).sample.class]",
        "[1,2,3].freeze.sample(2).size",
    ]);
}

#[test]
fn shuffle_nondestructive() {
    // shuffle returns a new array with the same elements
    run_test_no_result_check("[1, 2, 3].shuffle.sort");
    run_test(
        r#"
            a = [1, 2, 3]
            a.shuffle
            a
            "#,
    );
    // shuffle returns Array, not subclass
    run_test_with_prelude(
        r#"
            a = C.new([1, 2, 3])
            a.shuffle.class
            "#,
        "class C < Array; end",
    );
}

#[test]
fn fetch_values() {
    run_tests(&[
        "[10, 20, 30].fetch_values(0, 2)",
        "[10, 20, 30].fetch_values(0, -1)",
        "[10, 20, 30].fetch_values",
        // with block for missing indices
        "[10, 20, 30].fetch_values(0, 5) { |i| i * 100 }",
    ]);
    // error for out-of-range without block
    run_test_error("[10, 20, 30].fetch_values(0, 5)");
}

#[test]
fn fetch_values_dispatches_fetch_with_the_original_index_and_block() {
    run_test_once(
        r#"
        class FetchArray < Array
          def fetch(index, &block)
            [index, block && block.call(index)]
          end
        end
        index = Object.new
        def index.to_int = 9
        [
          ([1].fetch_values("x") { :miss } rescue $!.class),
          [1].fetch_values(index) { |arg| arg.equal?(index) },
          FetchArray.new.fetch_values(:key),
          FetchArray.new.fetch_values(:key) { |k| k.to_s }
        ]
        "#,
    );
}

#[test]
fn min_max_homogeneous_fast_path() {
    run_tests(&[
        // Each class the fast path takes, and each it declines.
        "[3, 1, 2].min",
        "[3, 1, 2].max",
        "[3, 1, 2].minmax",
        "[3.5, 1.5, 2.5].min",
        "[3.5, 1.5, 2.5].max",
        "[3.5, 1.5, 2.5].minmax",
        r#"["b", "a", "c"].min"#,
        r#"["b", "a", "c"].max"#,
        r#"["b", "a", "c"].minmax"#,
        // Declined: mixed numerics (still ordered, by the general path),
        // a Bignum, a Symbol, one element, none.
        "[1, 2.5, 0].min",
        "[1, 2.5, 0].max",
        "[10**20, 1].min",
        "[10**20, 1].max",
        "[:b, :a].min",
        "[:b, :a].minmax",
        "[7].min",
        "[7].minmax",
        "[].min",
        "[].max",
        "[].minmax",
        // Ties keep the first equal element, which `equal?` can see.
        r#"a = "x"; b = "x"; [a, b].min.equal?(a)"#,
        r#"a = "x"; b = "x"; [a, b].max.equal?(a)"#,
    ]);
    // A NaN has no ordering: the general path raises, as CRuby does,
    // rather than the fast path ordering around it.
    run_test_error("[3.0, Float::NAN, 2.0].min");
    run_test_error("[3.0, Float::NAN, 2.0].max");
    run_test_error("[3.0, Float::NAN].minmax");
    // Incomparable elements raise, and name the operands CRuby's way.
    run_test_error(r#"[1, "a"].min"#);
    run_test_error(r#"[1, "a"].max"#);
    run_test_error(r#"[1, "a"].minmax"#);
}

#[test]
fn min_max_redefined_cmp() {
    // A redefined `<=>` takes the receiver off the fast path — every
    // one of min / max / minmax must go through the redefinition.
    for m in ["min", "max", "minmax"] {
        run_test_with_prelude(
            &format!("[3, 1, 2].{m}"),
            "class Integer; def <=>(o) = (o.to_i - to_i); end",
        );
        run_test_with_prelude(
            &format!("[3.0, 1.0, 2.0].{m}"),
            "class Float; def <=>(o) = (o.to_f - to_f); end",
        );
        run_test_with_prelude(
            &format!(r#"["b", "a", "c"].{m}"#),
            "class String; def <=>(o) = (o.length - length); end",
        );
    }
}

#[test]
fn min_max_n() {
    run_tests(&[
        "[3, 1, 2].min(2)",
        "[3, 1, 2].max(2)",
        // n at and past the edges, and the no-op forms.
        "[3, 1, 2].min(0)",
        "[3, 1, 2].max(0)",
        "[3, 1, 2].min(99)",
        "[3, 1, 2].max(99)",
        "[].min(2)",
        "[].max(2)",
        // An explicit nil for n means "no n", not a TypeError.
        "[3, 1, 2].min(nil)",
        "[3, 1, 2].max(nil)",
        "[3, 1, 2].min(nil) {|a, b| b <=> a}",
        // n is #to_int-converted.
        "[3, 1, 2].min(2.0)",
        r#"[3, 1, 2].min(Object.new.tap {|o| def o.to_int = 2 })"#,
        // With a comparator block, and over the other element types.
        "[3, 1, 2].min(2) {|a, b| b <=> a}",
        "[3, 1, 2].max(2) {|a, b| b <=> a}",
        r#"["b", "a", "c"].min(2)"#,
        r#"["b", "a", "c"].max(2)"#,
        "[3.5, 1.5, 2.5].min(2)",
        "[3.5, 1.5, 2.5].max(2)",
        // The receiver is not reordered by the ranking.
        "a = [3, 1, 2]; a.min(2); a",
        "a = [3, 1, 2]; a.max(2); a",
    ]);
    run_test_error("[3, 1, 2].min(-1)");
    run_test_error("[3, 1, 2].max(-2)");
    run_test_error(r#"[3, 1, 2].min("a")"#);
    run_test_error("[3, 1, 2].min(2**70)");
    run_test_error(r#"[1, "a"].min(2)"#);
}

#[test]
fn min_max_with_block() {
    run_tests(&[
        // min with block
        "[2, 33, 4, 11].min {|a, b| a <=> b}",
        r#"["2","33","4","11"].min {|a,b| a.length <=> b.length}"#,
        "[2, 33, 4, 11].min {|a, b| b <=> a}",
        // max with block
        "[2, 33, 4, 11].max {|a, b| a <=> b}",
        r#"["2","33","4","11"].max {|a,b| a.length <=> b.length}"#,
        "[2, 33, 4, 11].max {|a, b| b <=> a}",
        // block returning constant
        "[1, 2, 3, 4].min {|a,b| 15}",
        "[1, 2, 3, 4].max {|a,b| 15}",
    ]);
    // nil block result raises ArgumentError
    run_test_error("[11, 12, 22, 33].min {|a, b| nil}");
    run_test_error("[11, 12, 22, 33].max {|a, b| nil}");
    run_tests(&[
        // empty array
        "[].min {|a,b| a <=> b}",
        "[].max {|a,b| a <=> b}",
    ]);
}

#[test]
fn inspect_noncompat_component_escaped() {
    // When a component's #inspect returns a UTF-16/UTF-32 string,
    // Array#inspect / Hash#inspect must not splice the raw bytes
    // (or raise) — ASCII stays, non-ASCII becomes \uXXXX.
    run_tests(&[
        r#"
            o = Object.new
            def o.inspect; "abあc".encode("UTF-16BE"); end
            [o].inspect
            "#,
        r#"
            o = Object.new
            def o.inspect; "x\u{1F600}y".encode("UTF-32LE"); end
            [1, o].inspect
            "#,
        r#"
            o = Object.new
            def o.inspect; "kあ".encode("UTF-16LE"); end
            { a: o }.inspect
            "#,
        r#"
            o = Object.new
            def o.inspect; "v".encode("UTF-16BE"); end
            { 1 => o }.to_s
            "#,
    ]);
}

#[test]
fn assoc() {
    run_tests(&[
        r#"
            s1 = [1, 2]
            s2 = [2, 3]
            a = [s1, s2]
            [a.assoc(1), a.assoc(2), a.assoc(42)]
            "#,
        // ignores non-array elements
        r#"["foo", [1, 2], [3, 4]].assoc(3)"#,
        r#"["foo", [1, 2], [3, 4]].assoc("bar")"#,
        r#"
            a = [[1, "one"], [2, "two"], [3, "three"]]
            [a.rassoc("two"), a.rassoc("four")]
            "#,
        // ignores non-array elements
        r#"["foo", [1, 2], [3, 4]].rassoc(4)"#,
        r#"["foo", [1, 2], [3, 4]].rassoc(99)"#,
        r#"
            a = [1, 2, 3, 4, 5]
            a.keep_if { |x| x > 2 }
            a
            "#,
        // returns self even when no changes
        r#"
            a = [1, 2, 3]
            a.keep_if { |x| true }.equal?(a)
            "#,
        "[1, 2, 3].keep_if { |x| x.odd? }",
        "[1, 2].append(3, 4)",
        "[].append(1)",
        r#"
            a = [1]
            a.append(2, 3)
            a
            "#,
        "[1, 2, 3, 4, 5].drop_while { |x| x < 3 }",
        "[1, 2, 3].drop_while { |x| true }",
        "[1, 2, 3].drop_while { |x| false }",
        "[].drop_while { |x| true }",
        "[1, 2, 3].to_ary",
        r#"
            a = [1, 2]
            a.to_ary.equal?(a)
            "#,
        "[1, 2, 3].deconstruct",
        r#"
            a = [1, 2]
            a.deconstruct.equal?(a)
            "#,
        // filter!/select! on frozen array without block should return Enumerator
        r#"[1,2,3].freeze.select!.class"#,
        r#"[1,2,3].freeze.filter!.class"#,
        // keep_if on frozen array without block should return Enumerator
        r#"[1,2,3].freeze.keep_if.class"#,
        // reject! on frozen array without block should return Enumerator
        r#"[1,2,3].freeze.reject!.class"#,
        // delete_if on frozen array without block should return Enumerator
        r#"[1,2,3].freeze.delete_if.class"#,
        // sort_by! on frozen array without block should return Enumerator
        r#"[1,2,3].freeze.sort_by!.class"#,
        // When pattern argument is given, block should be ignored
        r#"[1, 2, 3].all?(Integer) { |x| false }"#,
        r#"[1, 2, 3].any?(String) { |x| true }"#,
        r#"[1, 2, 3].none?(String) { |x| true }"#,
        r#"[1, 2, 3].one?(Integer) { |x| false }"#,
        r#"[1, 2, 3].count(2) { |x| true }"#,
        // inject(init, sym) ignores the block (a warning goes to stderr,
        // checked by ruby/spec; here we confirm the result is the folded
        // value, not the block's).
        r#"[1, 2, 3].inject(10, :-) { raise "never" }"#,
        r#"[1, 2, 3, 4].inject(0, :+) { 99 }"#,
        // inject with a block re-reads the receiver each step, so
        // appending inside the block is tolerated and the new elements
        // are folded in (CRuby).
        r#"
            a = [:a, :b, :c]
            i = 0
            visited = []
            a.inject(nil) { |_, e| visited << e; a << i if i < 5; i += 1 }
            visited
            "#,
        // The no-initial-value block form uses the first element as the
        // seed and still tolerates growth.
        r#"
            a = [1, 2, 3]
            n = 0
            a.inject { |s, e| a << 10 if n < 2; n += 1; s + e }
            "#,
        // No initial value and an empty receiver yields nil.
        r#"[].inject { |s, e| s + e }"#,
    ]);
}

#[test]
fn sort_min_max_non_integer_comparator() {
    // Companion to #1076: `sort` / `min` / `max` / `minmax` all route a
    // comparator block's result through the same `rb_cmpint` rules, so a
    // Float, Bignum or Rational comparator sorts correctly...
    run_test(
        r#"
            a = [3, 1, 2]
            [
              a.sort { |x, y| (x <=> y) * 1.0 },
              a.sort { |x, y| (x <=> y) * (10 ** 20) },
              a.min { |x, y| (x <=> y) * 1.0 },
              a.max { |x, y| (x <=> y) * 1.0 },
              a.minmax { |x, y| Rational(x <=> y, 3) },
            ]
            "#,
    );
    // ...and an incomparable result raises with CRuby's wording: `nil`
    // names the two elements' classes, while a non-numeric result names
    // itself against the 0 it was compared with.
    run_test(
        r#"
            a = [[1], [2]]
            f = ->(m) { begin; a.send(m) { |x, y| nil }; rescue => e; [e.class, e.message]; end }
            g = ->(m) { begin; a.send(m) { |x, y| "z" }; rescue => e; [e.class, e.message]; end }
            [:sort, :min, :max, :minmax].map { |m| [f.(m), g.(m)] }
            "#,
    );
}

#[test]
fn set_ops_small_arrays_skip_hash() {
    // CRuby's SMALL_ARRAY_LEN rules: up to 16 elements the set
    // operations compare with `eql?` and never send `#hash`.
    run_test_once(
        r##"
            poison = Object.new
            def poison.hash = raise("#hash called")
            a = Object.new
            r = []
            r << ([a, poison] - [poison]).size
            r << ([a, poison] & [poison]).size
            r << ([a, poison] | [poison]).size
            r << [a, poison].union([poison], [a]).size
            r << [a, poison].difference([poison], [a]).size
            r << [a, poison].intersection([poison], [poison]).size
            r << (Array.new(16) { Object.new } & Array.new(16, poison)).size
            r << (Array.new(17) { Object.new } - Array.new(16, poison)).size
            r << ((Array.new(17) { Object.new } & Array.new(16, poison)) rescue $!.message)
            r << ((Array.new(17) { Object.new } - Array.new(17, poison)) rescue $!.message)
            r << ((Array.new(16) { Object.new } | [poison]) rescue $!.message)
            r << (Array.new(17) { Object.new }.difference(Array.new(17, poison)) rescue $!.message)
            r << [1, 1].intersection << [1, 1, 2].intersection([2, 1, 1])
            r << ([1, 1.0, 1] | [1.0]) << ([1, 2, 2, 3] & [2, 3, 3])
            r
            "##,
    );
}

/// `sum` with a block keeps its running total — a fresh String, Array
/// or Rational — rooted across the block, which runs Ruby (here a
/// collection), and across `+`.
#[test]
fn sum_keeps_accumulator_across_block() {
    run_test_once(
        r##"
            r = nil
            20.times do
              r = [
                %w[a b c d e].sum("") { |w| GC.start; w.upcase * 2 },
                (1..8).to_a.sum(0r) { |x| GC.start; Rational(x, 7) },
                [1, 2, 3].sum([]) { |x| GC.start; [x.to_s * 2] },
              ]
            end
            r
            "##,
    );
}

/// `to_h` keeps the pair the block (or an element's `#to_ary`) made
/// rooted while the key's `#hash` runs, here with a collection in it.
#[test]
fn to_h_keeps_pair_across_key_hash() {
    run_test_once(
        r##"
            class GcKey
              def initialize(n) = @n = n
              attr_reader :n
              def hash = (GC.start; @n.hash)
              def eql?(o) = o.is_a?(GcKey) && o.n == @n
            end
            class GcPair
              def initialize(n) = @n = n
              def to_ary = [GcKey.new(@n), "ary#{@n}" * 2]
            end
            r = nil
            20.times do
              r = [
                (1..5).to_a.to_h { |x| [GcKey.new(x), "val#{x}" * 2] }.values,
                (1..3).map { GcPair.new(_1) }.to_h.values,
              ]
            end
            r
            "##,
    );
}

/// `flatten` walks with a stack of its own (#2865). A recursive Array is
/// an error only when every level is flattened, however deep the cycle
/// is and wherever it leads; with a level, it is walked that many
/// levels deep, as in CRuby. An Array met twice is not recursive.
#[test]
fn flatten_recursive_arrays() {
    run_test(
        r##"
        def nested(n, leaf = []) = (a = leaf; n.times { a = [a] }; a)
        def outcome = yield.inspect rescue "#{$!.class}: #{$!.message}"
        r = []
        [1, 2, 7, 8, 9, 10, 17, 40].each do |n|
          inner = []
          a = nested(n, inner)
          inner << a                       # back to the outermost Array
          r << outcome { a.flatten } << outcome { a.flatten! }
          r << outcome { a.flatten(n + 2).size } << outcome { a.dup.flatten!(3).size }
          inner.clear << inner             # to itself
          r << outcome { a.flatten }
          mid = a
          (n / 2).times { mid = mid[0] }
          inner.clear << mid               # to one in between
          r << outcome { a.flatten }
          shared = [1, 2]
          inner.clear << shared << shared << [shared, [shared]]
          r << outcome { a.flatten }
          x = nested(n, [:x])
          r << outcome { [x, x, nested(n, [x])].flatten }
        end
        a = [1]
        a << a
        r << outcome { a.flatten(2) } << outcome { a.flatten(0).size } << outcome { a.flatten(-1) }
        # A cycle through `#to_ary`.
        ring = []
        via = Object.new
        via.define_singleton_method(:to_ary) { ring }
        ring << via
        r << outcome { ring.flatten } << outcome { [[[via]]].flatten } << outcome { ring.flatten(3).size }
        r
        "##,
    );
}

/// The levels of `flatten`, counted from the receiver through nested
/// Arrays and `#to_ary` answers alike.
#[test]
fn flatten_levels_deep() {
    run_test(
        r##"
        k = Class.new { def initialize(v) = @v = v; def to_ary = @v }
        b = [0]
        12.times { |i| b = i.odd? ? [b, i] : [k.new(b), i] }
        r = (0..14).map do |l|
          c = b.dup
          [b.flatten(l).size, b.flatten(l).count { |e| e.is_a?(Array) }, c.flatten!(l).nil?, c.size]
        end
        r << b.flatten << b.flatten(nil) << b.flatten(-3) << b.flatten(2**31 - 1).size
        # The level is an `int`.
        [2**31, -2**31 - 1, 2**40, 2**70, 2.0**40].each do |l|
          r << ([[1]].flatten(l) rescue "#{$!.class}: #{$!.message}")
          r << ([[1]].flatten!(l) rescue "#{$!.class}: #{$!.message}")
        end
        r << [[1]].flatten(-2**31) << [[1]].flatten(1.9) << [[[1]]].flatten(1.9)
        deep = [k.new([1, k.new([2, [k.new([3, [4, [k.new([5])]]])]])])]
        r << deep.flatten << deep.flatten(3).size << deep.flatten(5).size
        r
        "##,
    );
}

/// `flatten`, `flatten!`, `join` and `*` keep a fresh Array an
/// element's `#to_ary` answered (as ActiveRecord's `Relation#to_ary`
/// answers `records.dup`) rooted while its own elements are probed,
/// with a collection inside the probe.
#[test]
fn flatten_and_join_root_to_ary_results() {
    run_test_once(
        r##"
            class GcElem
              def initialize(n) = @n = n
              def to_ary = (GC.start; nil)
              def to_s = (GC.start; "g#{@n}")
              def inspect = "g#{@n}"
            end
            class GcRows
              def initialize(n) = @n = n
              def to_ary = ["s#{@n}" * 2, GcElem.new(@n), "t#{@n}" * 2]
            end
            r = nil
            20.times do
              a = [GcRows.new(1), GcRows.new(2)]
              b = [GcRows.new(3), [GcRows.new(4)]]
              b.flatten!
              r = [a.flatten, b, a.join(","), a * "-", a.flatten(1)]
            end
            r.map { |x| x.is_a?(Array) ? x.map { _1.is_a?(GcElem) ? _1.inspect : _1 } : x }
            "##,
    );
}

/// `transpose` keeps every row `#to_ary` made rooted while the next
/// row's `#to_ary` runs, and `<=>` keeps the `#to_ary` answer rooted
/// across the elements' `<=>`.
#[test]
fn transpose_and_cmp_root_to_ary_results() {
    run_test_once(
        r##"
            class GcRow
              def initialize(n) = @n = n
              def to_ary = (GC.start; ["a#{@n}" * 2, "b#{@n}" * 2])
            end
            class GcCmp
              def <=>(o) = (GC.start; 0)
            end
            class GcCmpRow
              def to_ary = [GcCmp.new, "x" * 3, GcCmp.new, "y" * 3]
            end
            r = nil
            20.times do
              r = [
                [GcRow.new(1), GcRow.new(2), GcRow.new(3)].transpose,
                [GcCmp.new, GcCmp.new, GcCmp.new, GcCmp.new] <=> GcCmpRow.new,
              ]
            end
            r
            "##,
    );
}

/// `select`, `reject`, `partition` and `flat_map` hold what they have
/// collected in rooted Arrays, and `flat_map` reads the receiver as it
/// goes: a block that drops elements from the receiver (and collects)
/// must not leave them to be freed.
#[test]
fn select_family_roots_collected_elements() {
    run_test_once(
        r##"
            fresh = -> { (1..6).map { |i| "e#{i}" * 3 } }
            r = nil
            20.times do
              a = fresh.()
              k = 0
              sel = a.select { |x| a[k - 1] = "z" if k > 0; k += 1; GC.start; true }
              a = fresh.()
              rej = a.reject { |x| a.shift if a.size > 3; GC.start; false }
              a = fresh.()
              par = a.partition { |x| a.shift if a.size > 3; GC.start; true }
              a = fresh.()
              fm = a.flat_map { |x| a.pop if a.size > 3; GC.start; [x] }
              r = [sel, rej, par, fm]
            end
            r
            "##,
    );
}

/// `a[i] = v` and `a.[]=(i, v)` are `opt_aset` in CRuby, which stores
/// into an Array proper through `rb_ary_store`: an index before the start
/// or too big is reported ahead of the frozen receiver. `Array#[]=`
/// reached any other way, and a subclass, check the receiver first.
#[test]
fn index_assign_frozen_checks_the_index_first() {
    run_test(
        r##"
        class FrozenIndexSub < Array; end
        def by_syntax(a, i) = (a[i] = :v)
        def by_call(a, i) = a.[]=(i, :v)
        def by_send(a, i)
          a.send(:[]=, i, :v)
          :sent
        end
        def by_public_send(a, i) = a.public_send(:[]=, i, :v)
        def by_method(a, i) = a.method(:[]=).call(i, :v)
        def by_slice(a, i) = (a[i, 1] = :v)
        def attempt
          yield
        rescue IndexError, FrozenError => e
          [e.class, e.message]
        end
        frozen = [1, 2, 3].freeze
        sub = FrozenIndexSub.new([1, 2, 3]).freeze
        out = []
        40.times do |n|
          live = [1, 2, 3]
          [-4, -3, 0, 2, 3, 2**60 - 1, 2**61].each do |i|
            %i[by_syntax by_call by_send by_public_send by_method by_slice].each do |m|
              row = [frozen, sub].map { |a| attempt { send(m, a, i) } }
              row << attempt { send(m, live, i) } if i < 4
              out << [m, i, row] if n == 39
            end
          end
        end
        out
        "##,
    );
}

/// `==`, `<=>` and `inspect` enter an Array or a Hash nested in the
/// receiver without a call when its method is the builtin (#2930). One
/// with a method of its own — a subclass's, a singleton method, a
/// `to_ary` object on the other side — is still asked.
#[test]
fn nested_walks_call_what_is_redefined() {
    run_test(
        r##"
        $log = []
        class NestEqA < Array; def ==(o) = ($log << :eqa; super); end
        class NestCmpA < Array; def <=>(o) = ($log << :cmpa; super); end
        class NestInsA < Array; def inspect = "INS#{super}"; end
        class NestPlainA < Array; end
        class NestEqH < Hash; def ==(o) = ($log << :eqh; super); end
        class NestInsH < Hash; def inspect = "INSH#{super}"; end
        class NestLeaf
          attr_reader :v
          def initialize(v) = @v = v
          def ==(o) = ($log << [:leaf, @v]; o.is_a?(NestLeaf) && o.v == @v)
          def <=>(o) = ($log << [:lcmp, @v]; @v <=> o.v)
          def inspect = "L#{@v}"
        end
        class NestToAry
          def initialize(a) = @a = a
          def to_ary = @a
          def ==(o) = ($log << :toary_eq; o == @a)
        end
        r = []
        [NestEqA, NestCmpA, NestInsA, NestPlainA].each do |k|
          $log.clear
          a = k[1, k[2, k[3]]]
          b = k[1, k[2, k[3]]]
          r << ([[a], {x: a}] == [[b], {x: b}]) << ([[a]] == [[[1, [2, [3]]]]]) << ([[[1, [2, [3]]]]] == [[a]])
          r << ([[a]] <=> [[b]]) << ([[[1, [2, [4]]]]] <=> [[a]])
          r << [[a], {a => a}].inspect << $log.dup
        end
        [NestEqH, NestInsH].each do |k|
          $log.clear
          a = k[1, k[2, k[3, 4]]]
          b = k[1, k[2, k[3, 4]]]
          r << ([[a], {x: a}] == [[b], {x: b}]) << ([{1 => {2 => {3 => 4}}}] == [a])
          r << [[a], {a => a}].inspect << $log.dup
        end
        $log.clear
        x = [1, 2]
        def x.==(o) = ($log << :sing_eq; false)
        def x.<=>(o) = ($log << :sing_cmp; 7)
        def x.inspect = "SING"
        h = {a: 1}
        def h.==(o) = ($log << :sing_heq; true)
        def h.inspect = "SINGH"
        r << ([[x]] == [[[1, 2]]]) << ([[[1, 2]]] == [[x]]) << ([[x]] <=> [[[1, 2]]])
        r << [[x], {x => x}].inspect
        r << ([{k: h}] == [{k: {a: 2}}]) << [[h], {h => h}].inspect << $log.dup
        $log.clear
        r << ([[1, [2]]] == [NestToAry.new([1, [2]])]) << ([[[1, [2]]]] == [[NestToAry.new([1, [2]])]])
        r << ([[[1, [2]]]] <=> [[NestToAry.new([1, [2]])]]) << $log.dup
        $log.clear
        l = [[NestLeaf.new(1), [NestLeaf.new(2)]], {k: [NestLeaf.new(3)]}]
        m = [[NestLeaf.new(1), [NestLeaf.new(2)]], {k: [NestLeaf.new(4)]}]
        r << (l == m) << (l == l) << (l[0] <=> m[0]) << l.inspect << $log.dup
        # What `==` is between the leaves.
        nan = Float::NAN
        r << ([[nan]] == [[nan]]) << ([[nan]] == [[Float::NAN]]) << ({a: [nan]} == {a: [nan]})
        r << ([[1]] == [[1.0]]) << ([[1]].eql?([[1.0]])) << ([[2**70]] == [[2**70]]) << ([{a: [1r]}] == [{a: [1]}])
        r << ([[1, [2, 3]]] <=> [[1, [2]]]) << ([[1, [2]]] <=> [[1, [2, 3]]]) << ([[1, [2, 3]]] <=> [[1, 5]])
        r << ([[{a: 1}]] <=> [[{a: 1}]]) << ([[{a: 1}]] <=> [[{a: 2}]])
        r
        "##,
    );
}

/// Recursive structures, and what an element's method does to the
/// structure being walked: emptied (and collected), grown, shrunk.
#[test]
fn nested_walks_recursion_and_mutation() {
    run_test(
        r##"
        r = []
        a = [1]; a << a
        b = [1]; b << b
        r << (a == a) << (a == b) << ([a] == [b]) << (a == [1, a]) << (a == [1, [1, a]])
        r << (a <=> b) << ([a] <=> [b]) << (a <=> [1, [1, [2]]]) << a.inspect << [a, {k: a}].inspect
        h = {}; h[:h] = h
        g = {}; g[:h] = g
        r << (h == g) << ([h] == [g]) << (h == {h: h}) << h.inspect << [h, [h]].inspect
        m = [h]; h[:m] = m
        r << m.inspect << (m == [h]) << (m == [{h: h, m: [h]}])
        class NestMut
          def initialize(&b) = @b = b
          def ==(o) = (@b.call; true)
          def <=>(o) = (@b.call; 0)
          def inspect = (@b.call; "M")
        end
        outer = nil
        mk = -> { outer = [[[NestMut.new { outer.clear; GC.start }, 2, 3], 4], 5]; outer }
        r << (mk.() == [[[9, 2, 3], 4], 5]) << ([[[9, 2, 3], 4], 5] == mk.())
        r << (mk.() <=> [[[9, 2, 3], 4], 5]) << mk.().inspect
        inner = nil
        grow = -> { inner = [NestMut.new { inner << 9 }, 2]; [[inner]] }
        r << (grow.() == [[[1, 2]]]) << (grow.() <=> [[[1, 2]]]) << grow.().inspect
        shrink = -> { inner = [NestMut.new { inner.pop }, 2]; [[inner]] }
        r << (shrink.() == [[[1, 2]]]) << (shrink.() <=> [[[1, 2]]]) << (shrink.() <=> [[[1]]]) << shrink.().inspect
        hh = nil
        del = -> { hh = {a: {b: NestMut.new { hh[:a].delete(:c) }, c: 1}}; hh }
        r << (del.() == {a: {b: 1, c: 1}}) << del.().inspect
        add = -> { hh = {a: {b: NestMut.new { hh[:a][:z] = 1 }, c: 1}}; hh }
        r << ((add.() == {a: {b: 1, c: 1}}) rescue $!.message) << (add.().inspect rescue $!.message)
        # An error from inside leaves nothing behind.
        boom = Class.new do
          def ==(o) = raise("boom eq")
          def <=>(o) = raise("boom cmp")
          def inspect = raise("boom ins")
        end
        r << (([[{k: [boom.new]}]] == [[{k: [1]}]]) rescue $!.message)
        r << (([[[boom.new]]] <=> [[[1]]]) rescue $!.message)
        r << ([[{k: [boom.new]}]].inspect rescue $!.message)
        r << (a == b) << a.inspect << (h == g) << h.inspect
        r
        "##,
    );
}

/// A redefinition of the builtin itself is seen by the walk, and so is
/// its undoing; a `:c_call` tracer sees every level's call.
#[test]
fn nested_walks_see_a_redefined_builtin() {
    run_test_once(
        r##"
        $log = []
        r = []
        class Array
          alias __nest_eq ==
          def ==(o) = ($log << :patched; __nest_eq(o))
          alias __nest_ins inspect
          def inspect = "P#{__nest_ins}"
          alias __nest_cmp <=>
          def <=>(o) = ($log << :cmp; __nest_cmp(o))
        end
        r << ([[[1]], {k: [2]}] == [[[1]], {k: [2]}]) << ([[1, [2]]] <=> [[1, [3]]]) << $log.dup
        r << [[1], {k: [2]}].inspect << {k: [[2]]}.inspect
        class Array
          alias == __nest_eq
          alias inspect __nest_ins
          alias <=> __nest_cmp
        end
        $log.clear
        r << ([[[1]], {k: [2]}] == [[[1]], {k: [2]}]) << ([[1, [2]]] <=> [[1, [3]]]) << $log.dup
        r << [[1], {k: [2]}].inspect
        class Hash
          alias __nest_heq ==
          def ==(o) = ($log << :hpatched; __nest_heq(o))
          alias __nest_hins inspect
          def inspect = "PH#{__nest_hins}"
        end
        r << ([[{a: {b: 1}}]] == [[{a: {b: 1}}]]) << [[{a: {b: 1}}]].inspect << $log.dup
        class Hash
          alias == __nest_heq
          alias inspect __nest_hins
        end
        $log.clear
        r << ([[{a: {b: 1}}]] == [[{a: {b: 1}}]]) << [[{a: {b: 1}}]].inspect << $log.dup
        calls = []
        tp = TracePoint.new(:c_call) do |x|
          calls << x.method_id if [:==, :inspect, :<=>].include?(x.method_id) && x.defined_class == Array
        end
        tp.enable { [[[1]]].__nest_eq([[[1]]]); [[[1]]].__nest_ins; [[[1]]].__nest_cmp([[[2]]]) }
        r << calls.tally << ([[[1]]] == [[[1]]])
        r
        "##,
    );
}

/// #2944: `eql?` and `hash` enter a nested Array or Hash without a call
/// too, and an element's `eql?` / `hash` that takes it out of the
/// structure and collects used to leave them reading a freed object.
#[test]
fn eql_and_hash_hold_the_nested_container_they_walk() {
    run_test_once(
        r##"
        class NestEvil
          def initialize(outer) = @outer = outer
          def churn
            @outer.clear
            GC.start
            $keep = Array.new(3000) { |i| "string number #{i} that is long enough to be on the heap" }
          end
          def hash = (churn; 1)
          def eql?(o) = (churn; true)
        end
        r = []
        3.times do
          outer = []
          outer << [[NestEvil.new(outer), 2, 3, 4, 5, 6, 7, 8, 9, 10], 4, 5]
          r << outer.eql?([[[NestEvil.new([]), 2, 3, 4, 5, 6, 7, 8, 9, 10], 4, 5]])
          outer = []
          outer << [[NestEvil.new(outer), 2, 3, 4, 5, 6, 7, 8, 9, 10], 4, 5]
          r << outer.hash.class
          outer = []
          outer << {[NestEvil.new(outer), 2, 3, 4, 5, 6, 7, 8, 9, 10] => 1, 4 => 5}
          r << outer.hash.class
          outer = []
          outer << {k: [NestEvil.new(outer), 2, 3, 4, 5, 6, 7, 8, 9, 10], l: [4, 5]}
          r << outer.eql?([{k: [NestEvil.new([]), 2, 3, 4, 5, 6, 7, 8, 9, 10], l: [4, 5]}])
        end
        r
        "##,
    );
}


/// `Array#zip` asks an argument for `to_ary` before it walks its `each`
/// (#3092).
#[test]
fn array_zip_asks_for_to_ary() {
    run_test_with_prelude(
        r##"
        [D, D2, D3, D4, D5, D6].map { |k|
          [m{[1].zip(k.new)}, m{[1].zip([2], k.new) {}}, m{r = []; [1].zip(k.new) { |x| r << x }; r}] } +
        [m{[1, 2].zip(1..)}, m{[1].zip(nil)}, m{[1].zip(1)}]
        "##,
        r##"
        def m
          yield.inspect
        rescue Exception => e
          "#{e.class}: #{e.message}"
        end
        class D; def each; yield 1; end; def to_ary = 1; end
        class D2; def each; yield 1; end; def to_ary = nil; end
        class D3; def each; yield 1; end; def to_ary = raise("boom"); end
        class D4; def each; yield 1; end; def method_missing(n, *) = n == :to_ary ? [5] : super; def respond_to_missing?(n, p) = n == :to_ary; end
        class D5; end
        class D6; def to_ary = [3]; end
        "##,
    );
}

#[test]
fn join_cycle_on_first_descent() {
    run_test_error("a = []; a << a; a.join");
    run_test_error("a = []; a << [a]; a.join");
    run_test_error(r#"a = []; a << a; a * ",""#);
    run_tests(&[
        r#"a = ["a", "b"]; [a, a].join("-")"#,
        r#"a = ["a", "b"]; [a, a] * "-""#,
    ]);
}

#[test]
fn pack_base64_no_wrap_string() {
    run_tests(&[
        r#"["", "a", "ab", "abc", "\x00\xff".b, "あ" * 64].map { |s| x = [s, nil].pack("m0"); [x, x.encoding.name, x.ascii_only?] }"#,
        r#"s = +"prefix"; r = ["abc"].pack("m0", buffer: s); [s, r.equal?(s)]"#,
        r#"o = Object.new; def o.to_str = "abc"; [o].pack("m0")"#,
    ]);
    run_test_error(r#"[].pack("m0")"#);
}
