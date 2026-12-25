use crate::tests::*;

#[test]
fn struct_test() {
    let prelude = r#"
        Customer = Struct.new(:name, :address) do
            def greeting
                "Hello #{name} at #{address}!"
            end
        end
        "#;
    let code = r#"
        [Customer.new("Dave", "New York").greeting, Customer["Gave", "Hawaii"].greeting]
        "#;
    run_test_with_prelude(code, prelude);
}

#[test]
fn struct_subclass() {
    let prelude = r##"
        class S < Struct.new(:name, :address)
        end
        "##;
    let code = r##"
        s = S.new("Dave", "New York")
        "#{s.name} #{s.address} #{s} #{s.inspect}"
        "##;
    run_test_with_prelude(code, prelude);
}

#[test]
fn struct_new() {
    // `run_test_once` because naming the struct registers `Struct::Foo`;
    // re-running 25 times would warn on re-initializing the constant.
    run_test_once(
        r###"
            Struct.new("Foo", :a, :b).to_s
        "###,
    );
    run_test(
        r###"
            Struct.new(:a, :b, :c).new.members
        "###,
    );
    run_test(
        r###"
            Struct.new(:a, :b, :c).members
        "###,
    );
}

#[test]
fn struct_inspect() {
    let prelude = r###"
        S = Struct.new(:a,:b)
        "###;
    let code = r###"
        s = S.new(100,200)
        [s.a, s.b, s.inspect]
        "###;
    run_test_with_prelude(code, prelude);
}

#[test]
fn struct_eq() {
    let prelude = r##"
        S = Struct.new(:a, :b)
        T = Struct.new(:a, :b)
        "##;
    let code = r##"
        res = []
        # equal structs
        res << (S.new(1, 2) == S.new(1, 2))
        # different values
        res << (S.new(1, 2) == S.new(1, 3))
        # different struct classes with same members and values
        res << (S.new(1, 2) == T.new(1, 2))
        # comparison with non-struct
        res << (S.new(1, 2) == [1, 2])
        # eql? behaves the same as ==
        res << (S.new(1, 2).eql?(S.new(1, 2)))
        res << (S.new(1, 2).eql?(S.new(1, 3)))
        # nested structs
        res << (S.new(S.new(1, 2), 3) == S.new(S.new(1, 2), 3))
        res << (S.new(S.new(1, 2), 3) == S.new(S.new(1, 9), 3))
        # default (nil) members
        res << (S.new == S.new)
        res << (S.new(1) == S.new)
        res
        "##;
    run_test_with_prelude(code, prelude);
}

#[test]
fn struct_ne() {
    let prelude = r##"
        S = Struct.new(:a, :b)
        T = Struct.new(:a, :b)
        "##;
    let code = r##"
        res = []
        # equal structs
        res << (S.new(1, 2) != S.new(1, 2))
        # different values
        res << (S.new(1, 2) != S.new(1, 3))
        # different struct classes
        res << (S.new(1, 2) != T.new(1, 2))
        # comparison with non-struct
        res << (S.new(1, 2) != [1, 2])
        # nested structs
        res << (S.new(S.new(1, 2), 3) != S.new(S.new(1, 2), 3))
        res << (S.new(S.new(1, 2), 3) != S.new(S.new(1, 9), 3))
        # default (nil) members
        res << (S.new != S.new)
        res << (S.new(1) != S.new)
        res
        "##;
    run_test_with_prelude(code, prelude);
}

#[test]
fn struct_method_added() {
    run_test_with_prelude(
        r##"
        $added
        "##,
        r##"
        $added = []
        S = Struct.new(:x, :y) do
          def self.method_added(name)
            $added << name
          end
        end
        "##,
    );
    run_test_once(
        r##"
        $added = []
        class Module
          alias_method :orig_method_added, :method_added
          def method_added(name)
            $added << name if self.ancestors.include?(Struct)
            orig_method_added(name)
          end
        end
        S = Struct.new(:x, :y)
        $added
        "##,
    );
}

#[test]
fn struct_custom_initialize_super() {
    // A user-defined `initialize` inside `Struct.new(...) do ... end` must
    // be able to reach the default member-assignment initializer via
    // `super(...)`. Regression test for a bug where the subclass shadowed
    // the default initialize, leaving `super` to fall through to
    // `Object#initialize` and silently drop all positional args (so every
    // member ended up `nil`).
    run_test_with_prelude(
        r##"
            v = V.new(7)
            [v.a, v.b, v.c]
            "##,
        r##"
            V = Struct.new(:a, :b, :c) do
              def initialize(a)
                super(a, 99, -1)
              end
            end
            "##,
    );
}

#[test]
fn struct_initialize_visibility() {
    // `initialize` on Struct must be private, matching CRuby. Calling
    // `instance.initialize(...)` directly should raise NoMethodError.
    run_test_with_prelude(
        r##"
            [
              Struct.private_method_defined?(:initialize, false),
              Struct.public_method_defined?(:initialize, false),
              S.instance_method(:initialize).owner == Struct,
            ]
            "##,
        r##"
            S = Struct.new(:a, :b)
            "##,
    );
}

#[test]
fn struct_block_constant_lexical_scope() {
    // CRuby semantics: a constant assigned inside the `Struct.new ... do
    // ... end` block goes to the *lexical* scope (top-level here), not to
    // the new Struct subclass. Methods defined in the same block resolve
    // the constant via the same lexical chain.
    run_test_with_prelude(
        r##"
            [S.new(0).flag, S.constants, Object.constants.include?(:FLAGS)]
            "##,
        r##"
            S = Struct.new(:x) do
              FLAGS = { foo: 1 }
              def flag
                FLAGS[:foo]
              end
            end
            "##,
    );
}

// ----- Tests for the iteration / accessor / introspection sweep -----

#[test]
fn struct_iteration_methods() {
    // PR for core/method/struct sweep: Struct gains a Ruby-side
    // implementation of Enumerable-friendly accessors.
    let prelude = r#"
        S = Struct.new(:a, :b, :c)
        s = S.new(10, 20, 30)
        "#;
    run_test_with_prelude(r#"s.size"#, prelude);
    run_test_with_prelude(r#"s.length"#, prelude);
    run_test_with_prelude(r#"s.to_a"#, prelude);
    run_test_with_prelude(r#"s.values"#, prelude);
    run_test_with_prelude(r#"s.deconstruct"#, prelude);
    run_test_with_prelude(r#"s.to_h"#, prelude);
    run_test_with_prelude(r#"s.each.to_a"#, prelude);
    run_test_with_prelude(r#"s.each_pair.to_a"#, prelude);
}

#[test]
fn struct_index_access() {
    let prelude = r#"
        S = Struct.new(:a, :b, :c)
        s = S.new(10, 20, 30)
        "#;
    run_test_with_prelude(r#"[s[0], s[1], s[2]]"#, prelude);
    run_test_with_prelude(r#"[s[:a], s[:b], s[:c]]"#, prelude);
    run_test_with_prelude(r#"[s["a"], s["b"], s["c"]]"#, prelude);
    run_test_with_prelude(r#"[s[-1], s[-3]]"#, prelude);
    run_test_with_prelude(
        r#"
            t = S.new(10, 20, 30)
            t[0] = 100
            t[:b] = 200
            t.to_a
            "#,
        prelude,
    );
    // Out-of-range index raises IndexError; unknown member raises NameError.
    run_test_error(r#"S = Struct.new(:a); S.new(1)[5]"#);
    run_test_error(r#"S = Struct.new(:a); S.new(1)[:nope]"#);
}

#[test]
fn struct_values_at() {
    let prelude = r#"
        S = Struct.new(:a, :b, :c)
        s = S.new(10, 20, 30)
        "#;
    run_test_with_prelude(r#"s.values_at(0, 2)"#, prelude);
    run_test_with_prelude(r#"s.values_at(0..2)"#, prelude);
    run_test_with_prelude(r#"s.values_at(0..3)"#, prelude);
    run_test_with_prelude(r#"s.values_at"#, prelude);
    run_test_error(r#"S = Struct.new(:a, :b); S.new.values_at(3)"#);
    run_test_error(r#"S = Struct.new(:a, :b); S.new.values_at(-3)"#);
    run_test_error(r#"S = Struct.new(:a, :b); S.new.values_at("x")"#);
}

#[test]
fn struct_dig_traversal() {
    let prelude = r#"
        Inner = Struct.new(:b)
        Outer = Struct.new(:a)
        o = Outer.new(Inner.new({k: 1}))
        "#;
    run_test_with_prelude(r#"o.dig(:a, :b, :k)"#, prelude);
    // Unknown key returns nil (not NameError) when used via dig.
    run_test_with_prelude(r#"o.dig(:nope, 0)"#, prelude);
    // Intermediate nil short-circuits.
    run_test_with_prelude(r#"o.dig(:a, :b, :missing, 0)"#, prelude);
}

#[test]
fn struct_deconstruct_keys_basic() {
    let prelude = r#"
        S = Struct.new(:x, :y, :z)
        s = S.new(1, 2, 3)
        "#;
    run_test_with_prelude(r#"s.deconstruct_keys([:x, :y])"#, prelude);
    run_test_with_prelude(r#"s.deconstruct_keys(["x", "y"])"#, prelude);
    run_test_with_prelude(r#"s.deconstruct_keys([0, 1])"#, prelude);
    run_test_with_prelude(r#"s.deconstruct_keys([0, :x])"#, prelude);
    run_test_with_prelude(r#"s.deconstruct_keys(nil)"#, prelude);
    // More keys requested than struct has -> empty hash.
    run_test_with_prelude(r#"s.deconstruct_keys([:x, :y, :z, :w])"#, prelude);
}

#[test]
fn struct_to_h_raw_slots() {
    // `to_h` (Rust, shared with Data) reads the raw slots and the
    // class's members: reader, `members` and `each_pair` overrides do not
    // count. The block form converts each pair as `Hash#to_h` does, and
    // `deconstruct_keys(nil)` passes its own block on. A String key is
    // stored as a frozen copy; an index key through NUM2LONG.
    run_test_once(
        r#"
        S = Struct.new(:x, :y) do
          def x = 100
          def members = [:z]
          def each_pair = raise("no")
        end
        K = Struct.new(:a, :b, keyword_init: true)
        L = Struct.new(:a, :b, :c, :d, :e, :f, :g, :h)
        class Sub < S; end
        class TI; def to_int = 1; end
        s = S.new(1, 2)
        l = L.new(*1..8)
        r = []
        r << s.to_h << K.new(a: 1, b: 2).to_h << l.to_h << Sub.new(3, 4).to_h
        r << s.to_h { |k, v| [v, k] } << (s.to_h { 1 } rescue $!)
        r << (s.to_h { [1] } rescue $!) << l.to_h { |k, v| [k.to_s, v * 2] }
        r << s.deconstruct_keys(nil) { |k, v| [v, k] } << s.deconstruct_keys([-1, -2])
        r << s.deconstruct_keys([2]) << s.deconstruct_keys([TI.new]) << s.deconstruct_keys([1.5])
        r << (s.deconstruct_keys([2**70]) rescue $!) << (s.deconstruct_keys([Object.new]) rescue $!)
        r << (s.deconstruct_keys(1) rescue $!) << l.deconstruct_keys([:h, "a", 3])
        k = +"y"
        h = s.deconstruct_keys([k])
        r << h.keys[0].frozen? << h.keys[0].equal?(k)
        30.times { s.to_h; l.to_h; s.deconstruct_keys([:x]) }
        r.map { _1.inspect.gsub(/0x\h+/, "0x") }
        "#,
    );
}

#[test]
fn struct_inspect_qualified_name() {
    // Nested struct uses fully-qualified module path; anonymous
    // structs render without a class label.
    run_test_with_prelude(
        r#"
            M::N.new(1, 2).inspect
            "#,
        r#"
            module M
              N = Struct.new(:a, :b)
            end
            "#,
    );
    run_test(r#"Struct.new(:x).new("hello").inspect"#);
}

#[test]
fn struct_initialize_explicit_nil() {
    // Members not provided to `new` are explicitly set to nil so they
    // appear in `instance_variables` (matching CRuby's behavior of
    // initializing all member slots).
    run_test_with_prelude(
        r#"
            s = S.new(1)
            [s.a, s.b, s.c]
            "#,
        r#"
            S = Struct.new(:a, :b, :c)
            "#,
    );
}

#[test]
fn struct_duplicate_member_raises() {
    run_test_error(r#"Struct.new(:a, :b, :a)"#);
}

// ----- Slot-array storage migration regressions -----

#[test]
fn struct_members_not_visible_as_ivars() {
    // Members live in the per-instance slot vector, not as ivars.
    // `instance_variables` therefore returns `[]` (matching CRuby
    // `RStruct` semantics) and `instance_variable_get(:@a)` returns
    // nil rather than the member value.
    run_test_with_prelude(
        r#"
            s = S.new(1, 2, 3)
            s.instance_variables
            "#,
        r#"
            S = Struct.new(:a, :b, :c)
            "#,
    );
    run_test_with_prelude(
        r#"
            s = S.new("v", 2)
            s.instance_variable_get(:@a).nil?
            "#,
        r#"
            S = Struct.new(:a, :b)
            "#,
    );
    // User-set ivars on a Struct still appear in the introspection.
    run_test_with_prelude(
        r#"
            s = S.new(1)
            s.instance_variable_set(:@x, 99)
            [s.instance_variables, s.instance_variable_get(:@x)]
            "#,
        r#"
            S = Struct.new(:a)
            "#,
    );
}

#[test]
fn struct_member_access_via_slots() {
    // Reader and writer accessors round-trip through the slot
    // vector. After mutation, the value reflects the new slot
    // contents, not any stale ivar.
    run_test_with_prelude(
        r#"
            s = S.new(1, 2)
            s.x = 100
            s[:y] = 200
            [s.x, s.y, s.to_a]
            "#,
        r#"
            S = Struct.new(:x, :y)
            "#,
    );
}

#[test]
fn struct_methods_read_slots_not_accessors() {
    // `to_a` / `to_h` / `[]` / `each` / `values_at` / `dig` /
    // `deconstruct_keys` / `select` read the raw slots, as CRuby's
    // do, so an overridden accessor is bypassed (Rails'
    // `ParamsWrapper::Options#name` computes its default from
    // `to_h`; going through `name` there would recurse into nil).
    run_test_with_prelude(
        r#"
            o = OverrideS.new(nil, [], nil)
            r = [o.to_h, o.to_a, o[:klass], o[2], o.values_at(0, 2), o.dig(:klass), o.deconstruct_keys([:klass])]
            r << o.each.to_a << o.each_pair.to_a << o.select { true } << o.to_h { |k, v| [k, v] }
            o[:klass] = 3
            o[0] = :n
            r << o.to_a << o.klass << o.name
            r
            "#,
        r#"
            class OverrideS < Struct.new(:name, :format, :klass)
              def name = super || "computed-#{to_h[:klass].inspect}"
              def klass = :overridden
            end
            "#,
    );
}

#[test]
fn struct_slot_builtins_bounds() {
    // `__slot_get` / `__slot_set` are private and range-checked;
    // `[]` maps its own indices first, so only a direct call sees
    // the builtin's IndexError.
    // monoruby-only builtins, so not oracle-checked.
    let v = run_test_no_result_check(
        r#"
            s = Struct.new(:a, :b).new(1, 2)
            r = [s.send(:__slot_get, 1), s.send(:__slot_set, 0, :z), s.to_a]
            r << (begin; s.send(:__slot_get, 2); rescue IndexError => e; e.message; end)
            r << (begin; s.send(:__slot_set, -1, 0); rescue IndexError => e; e.message; end)
            r << (begin; s.freeze.send(:__slot_set, 0, 0); rescue FrozenError => e; e.class.to_s; end)
            r << (begin; s.__slot_get(0); rescue NoMethodError => e; e.message.include?("private"); end)
            expected = [2, :z, [:z, 2], "offset 2 too large for struct(size:2)", "offset -1 too small for struct(size:2)", "FrozenError", true]
            raise "got #{r.inspect}" unless r == expected
            r.size
            "#,
    );
    assert_eq!(v.try_fixnum(), Some(7));
}

#[test]
fn struct_dup_copies_slots() {
    // Dup'd Struct instances have independent slot vectors;
    // mutating one doesn't affect the other.
    run_test_with_prelude(
        r#"
            a = S.new(1, 2)
            b = a.dup
            b.a = 99
            [a.a, b.a]
            "#,
        r#"
            S = Struct.new(:a, :b)
            "#,
    );
}

#[test]
fn struct_default_nil_members() {
    // Members not provided to `new` are nil and appear in `to_a`,
    // not as ivars.
    run_test_with_prelude(
        r#"
            s = S.new(1)
            [s.to_a, s.instance_variables]
            "#,
        r#"
            S = Struct.new(:a, :b, :c)
            "#,
    );
}

// ----- Struct.new edge cases -----

#[test]
fn struct_new_singleton_methods() {
    // `setup_struct` defines `inspect` on the class's singleton too.
    run_test_with_prelude(
        r#"
            [S.singleton_methods.sort, S.method(:inspect).owner.inspect, S.inspect,
             Class.new(S).singleton_methods.sort]
            "#,
        r#"
            S = Struct.new(:a)
            "#,
    );
}

#[test]
fn struct_new_keyword_init_kwarg() {
    // `Struct.new(:a, :b, keyword_init: true|false|nil)` parses the
    // trailing kwarg and stores it on the new class. `keyword_init?`
    // returns the stored value verbatim. Member parsing must not
    // see the kwarg as a positional Symbol.
    run_test_with_prelude(
        r#"
            [S.keyword_init?, S.members]
            "#,
        r#"
            S = Struct.new(:a, :b, keyword_init: true)
            "#,
    );
    run_test_with_prelude(
        r#"
            [S.keyword_init?, S.members]
            "#,
        r#"
            S = Struct.new(:a, :b, keyword_init: false)
            "#,
    );
    run_test_with_prelude(
        r#"
            [S.keyword_init?, S.members]
            "#,
        r#"
            S = Struct.new(:a, :b, keyword_init: nil)
            "#,
    );
    // No kwarg at all -> nil.
    run_test(r#"Struct.new(:a, :b).keyword_init?"#);
}

#[test]
fn struct_new_first_arg_nil() {
    // `nil` as the first arg makes the struct anonymous (not stored
    // under `Struct::Foo`); members start at the second arg.
    run_test_with_prelude(
        r#"
            [A.name.nil? || A.name.match?(/^A$/) ? :ok : A.name, A.members]
            "#,
        r#"
            A = Struct.new(nil, :x, :y)
            "#,
    );
    run_test(
        r#"
            klass = Struct.new(nil, :a)
            klass.new(42).a
            "#,
    );
}

#[test]
fn struct_new_first_arg_string_constant() {
    // A String beginning with an uppercase letter names the struct
    // and registers it under `Struct`. Lowercase raises NameError.
    // We use `run_test_once` because re-defining `Struct::Foo` 25
    // times in a row would conflict with the warn-on-redefine
    // semantics of CRuby.
    run_test_once(
        r#"
            klass = Struct.new("StructSlotTestNamed", :a, :b)
            [klass == Struct::StructSlotTestNamed, klass.members]
            "#,
    );
    run_test_error(r#"Struct.new("lowercase_invalid", :a)"#);
}

// ----- Struct#initialize argument-count behavior -----

#[test]
fn struct_initialize_arg_count_mismatch() {
    // Too many positional arguments raises ArgumentError. Fewer
    // arguments than members are accepted; missing slots are nil.
    run_test_error(
        r#"
            S = Struct.new(:a, :b)
            S.new(1, 2, 3)
            "#,
    );
    run_test_with_prelude(
        r#"
            [S.new.to_a, S.new(1).to_a, S.new(1, 2).to_a, S.new(1, 2, 3).to_a]
            "#,
        r#"
            S = Struct.new(:a, :b, :c)
            "#,
    );
}

// ----- Struct#==, Struct#!= heterogeneous comparisons -----

#[test]
fn struct_eq_with_non_struct() {
    // `==` against a non-Struct (Array, nil, String, Integer)
    // returns false. `!=` is the negation.
    run_test_with_prelude(
        r#"
            s = S.new(1, 2, 3)
            [s == [1, 2, 3], s == nil, s == "x", s == 1, s == :sym]
            "#,
        r#"
            S = Struct.new(:a, :b, :c)
            "#,
    );
    run_test_with_prelude(
        r#"
            s = S.new(1, 2, 3)
            [s != [1, 2, 3], s != nil, s != "x"]
            "#,
        r#"
            S = Struct.new(:a, :b, :c)
            "#,
    );
    // Different Struct subclasses with identical members/values are
    // NOT equal -- class identity matters.
    run_test_with_prelude(
        r#"
            [S.new(1, 2) == T.new(1, 2), S.new(1, 2) != T.new(1, 2)]
            "#,
        r#"
            S = Struct.new(:a, :b)
            T = Struct.new(:a, :b)
            "#,
    );
}

// ----- Slot reader/writer JIT-compiled accessor -----

#[test]
fn struct_slot_reader_jitted() {
    // `run_test` runs the body 25 times, well past the JIT
    // compilation threshold (5 calls in test mode), so this also
    // exercises the JIT-inlined `LoadStructSlot` path.
    run_test_with_prelude(
        r#"
            s = S.new(10, 20, 30)
            n = 0
            1000.times { n += s.a + s.b + s.c }
            n
            "#,
        r#"
            S = Struct.new(:a, :b, :c)
            "#,
    );
}

#[test]
fn struct_slot_writer_jitted() {
    // Hot loop hits the JIT-inlined `StoreStructSlot` after the
    // class guard. The frozen-check happens via the `GuardFrozen`
    // deopt; here the receiver is mutable so the deopt never
    // fires.
    run_test_with_prelude(
        r#"
            s = S.new(0)
            1000.times { s.counter = s.counter + 1 }
            s.counter
            "#,
        r#"
            S = Struct.new(:counter)
            "#,
    );
}

#[test]
fn struct_writer_frozen_raises() {
    // The wrapper-level frozen check (via `set_struct_slot_with_check`)
    // raises FrozenError on a frozen receiver.
    run_test_with_prelude(
        r#"
            s = S.new(1).freeze
            begin
              s.x = 2
              :no_error
            rescue FrozenError
              :ok
            end
            "#,
        r#"
            S = Struct.new(:x)
            "#,
    );
}

#[test]
fn struct_member_method_metadata() {
    // Member readers/writers are still introspectable as Ruby
    // methods of the struct subclass even though they live in
    // dedicated `FuncKind::StructReader` / `StructWriter` slots.
    run_test_with_prelude(
        r#"
            [
              S.instance_method(:a).arity,
              S.instance_method(:a=).arity,
              S.instance_method(:a).owner == S,
            ]
            "#,
        r#"
            S = Struct.new(:a, :b)
            "#,
    );
}

// ----- Struct#hash -----

#[test]
fn struct_hash_basic_invariants() {
    // Same class + same content -> same hash. Hash is an Integer.
    run_test_with_prelude(
        r#"
            a = S.new(1, 2)
            b = S.new(1, 2)
            [a.hash == b.hash, a.hash.is_a?(Integer)]
            "#,
        r#"
            S = Struct.new(:a, :b)
            "#,
    );
    // Same class + different content -> different hash (overwhelmingly
    // likely; a collision would be a real PRF surprise).
    run_test_with_prelude(
        r#"
            S.new(1, 2).hash != S.new(1, 3).hash
            "#,
        r#"
            S = Struct.new(:a, :b)
            "#,
    );
    // Different struct classes with identical content -> different hash.
    // The class identity is folded into the hash, matching CRuby.
    run_test_with_prelude(
        r#"
            A.new(1).hash != B.new(1).hash
            "#,
        r#"
            A = Struct.new(:x)
            B = Struct.new(:x)
            "#,
    );
    // dup'd struct hashes the same as the original.
    run_test_with_prelude(
        r#"
            s = S.new(10, 20)
            s.hash == s.dup.hash
            "#,
        r#"
            S = Struct.new(:a, :b)
            "#,
    );
}

#[test]
fn struct_hash_eql_implies_same_hash() {
    // The contract Hash relies on: `a.eql?(b)` => `a.hash == b.hash`.
    run_test_with_prelude(
        r#"
            a = S.new(1, "x")
            b = S.new(1, "x")
            [a.eql?(b), a.hash == b.hash]
            "#,
        r#"
            S = Struct.new(:a, :b)
            "#,
    );
}

#[test]
fn struct_hash_recursive_self_cycle() {
    // Self-recursive struct must hash without StackOverflow. Equal
    // self-cycles still produce equal hashes.
    run_test_with_prelude(
        r#"
            x = S.new(nil, "tag")
            x.a = x
            y = S.new(nil, "tag")
            y.a = y
            [x.hash.is_a?(Integer), x.hash == y.hash]
            "#,
        r#"
            S = Struct.new(:a, :b)
            "#,
    );
}

#[test]
fn struct_hash_recursive_outer_semantics() {
    // Two structs with cycles at *different* depths still produce the
    // same hash. This is what `exec_recursive_outer` buys us — any
    // recursion at any depth surfaces to the outer call as the same
    // sentinel, so depth-shape doesn't leak into the hash.
    run_test_with_prelude(
        r#"
            x = S.new(nil, "tag")
            x.a = x                # depth-1 cycle
            y = S.new(nil, "tag")
            y.a = x                # depth-2 cycle (y -> x -> x)
            x.hash == y.hash
            "#,
        r#"
            S = Struct.new(:a, :b)
            "#,
    );
}

#[test]
fn struct_hash_module_override() {
    // An `include`d module's `hash` shadows Struct's: the per-subclass
    // installation is gone, so method lookup walks `S -> iclass(mod) ->
    // Struct` and finds the module's `hash` first.
    run_test_with_prelude(
        r#"
            S.new(1).hash
            "#,
        r#"
            mod = Module.new do
              def hash
                42
              end
            end
            S = Struct.new(:arg) do
              include mod
            end
            "#,
    );
}

#[test]
fn struct_hash_keyword_init() {
    // keyword_init structs hash like any other struct: members in slot
    // order, class folded in.
    run_test_with_prelude(
        r#"
            a = S.new(name: "elefant", legs: 4)
            b = S.new(name: "elefant", legs: 4)
            c = S.new(name: "elefant", legs: 2)
            [a.hash == b.hash, a.hash != c.hash]
            "#,
        r#"
            S = Struct.new(:name, :legs, keyword_init: true)
            "#,
    );
}

// ----- Struct#initialize: kwargs, keyword_init: true, error paths -----

#[test]
fn struct_init_implicit_kwargs() {
    // Plain struct (no `keyword_init:`) accepts kwargs whose keys are
    // member names — Ruby 3.2+ implicit-kwargs behavior. Equivalent to
    // a positional call.
    run_test_with_prelude(
        r#"
            pos = T.new("3.2", "OS")
            kw = T.new(version: "3.2", platform: "OS")
            [pos == kw, kw.version, kw.platform]
            "#,
        r#"
            T = Struct.new(:version, :platform)
            "#,
    );
    // Subset of kwargs is allowed: missing members default to nil.
    run_test_with_prelude(
        r#"
            s = T.new(b: 20)
            [s.a, s.b, s.c]
            "#,
        r#"
            T = Struct.new(:a, :b, :c)
            "#,
    );
}

#[test]
fn struct_init_explicit_hash_is_positional() {
    // A literal Hash positional is one positional value (NOT
    // unpacked as kwargs), distinguishing it from `T.new(a: 1)`.
    run_test_with_prelude(
        r#"
            s = T.new({a: 1, b: 2})
            [s.a, s.b]
            "#,
        r#"
            T = Struct.new(:a, :b)
            "#,
    );
}

#[test]
fn struct_init_pos_plus_kwargs_appends() {
    // `T.new("a", b: "b")` for a plain struct: kwargs become a single
    // positional Hash appended after positionals. The CRuby spec
    // explicitly tests this "treats keyword arguments as a positional
    // parameter" behavior for non-`keyword_init:` structs.
    run_test_with_prelude(
        r#"
            s = T.new("a", b: "b")
            [s.a, s.b]
            "#,
        r#"
            T = Struct.new(:a, :b)
            "#,
    );
    // 3-member struct, 1 positional + kwargs -> kwargs become member 1,
    // member 2 stays nil.
    run_test_with_prelude(
        r#"
            s = T.new("a", b: "b", c: "c")
            [s.a, s.b, s.c]
            "#,
        r#"
            T = Struct.new(:a, :b, :c)
            "#,
    );
}

#[test]
fn struct_init_implicit_kwargs_unknown_key_raises() {
    // Plain struct: kwargs key that doesn't name a member is
    // ArgumentError (not silently dropped).
    run_test_error(
        r#"
            T = Struct.new(:a, :b)
            T.new(c: 1)
            "#,
    );
}

#[test]
fn struct_init_keyword_init_true_accepts_kwargs() {
    // The canonical keyword_init: true call: kwargs map to members.
    run_test_with_prelude(
        r#"
            s = S.new(name: "elefant", legs: 4)
            [s.name, s.legs]
            "#,
        r#"
            S = Struct.new(:name, :legs, keyword_init: true)
            "#,
    );
}

#[test]
fn struct_init_keyword_init_true_accepts_single_hash() {
    // keyword_init: true also accepts a single positional Hash (treated
    // as kwargs). The keys are still validated against members.
    run_test_with_prelude(
        r#"
            s = S.new({name: "elefant", legs: 4})
            [s.name, s.legs]
            "#,
        r#"
            S = Struct.new(:name, :legs, keyword_init: true)
            "#,
    );
}

#[test]
fn struct_init_keyword_init_true_partial_keys() {
    // keyword_init: true with a subset of keys: missing members default
    // to nil.
    run_test_with_prelude(
        r#"
            s = S.new(name: "elefant")
            [s.name, s.legs]
            "#,
        r#"
            S = Struct.new(:name, :legs, keyword_init: true)
            "#,
    );
}

#[test]
fn struct_init_keyword_init_true_no_args() {
    // keyword_init: true with no args at all: every member is nil.
    run_test_with_prelude(
        r#"
            s = S.new
            [s.name, s.legs]
            "#,
        r#"
            S = Struct.new(:name, :legs, keyword_init: true)
            "#,
    );
}

#[test]
fn struct_init_keyword_init_truthy_value_normalized() {
    // `keyword_init: 1` (truthy non-true) acts as `keyword_init: true`,
    // and `keyword_init?` returns the canonical `true`.
    run_test_with_prelude(
        r#"
            s = S.new(x: 7)
            [S.keyword_init?, s.x]
            "#,
        r#"
            S = Struct.new(:x, keyword_init: 1)
            "#,
    );
}

#[test]
fn struct_init_keyword_init_false_behaves_positional() {
    // keyword_init: false reverts to positional semantics.
    run_test_with_prelude(
        r#"
            s = S.new("elefant", 4)
            [S.keyword_init?, s.name, s.legs]
            "#,
        r#"
            S = Struct.new(:name, :legs, keyword_init: false)
            "#,
    );
}

#[test]
fn struct_init_keyword_init_true_unknown_keys_raises() {
    // `unknown keywords: foo` for any kwarg key not in members.
    run_test_error(
        r#"
            S = Struct.new(:name, :legs, keyword_init: true)
            S.new(name: "elefant", legs: 4, foo: "bar")
            "#,
    );
}

#[test]
fn struct_init_keyword_init_true_positional_raises() {
    // keyword_init: true rejects positional-only calls.
    run_test_error(
        r#"
            S = Struct.new(:name, :legs, keyword_init: true)
            S.new("elefant", 4)
            "#,
    );
}

#[test]
fn struct_init_keyword_init_true_single_non_hash_raises() {
    // keyword_init: true rejects a single non-Hash positional.
    run_test_error(
        r#"
            S = Struct.new(:name, :legs, keyword_init: true)
            S.new("elefant")
            "#,
    );
}

#[test]
fn struct_init_keyword_init_true_pos_plus_kwargs_raises() {
    // keyword_init: true rejects mixing positional + kwargs, even when
    // kwargs alone would have been valid.
    run_test_error(
        r#"
            S = Struct.new(:name, :legs, keyword_init: true)
            S.new("elefant", legs: 4)
            "#,
    );
}

#[test]
fn struct_init_pos_plus_kwargs_overflow_raises() {
    // `pos + kwargs-as-hash` total exceeds members -> ArgumentError.
    // (`type.new("a", "b", c: "c")` for a 2-member struct: 2 positionals
    // + 1 trailing kwargs Hash = 3 effective args.)
    run_test_error(
        r#"
            S = Struct.new(:a, :b)
            S.new("a", "b", c: "c")
            "#,
    );
}

#[test]
fn struct_members_via_anonymous_subclass() {
    // Regression: `Class.new(SomeStruct)` stores `/members` on the
    // ancestor; class- and instance-level `members` must walk the
    // superclass chain instead of panicking on a missing ivar.
    run_test_with_prelude(r#"Class.new(S).members"#, r#"S = Struct.new(:a, :b)"#);
    run_test_with_prelude(
        r#"Class.new(S).new(1, 2).members"#,
        r#"S = Struct.new(:a, :b)"#,
    );
    run_test_with_prelude(r#"Class.new(D).members"#, r#"D = Data.define(:x, :y)"#);
    run_test_with_prelude(
        r#"Class.new(D).new(1, 2).members"#,
        r#"D = Data.define(:x, :y)"#,
    );
}

#[test]
fn data_define_and_inspect() {
    run_tests(&[
        // String / mixed members are coerced to symbols.
        r#"Data.define("title", :year, "genre").members"#,
        r#"Data.define.members"#,
        // Anonymous instance rendering.
        r#"Data.define(:a).new("").inspect"#,
    ]);
    // Named-Data tests assign to a constant; run them through a prelude so
    // the `Data.define` happens once instead of on every warmup iteration
    // (which would emit "already initialized constant M" warnings).
    let prelude = r#"M = Data.define(:amount, :unit)"#;
    // Instances render as `#<data ...>` (named and anonymous),
    // reusing Struct's name/anonymity handling.
    run_test_with_prelude(r#"M.new(42, "km").inspect"#, prelude);
    run_test_with_prelude(r#"M.new(42, "km").to_s"#, prelude);
    // #with returns an updated copy and is frozen.
    run_test_with_prelude(r#"m = M.new(42, "km"); m.with(amount: 4).to_h"#, prelude);
    run_test_with_prelude(r#"m = M.new(42, "km"); m.with.equal?(m)"#, prelude);
    run_test_with_prelude(r#"M.new(1, "m").with("amount" => 9).to_h"#, prelude);
    run_test_with_prelude(r#"M.new(1, "m").with(amount: 9).frozen?"#, prelude);
}

#[test]
fn data_initialize_keywords() {
    let prelude = r#"M = Data.define(:amount, :unit)"#;
    // Positional, keyword, String-keyword, and `[]` construction.
    run_test_with_prelude(r#"M.new(42, "km").to_h"#, prelude);
    run_test_with_prelude(r#"M.new(amount: 42, unit: "km").to_h"#, prelude);
    run_test_with_prelude(r#"M.new("amount" => 42, "unit" => "km").to_h"#, prelude);
    run_test_with_prelude(r#"M[42, "km"].to_h"#, prelude);
    run_test_with_prelude(r#"M.new(42, "km", **{}).to_h"#, prelude);
    run_test_with_prelude(r#"M.new(42, "km").frozen?"#, prelude);
    // A String and Symbol key for the same member: the last wins.
    run_test_with_prelude(
        r#"M.new("amount" => 1, amount: 9, unit: "m").amount"#,
        prelude,
    );
    // An overridden initialize is called with keyword arguments even
    // for positional construction, and can `super`.
    run_test(
        r#"
            D = Data.define(:a, :b) do
              def initialize(*rest, **kw); super; $log = [rest, kw]; end
            end
            D.new(1, 2)
            $log
            "#,
    );
    // deconstruct_keys with Symbol / String / nil keys.
    run_test_with_prelude(r#"M.new(1, "m").deconstruct_keys([:amount])"#, prelude);
    run_test_with_prelude(r#"M.new(1, "m").deconstruct_keys(["amount"])"#, prelude);
    run_test_with_prelude(r#"M.new(1, "m").deconstruct_keys(nil)"#, prelude);
    run_test_with_prelude(
        r#"M.new(1, "m").deconstruct_keys([:amount, :x, :unit])"#,
        prelude,
    );
    // Argument-validation errors.
    run_test_with_prelude(
        r#"begin; M.new; rescue ArgumentError => e; e.message; end"#,
        prelude,
    );
    run_test_with_prelude(
        r#"begin; M.new(unit: "km"); rescue ArgumentError => e; e.message; end"#,
        prelude,
    );
    run_test_with_prelude(
        r#"begin; M.new(amount: 1, unit: "m", system: "x"); rescue ArgumentError => e; e.message; end"#,
        prelude,
    );
}

#[test]
fn nested_struct_and_data_inspect() {
    // A Struct / Data reached from inside another object's inspect
    // used to fall back to the default `#<S:0x…>`: the Rust-level
    // inspect had no case for them, and only the `#inspect` builtins
    // (which Ruby dispatch reaches) knew how to render one. A
    // Struct nested in a Data additionally *hung* — the ancestor
    // walk that told Data from Struct re-looked each step up by id
    // and spun on the iclass `Struct`'s `include Enumerable` leaves
    // in the chain.
    let prelude = r#"
            S = Struct.new(:b)
            T = Struct.new(:c)
            D = Data.define(:a)
            E = Data.define(:e)
        "#;
    run_test_with_prelude(
        r#"
            r = []
            r << S.new(T.new(1)).inspect
            r << S.new(D.new(2)).inspect
            r << D.new(S.new(3)).inspect
            r << D.new(E.new(4)).inspect
            r << [S.new(T.new(1))].inspect
            r << ({ k: S.new(1) }).inspect
            # Self-reference: CRuby's `#<struct S:...>`, not an endless walk.
            s = S.new(nil); s.b = s
            r << s.inspect
            # An anonymous class drops the label entirely.
            r << Class.new(S).new(5).inspect
            r
            "#,
        prelude,
    );
}

#[test]
fn extended_struct_equality_and_label() {
    // `#==` / `#eql?` / `#hash` / `#inspect` key on the *real*
    // class, as CRuby's `rb_obj_class` / `rb_class_real` do. They
    // used the receiver's own class, which for an `extend`ed object
    // is a singleton: two otherwise-identical extended structs
    // compared unequal and hashed apart, and one rendered as
    // `#<struct a=1>` with its class label dropped.
    let prelude = r#"
            module ExtMeths; end
            ES = Struct.new(:a, :b)
            ED = Data.define(:x)
        "#;
    run_test_with_prelude(
        r#"
            o1 = ES.new(1, 2).extend(ExtMeths)
            o2 = ES.new(1, 2).extend(ExtMeths)
            [
              o1 == o2, o1.eql?(o2), o1.hash == o2.hash, o1 != o2,
              o1.inspect, o1 == ES.new(1, 2),
              ED.new(1) == ED.new(1), ED.new(1).inspect,
            ]
            "#,
        prelude,
    );
}
#[test]
fn struct_members_returns_a_copy() {
    // `members` hands out a copy: mutating it changes neither the
    // class's members nor the size of its instances.
    run_test_with_prelude(
        r#"
            s = S.new(1, 2)
            m = s.members
            m << :z
            c = S.members
            c << :w
            [S.members, s.members, s.size, s.length, s.to_a, s.to_h, s[:b], s.each_pair.to_a]
            "#,
        r#"
            S = Struct.new(:a, :b)
            "#,
    );
}

#[test]
fn struct_eq_hash_immediate_members() {
    // All-immediate members take the unguarded path of `==` / `!=` /
    // `eql?` / `hash`; mixed and self-referencing ones keep the guard.
    run_test_with_prelude(
        r#"
            n = Float::NAN
            a = S.new(1, nil); a.b = a
            b = S.new(1, nil); b.b = b
            o = Object.new
            def o.==(x) = false
            [
              S.new(1, :a) == S.new(1, :a), S.new(1, :a) != S.new(1, :b),
              S.new(1, 2) == S.new(1, 2.0), S.new(1, 2).eql?(S.new(1, 2.0)),
              S.new(1.5, nil).eql?(S.new(1.5, nil)), S.new(1, 2) == S.new(1, :x),
              S.new(n, 1) == S.new(n, 1), S.new(n, 1) != S.new(n, 1),
              S.new(o, 1) == S.new(o, 1), S.new(o, 1) != S.new(o, 1),
              a == b, a != b, a.eql?(b), a.hash == b.hash,
              S.new(:k, true).hash == S.new(:k, true).hash,
              S.new(1, 2).hash == S.new(2, 1).hash,
              { S.new(1, 2) => :v }[S.new(1, 2)],
            ]
            "#,
        r#"
            S = Struct.new(:a, :b)
            "#,
    );
}

#[test]
fn struct_eq_redefined_integer_eq() {
    // With a basic operator redefined the guarded path runs and the
    // redefinition is honoured.
    run_test_once(
        r#"
            S = Struct.new(:a, :b)
            r = [S.new(1, 2) == S.new(1, 3)]
            class Integer
              def ==(o) = true
            end
            r << (S.new(1, 2) == S.new(1, 3)) << (S.new(1, 2) != S.new(1, 3))
            r
            "#,
    );
}

#[test]
fn data_new_takes_up_to_member_count_positionals() {
    // `rb_data_s_new`: fewer positionals than members fill the leading
    // members and leave the rest to `initialize` (#2511).
    run_test_with_prelude(
        r#"
        [
          D.new(1, 2), D[1, 2, 4],
          (E.new(1) rescue $!.message),
          (E.new(1, 2, 3) rescue $!.message),
          (E.new(1, b: 2) rescue $!.message),
          (F.new(1) rescue $!.message),
          (E.new(**{}) rescue $!.message),
        ].map(&:to_s)
        "#,
        r#"
        D = Data.define(:a, :b, :c) do
          def initialize(a:, b:, c: 3) = super
        end
        E = Data.define(:a, :b)
        F = Data.define
        "#,
    );
}

// ----- `keyword_init:` in the subclasses of a `Struct.new` class (#2844) -----

#[test]
fn struct_keyword_init_is_inherited() {
    // CRuby's `struct_ivar_get` looks the setting up through the
    // superclass chain, as it does the members.
    run_test_with_prelude(
        r#"
            t = ->(&b) { begin; b.call.to_a; rescue ArgumentError => e; e.message; end }
            anon = Class.new(Kw2)
            [
              [Kw, Kw2, Kw3, Kf, Kf2, Kn, Kn2, P, P2, K1, anon].map(&:keyword_init?),
              t.() { Kw2.new(1) }, t.() { Kw3.new(a: 1) }, t.() { Kw3.new(1, 2) },
              t.() { Kw2.new({a: 1}) }, t.() { Kw2.new(b: 1) }, t.() { Kw2.new },
              t.() { Kw2[a: 1] }, t.() { Kw2[1] }, t.() { anon.new(1) }, t.() { anon.new(a: 2) },
              t.() { Kw4.new(a: 1) }, t.() { Kw4.new(1) },
              t.() { Kn2.new(a: 1) }, t.() { Kn2.new(1) }, t.() { P2.new(a: 1) },
              [Kw2.members, Kw3.members],
            ]
            "#,
        r#"
            Kw = Struct.new(:a, keyword_init: true)
            class Kw2 < Kw; end
            class Kw3 < Kw2; end
            class Kw4 < Kw; def initialize(*); super; @z = 1; end; end
            Kf = Struct.new(:a, keyword_init: false)
            class Kf2 < Kf; end
            Kn = Struct.new(:a, keyword_init: nil)
            class Kn2 < Kn; end
            P = Struct.new(:a)
            class P2 < P; end
            K1 = Struct.new(:a, keyword_init: 1)
            "#,
    );
}

#[test]
fn struct_keyword_init_false_keeps_keywords_positional() {
    // `keyword_init: false`: keywords are never the members, only one
    // more positional Hash (`nil`, the default, takes them as members
    // when there is no positional argument).
    run_test_with_prelude(
        r#"
            t = ->(&b) { begin; b.call.to_a; rescue ArgumentError => e; e.message; end }
            [
              t.() { Kf.new(a: 1) }, t.() { Kf.new(1, b: 2) }, t.() { Kf.new(1, 2, c: 3) },
              t.() { Kf.new(**{}) }, t.() { Kf.new("x" => 1) }, t.() { Kf.new({a: 1}) },
              t.() { Kf[a: 1] }, t.() { Kf.new(a: 1, b: 2, c: 3) },
              t.() { Kf2.new(a: 1) }, t.() { Kf2.new(1, b: 2) },
              t.() { One.new(1, a: 2) }, t.() { One.new(z: 2) },
              t.() { Kn.new(a: 1) }, t.() { Kn.new(1, b: 2) },
            ]
            "#,
        r#"
            Kf = Struct.new(:a, :b, keyword_init: false)
            class Kf2 < Kf; end
            One = Struct.new(:a, keyword_init: false)
            Kn = Struct.new(:a, :b, keyword_init: nil)
            "#,
    );
}

#[test]
fn struct_class_inspect_says_keyword_init() {
    // `rb_struct_s_inspect`: the name, and `(keyword_init: true)` for a
    // class built by keyword. `to_s` and `name` stay plain.
    run_test_with_prelude(
        r#"
            anon = Class.new(Kw2)
            [
              [Kw, Kw2, Kf, Kf2, Kn, P, K1, M::S, M::S2, Struct::KwNamed2844].map(&:inspect),
              [Kw, Kw2, M::S2].map(&:to_s), [Kw, Kw2, M::S2].map(&:name),
              anon.inspect.sub(/0x\h+/, "XX"), anon.to_s.sub(/0x\h+/, "XX"),
              Struct.new(:a, keyword_init: true).inspect.sub(/0x\h+/, "XX"),
              Class.new(P).inspect.sub(/0x\h+/, "XX"),
              Kw.inspect.encoding.to_s, Kw.inspect.frozen?, "s: #{Kw}", [Kw].inspect,
              Custom.inspect, Custom.keyword_init?, Named.inspect,
              [Kw2, Kf2, P].map { |c| c.singleton_methods.sort },
            ]
            "#,
        r#"
            Kw = Struct.new(:a, keyword_init: true)
            class Kw2 < Kw; end
            Kf = Struct.new(:a, keyword_init: false)
            class Kf2 < Kf; end
            Kn = Struct.new(:a, keyword_init: nil)
            P = Struct.new(:a)
            K1 = Struct.new(:a, keyword_init: 1)
            module M; S = Struct.new(:a, keyword_init: true); class S2 < S; end; end
            Struct.new("KwNamed2844", :a, keyword_init: true)
            class Custom < Kw; def self.inspect = "custom"; end
            class Named < Kw; def self.to_s = "tos"; def self.name = "nm"; end
            "#,
    );
}

#[test]
fn struct_keyword_init_subclass_in_compiled_code() {
    // The JIT fills a struct's slots from positionals without a call to
    // `initialize`, unless the class is built by keyword: a subclass is.
    run_test_with_prelude(
        r#"
            res = []
            r = nil
            300.times { r = mk(Kw2, a: 5).to_a }
            res << r
            300.times { r = (mkp(Kw2, 5) rescue $!.message) }
            res << r
            300.times { r = mkp(Kf2, {a: 5}).to_a }
            res << r
            300.times { r = mkp(P2, 7).to_a }
            res << r
            res
            "#,
        r#"
            Kw = Struct.new(:a, keyword_init: true)
            class Kw2 < Kw; end
            Kf = Struct.new(:a, keyword_init: false)
            class Kf2 < Kf; end
            P = Struct.new(:a)
            class P2 < P; end
            def mk(c, **kw) = c.new(**kw)
            def mkp(c, x) = c.new(x)
            "#,
    );
}

/// `Struct.new(..)#initialize` with keywords goes by `struct_member_pos`:
/// a String names a member as its Symbol does, an Integer is a position,
/// and what is none of these is an unknown keyword (#3093).
#[test]
fn struct_new_with_keys_that_are_not_symbols() {
    run_test_with_prelude(
        r##"
        [S, T, F].map { |c| KEYS.map { |k| [m{c.new(**k).to_a}, m{c.new(k).to_a}, m{c[**k].to_a}] } } +
        [m{S.new(1, "a"=>1)}, m{T.new(1, "b"=>1)}, m{T.new(1, 2, "b"=>1)},
         m{ s = S.new(a: 1); s.send(:initialize, "b"=>3); s.to_a },
         m{ s = T.new(1, 2); s.send(:initialize, "b"=>3); s.to_a },
         m{ s = S.new(a: 1, b: 2); s.send(:initialize, c: 3); s.to_a },
         m{S2.new("x"=>1).to_a}, m{S2.new("y"=>1).to_a}]
        "##,
        r##"
        def m
          yield.inspect
        rescue Exception => e
          "#{e.class}: #{e.message}"
        end
        S = Struct.new(:a, :b, keyword_init: true)
        T = Struct.new(:a, :b)
        F = Struct.new(:a, :b, keyword_init: false)
        class S2 < Struct.new(:x, keyword_init: true); def initialize(**k) = super; end
        class KS; def to_str = "a"; def inspect = "KS"; end
        class KI; def inspect = "I!"; def to_s = "S!"; end
        KEYS = [{"a"=>1}, {"b"=>1, :a=>2}, {"c"=>1}, {1=>1}, {0=>7}, {-1=>7}, {2=>1}, {-5=>1}, {1.5=>1},
                {nil=>1}, {KS.new=>1}, {KI.new=>1}, {a: 1, "a"=>2}, {"a"=>2, a: 1},
                {c: 1, "d"=>2, 3=>4, KI.new=>5}, {"é"=>1}, {[1]=>2}, {}, {"a"=>1, "z"=>2},
                {a: 1, "z z": 3}, {"0"=>1}, {"é".encode("EUC-JP")=>1}, {a: 1, 5=>2, b: 3}, {2**70=>1}]
        "##,
    );
}
