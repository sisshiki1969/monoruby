use crate::tests::*;

#[test]
fn set_basic() {
    run_tests(&[
        "Set.new.class.to_s",
        "Set[1, 2, 3].size",
        "Set[1, 2, 3].include?(2)",
        "Set[1, 2, 3].include?(4)",
        "Set.new.empty?",
        "Set[1].empty?",
        "s = Set.new; s << 1; s << 2; s << 1; s.size",
        "s = Set[1, 2]; s.add?(3).equal?(s)",
        "s = Set[1, 2]; s.add?(1).nil?",
        "s = Set[1, 2, 3]; s.delete(2); s.include?(2)",
        "s = Set[1, 2]; s.delete?(2).equal?(s)",
        "s = Set[1, 2]; s.delete?(3).nil?",
        "(Set[1, 2, 3] & Set[2, 3, 4]).to_a.sort",
        "(Set[1, 2, 3] | Set[2, 3, 4]).to_a.sort",
        "(Set[1, 2, 3] - Set[2, 3, 4]).to_a.sort",
        "(Set[1, 2, 3] ^ Set[2, 3, 4]).to_a.sort",
        "Set[1, 2] == Set[2, 1]",
        "Set[1, 2] == Set[1, 2, 3]",
        "Set[1, 2].subset?(Set[1, 2, 3])",
        "Set[1, 2, 3].superset?(Set[1, 2])",
        "Set[1, 2].proper_subset?(Set[1, 2, 3])",
        "Set[1, 2].proper_subset?(Set[1, 2])",
        "Set[1, 2].disjoint?(Set[3, 4])",
        "Set[1, 2].disjoint?(Set[2, 3])",
        "Set[1, 2].intersect?(Set[2, 3])",
        "Set[1, 2].intersect?(Set[3, 4])",
        "a = []; Set[3, 1, 2].each {|x| a << x}; a.sort",
        "Set[3, 1, 2].to_a.sort",
        "Set[].to_s",
    ]);
}

#[test]
fn set_inspect_recursive() {
    run_test_no_result_check(
        r#"
            s1 = Set[]
            s2 = Set[s1]
            s1 << s2
            s1.inspect.include?("Set[...]")
            "#,
    );
}

#[test]
fn set_merge() {
    run_tests(&[
        "s = Set[1]; s.merge([2, 3]); s.to_a.sort",
        "Set.new([1, 2, 3]).to_a.sort",
        "Set.new([1, 2, 3]) {|x| x * 2}.to_a.sort",
        "Set[1, 2] <=> Set[1, 2]",
        "Set[1, 2] <=> Set[1, 2, 3]",
        "Set[1, 2, 3] <=> Set[1, 2]",
        "(Set[1, 2] <=> Set[3, 4]).nil?",
        "s = Set[1, 2]; t = s.dup; t << 3; [s.size, t.size]",
        "s = Set[1, 2, 3]; s.clear; s.size",
        "s = Set[1, 2, 3]; s.clear; s.empty?",
        "s = Set[1, 2, 3]; s.clear.equal?(s)",
        "s = Set[1, 2]; s.to_set.equal?(s)",
        "Set[1, 2, 3].to_set.to_a.sort",
        "s = Set[1, 2, 3, 4]; s.subtract([2, 4]); s.to_a.sort",
        "s = Set[1, 2, 3]; s.subtract(Set[3, 4]); s.to_a.sort",
        "s = Set[1, 2]; s.subtract([]).to_a.sort",
        "s = Set[1, 2]; s.subtract([1, 2]); s.size",
        "s = Set[1, 2, 3]; s.replace([4, 5]); s.to_a.sort",
        "s = Set[1, 2]; s.replace(Set[3, 4, 5]); s.to_a.sort",
        "s = Set[1, 2]; s.replace([]).size",
        "s = Set[1, 2]; s.replace([1, 2]).equal?(s)",
        "Set[1, 2, 3].proper_superset?(Set[1, 2])",
        "Set[1, 2].proper_superset?(Set[1, 2])",
        "Set[1, 2].proper_superset?(Set[1, 2, 3])",
        "Set[1, 2, 3] > Set[1, 2]",
        "Set[1, 2] > Set[1, 2]",
        "s = Set[1, 2, 3, 4, 5]; s.delete_if {|x| x % 2 == 0}; s.to_a.sort",
        "s = Set[1, 2, 3]; s.delete_if {|x| false}; s.to_a.sort",
        "s = Set[1, 2, 3]; s.delete_if {|x| true}; s.size",
        "s = Set[1, 2, 3]; s.delete_if {|x| x > 1}.equal?(s)",
        "s = Set[1, 2, 3, 4, 5]; s.keep_if {|x| x.odd?}; s.to_a.sort",
        "s = Set[1, 2, 3]; s.keep_if {|x| true}; s.to_a.sort",
        "s = Set[1, 2, 3]; s.keep_if {|x| false}; s.size",
        "s = Set[1, 2, 3]; s.keep_if {|x| x < 3}.equal?(s)",
        "s = Set[1, 2, 3, 4]; s.select! {|x| x.even?}; s.to_a.sort",
        "s = Set[1, 2, 3, 4]; s.reject! {|x| x.even?}; s.to_a.sort",
        "s = Set[2, 4]; s.select! {|x| x.even?}.nil?",
        "s = Set[1, 2, 3]; s.collect! {|x| x * 2}; s.to_a.sort",
        "Set[Set[1, 2], Set[3, 4], 5].flatten.to_a.sort",
        "s = Set[Set[1, 2], Set[3, 4], 5]; s.flatten!; s.to_a.sort",
        "s = Set[Set[1, 2], Set[3, 4], 5]; s.flatten!.equal?(s)",
        "s = Set[1, 2, 3]; s.flatten!.nil?",
        "Set[Set[Set[1]], 2].flatten.to_a.sort",
    ]);
}

#[test]
fn set_flatten_recursive() {
    run_test_error("s = Set.new; s << s; s.flatten");
}

#[test]
fn set_flatten_bang_recursive() {
    run_test_error("s = Set.new; s << s; s.flatten!");
}

/// `Set#intersect?` hands a Set to this private native and nothing else
/// (`builtins/set.rb`); the native reads its argument as a Set's table,
/// so it refuses anything else itself.
#[test]
fn set_intersect_native_refuses_a_non_set() {
    run_test_error("Set[1, 2].__send__(:__intersect_set?, [1, 2])");
    run_test_error(
        r#"
        class SetLike
          def is_a?(c) = c == Set || super
        end
        Set[1, 2].__send__(:__intersect_set?, SetLike.new)
        "#,
    );
}

#[test]
fn set_case_equality() {
    run_tests(&[
        "Set[1, 2, 3] === 2",
        "Set[1, 2, 3] === 4",
        "Set[1, 2, 3].join(', ')",
        "Set[1,2,3,4,5].classify {|x| x % 2}.map {|k,v| [k, v.to_a.sort]}.sort",
        "Set[1,2,3,4,5].divide {|x| x % 2}.map {|s| s.to_a.sort}.sort",
        "s = Set[1, 2, 3]; s.reset.to_a.sort",
        // Two sets with same elements
        "Set[1, 2] == Set[1, 2]",
        "Set[1, 2] == Set[2, 1]",
        "Set[1, 2] == Set[1, 3]",
    ]);
}

#[test]
fn set_frozen_mutations_raise() {
    for op in [
        "s << 9",
        "s.add(9)",
        "s.add?(9)",
        "s.add?(1)",
        "s.delete(9)",
        "s.delete(1)",
        "s.delete?(9)",
        "s.delete?(1)",
        "s.clear",
        "s.merge([9])",
        "s.merge([])",
        "s.subtract([9])",
        "s.subtract([])",
        "s.replace([9])",
        "s.replace([])",
        "s.delete_if {|x| false}",
        "s.keep_if {|x| true}",
        "s.select! {|x| true}",
        "s.reject! {|x| false}",
        "s.collect! {|x| x}",
    ] {
        run_test_error(&format!("s = Set[1, 2, 3].freeze; {op}"));
    }
}

#[test]
fn set_frozen_flatten_bang() {
    // Flat frozen set: flatten! returns nil without raising.
    run_test("Set[1, 2, 3].freeze.flatten!.inspect");
    // Nested frozen set: flatten! raises FrozenError.
    run_test_error("Set[Set[1, 2]].freeze.flatten!");
}

#[test]
fn set_frozen_block_no_block_returns_enumerator() {
    run_tests(&[
        // Without a block, these return an enumerator even on frozen sets.
        "Set[1, 2, 3].freeze.delete_if.class.to_s",
        "Set[1, 2, 3].freeze.keep_if.class.to_s",
        "Set[1, 2, 3].freeze.select!.class.to_s",
        "Set[1, 2, 3].freeze.reject!.class.to_s",
        "Set[1, 2, 3].freeze.collect!.class.to_s",
        // Symmetric relation: elements within abs-difference of 1 group together.
        "Set[1, 3, 4, 6, 9, 10, 11].divide {|x, y| (x - y).abs == 1 }\
             .map {|s| s.to_a.sort }.sort",
        // SCC with a symmetric relation: (a+b).even? on {1,2,3,4} groups
        // odd {1,3} and even {2,4}.
        "Set[1, 2, 3, 4].divide {|a, b| (a + b).even? }\
             .map {|s| s.to_a.sort }.sort",
        "Set.private_instance_methods(false).include?(:initialize)",
    ]);
}

#[test]
fn set_initialize_uses_each_entry_when_available() {
    // If the argument responds to #each_entry, Set.new uses it
    // (rather than #each or #to_a).
    run_test_with_prelude(
        "$trace = []; s = Set.new(E.new([10, 20, 30])); [$trace.sort, s.to_a.sort]",
        r#"
            class E
              def initialize(a); @a = a; end
              def each_entry; @a.each { |x| $trace << x; yield x }; end
              def each; raise "should not be called"; end
            end
            "#,
    );
}

#[test]
fn set_initialize_falls_back_to_each() {
    run_test_with_prelude(
        "s = Set.new(E.new([1, 2, 2, 3])); s.to_a.sort",
        r#"
            class E
              def initialize(a); @a = a; end
              def each; @a.each { |x| yield x }; end
            end
            "#,
    );
}

#[test]
fn set_initialize_non_enumerable_raises() {
    run_test_error("Set.new(42)");
}

#[test]
fn set_inspect_to_s_alias_equal_method() {
    run_tests(&[
        // Both names resolve to the same underlying Method.
        "Set.instance_method(:to_s) == Set.instance_method(:inspect)",
        "Set[].method(:to_s) == Set[].method(:inspect)",
        // Set#=== is an alias for #include? / #member?.
        "Set.instance_method(:===) == Set.instance_method(:include?)",
        "Set.instance_method(:===) == Set.instance_method(:member?)",
    ]);
}

#[test]
fn set_iteration_mutation_raises() {
    // Adding a new element during iteration should raise RuntimeError.
    run_test_error("s = Set[:a, :b, :c]; s.each { |x| s << :new if x == :a }");
    // merge during iteration raises.
    run_test_error("s = Set[1]; s.each { s.merge([99]) }");
    // replace during iteration raises (clear inside).
    run_test_error("s = Set[1, 2]; s.each { s.replace([9]) }");
}

// Issue #2636: what a Set raises when it is changed under a walk of
// itself is worded for a Set (CRuby's set.c), not for the Hash that holds
// its members here.
#[test]
fn set_add_during_iteration_message() {
    run_test(
        r##"
    res = []
    t = ->(&b) { begin; b.call; res << :ok; rescue => e; res << [e.class, e.message]; end }
    # a new member, through every walk
    t.() { s = Set[1, 2]; s.each { s << 99 } }
    t.() { s = Set[1, 2]; s.each { s.add(99) } }
    t.() { s = Set[1, 2]; s.each { s.add?(99) } }
    t.() { s = Set[1, 2]; s.select! { s << 98; true } }
    t.() { s = Set[1, 2]; s.reject! { s << 98; false } }
    t.() { s = Set[1, 2]; s.keep_if { s << 98; true } }
    t.() { s = Set[1, 2]; s.delete_if { s << 98; false } }
    t.() { s = Set[1, 2]; s.map! { |x| s << 98; x } }
    t.() { s = Set[1, 2]; s.map { |x| s << 97; x } }
    t.() { s = Set[1, 2]; s.classify { |x| s << 97; x } }
    t.() { s = Set[1, 2]; e = s.each; e.next; s << 97 }
    t.() { s = Set["a"]; s.each { s << "b" } }
    t.() { s = Set["a"].compare_by_identity; s.each { s << "a".dup } }
    t.() { s = Set.new(1..100); s.each { s << 1000 } }
    # a member it has is no change
    t.() { s = Set[1, 2]; s.each { s << 1 }; res << s.to_a }
    t.() { s = Set[1, 2]; s.each { res << s.add?(1) } }
    t.() { s = Set.new(1..100); s.each { s << 50 }; res << s.size }
    # frozenness is reported first
    t.() { s = Set[1, 2].freeze; s.each { s << 99 } }
    t.() { s = Set[1, 2].freeze; s.each { s.add?(1) } }
    # a Hash keeps its own wording
    t.() { h = {1 => 1}; h.each { h[5] = 1 } }
    res
    "##,
    );
}

#[test]
fn set_add_during_iteration_hashes_as_cruby() {
    // Under a walk, a member is hashed once by `add` / `add?`, as it is
    // by `add` outside one.
    run_test(
        r##"
    class K2636
      attr_reader :n
      def initialize(n) = @n = n
      def hash = ($h2636 << @n; @n.hash)
      def eql?(o) = ($e2636 << @n; @n == o.n)
    end
    $h2636 = []; $e2636 = []
    res = []
    s = Set[K2636.new(1)]
    c = ->(&b) { $h2636.clear; $e2636.clear; (b.call rescue res << $!.message); res << [$h2636.dup, $e2636.dup] }
    c.() { s.each { s << K2636.new(3) } }
    c.() { s.each { s << K2636.new(1) } }
    c.() { s.each { s.add?(K2636.new(3)) } }
    c.() { s.each { res << s.add?(K2636.new(1)) } }
    c.() { s << K2636.new(1) }
    c.() { res << s.add?(K2636.new(1)) }
    c.() { s << K2636.new(5) }
    c.() { s.merge([K2636.new(5), K2636.new(6)]) }
    res << s.size
    "##,
    );
}

#[test]
fn set_merge_and_replace_during_iteration_message() {
    run_test(
        r##"
    res = []
    t = ->(&b) { begin; b.call; res << :ok; rescue => e; res << [e.class, e.message]; end }
    # merge refuses whatever it is given
    t.() { s = Set[1, 2]; s.each { s.merge([99]) } }
    t.() { s = Set[1, 2]; s.each { s.merge([1, 2]) } }
    t.() { s = Set[1, 2]; s.each { s.merge(Set[99]) } }
    t.() { s = Set[1, 2]; s.each { s.merge } }
    t.() { s = Set[1, 2]; s.each { s.merge(3) } }
    t.() { s = Set[1, 2].freeze; s.each { s.merge([3]) } }
    t.() { Set[1, 2].merge(3) }
    # the methods that rebuild the set
    t.() { s = Set[1, 2]; s.each { s.replace([9]) } }
    t.() { s = Set[1, 2]; s.each { s.replace([1, 2]) } }
    t.() { s = Set[1, 2]; s.each { s.replace(Set[1, 2]) } }
    t.() { s = Set[1, 2]; s.each { s.replace(3) } }
    t.() { s = Set[1, 2].freeze; s.each { s.replace([3]) } }
    t.() { s = Set[1, 2]; s.each { s.replace(s) }; res << s.to_a }
    t.() { s = Set[1, 2]; res << s.replace(s).equal?(s) << s.to_a }
    n = 0
    t.() { s = Set[1, 2]; s.each { s.map! { |x| n += 1; x + 10 } } }
    res << n
    t.() { s = Set[1, 2]; s.each { s.collect! { |x| x } } }
    t.() { s = Set[1, 2].freeze; s.each { s.map! { 1 } } }
    t.() { s = Set[1, Set[2]]; s.each { s.flatten! } }
    t.() { s = Set[1, 2]; s.each { res << s.flatten! } }
    t.() { s = Set[1, 2]; s.each { s.send(:initialize_copy, Set[5]) } }
    # compare_by_identity: refused unless the set already compares so
    t.() { s = Set[1, 2]; s.each { s.compare_by_identity } }
    t.() { s = Set[1, 2].compare_by_identity; s.each { s.compare_by_identity } }
    t.() { s = Set[1, 2].freeze; s.each { s.compare_by_identity } }
    t.() { s = Set[1, 2].compare_by_identity.freeze; res << s.compare_by_identity.equal?(s) }
    # what stays allowed
    t.() { s = Set[1, 2]; s.each { s.clear }; res << s.to_a }
    t.() { s = Set[1, 2]; s.each { s.delete(1) }; res << s.to_a }
    t.() { s = Set[1, 2]; s.each { s.subtract([1]) }; res << s.to_a }
    t.() { s = Set[1, 2]; s.each { s.select! { |x| x == 1 } }; res << s.to_a }
    t.() { s = Set[1, 2]; s.each { res << (s | [5]).to_a << (s ^ [5]).to_a } }
    res
    "##,
    );
}

#[test]
fn set_misc() {
    run_tests(&[
        // Removing an element during iteration is permitted (CRuby-compatible).
        "s = Set[1, 2, 3]; s.each { |x| s.delete(x) if x == 2 }; s.to_a.sort",
        // Same content → same hash, regardless of insertion order.
        "Set[].hash == Set[].hash",
        "Set[1, 2, 3].hash == Set[1, 2, 3].hash",
        "Set[:a, \"b\", \"c\"].hash == Set[\"c\", \"b\", :a].hash",
        "Set[].hash != Set[1, 2, 3].hash",
        // select!/reject! without a block return an Enumerator whose #each
        // drives the backing method; the user block's truthiness must reach
        // the filter logic.
        "s = Set[\"one\", \"two\", \"three\"]; \
             s.select!.each { |x| x.size != 3 }; s.to_a",
        "s = Set[\"one\", \"two\", \"three\"]; \
             s.reject!.each { |x| x.size == 3 }; s.to_a",
        r#"Set.new.compare_by_identity?"#,
        r#"(s=Set.new; s.compare_by_identity.equal?(s))"#,
        r#"(s=Set.new; s.compare_by_identity; s.compare_by_identity?)"#,
        // distinct equal-value String objects are kept apart.
        r#"(a="x"; b="x"; s=Set.new; s.compare_by_identity; s.merge([a,a,b]); s.size)"#,
        // member? becomes identity-based.
        r#"(e=[1]; s=Set.new; s<<e; before=s.member?(e.dup); s.compare_by_identity; [before, s.member?(e.dup), s.member?(e)])"#,
        // a compare_by_identity set is never == a normal one.
        r#"(Set[1,2].compare_by_identity == Set[1,2])"#,
        r#"(a=Set[1,2]; a.compare_by_identity; b=Set[1,2]; b.compare_by_identity; a==b)"#,
        // persists across dup / clone.
        r#"(s=Set.new; s.compare_by_identity; [s.dup.compare_by_identity?, s.clone.compare_by_identity?])"#,
        r#"(s=Set.new; s.compare_by_identity?)"#,
    ]);
}

/// Which Set operations carry the `compare_by_identity` flag over to
/// their result. Since CRuby 4.0.9 (the pin) every set derived from
/// `self` compares the way `self` does: `|` / `-` / `^` duplicate
/// `self`, and `&`, `flatten`, `map!`, the subsets of `classify` /
/// `divide` allocate a fresh Set of `self`'s class and switch it to
/// identity comparison first (4.0.6 built those four plain, so they
/// dropped the flag). The in-place `map!` / `flatten!` / `replace`
/// swap in a freshly built hash and take *its* flag — which is how
/// `replace` can turn identity comparison off.
#[test]
fn compare_by_identity_propagation() {
    run_tests(&[
        // Binary operators: all four retain.
        r#"(s=Set[1,2,3,4].compare_by_identity; [(s|Set[3,4,5]).compare_by_identity?,
                (s-Set[3,4]).compare_by_identity?, (s^Set[3,4,5]).compare_by_identity?,
                (s&Set[3,4]).compare_by_identity?])"#,
        // ... and their element comparison follows `self`, so two equal
        // but distinct Strings stay distinct.
        r#"(a="x".dup; b="x".dup; s=Set.new.compare_by_identity; s<<a;
                [(s-[b]).size, (s-[a]).size, (s|[b]).size, (s^[b]).size, (s&[b]).size])"#,
        // A plain Set keeps comparing by value through the same ops.
        r#"(a="x".dup; b="x".dup; s=Set.new; s<<a;
                [(s-[b]).size, (s|[b]).size, (s^[b]).size, (s&[b]).size])"#,
        // flatten keeps it (so flatten!, `replace(self, flatten)`, does
        // too, flattened or not).
        r#"Set[1,2,Set[3,4]].compare_by_identity.flatten.compare_by_identity?"#,
        r#"(s=Set[1,2,Set[3,4]].compare_by_identity; s.flatten!; s.compare_by_identity?)"#,
        r#"(s=Set[1,2].compare_by_identity; s.flatten!; s.compare_by_identity?)"#,
        // map! / merge / subtract keep it.
        r#"(s=Set[1,2,3].compare_by_identity; s.map!{|x| x*2}; [s.compare_by_identity?, s.to_a.sort])"#,
        r#"(s=Set[1,2].compare_by_identity; s.merge([3]); s.compare_by_identity?)"#,
        r#"(s=Set[1,2].compare_by_identity; s.subtract([2]); s.compare_by_identity?)"#,
        // replace adopts the argument's flag when it is a Set, in both
        // directions, and leaves it alone for any other Enumerable.
        r#"(s=Set[:a].compare_by_identity; s.replace(Set[1,2]); s.compare_by_identity?)"#,
        r#"(s=Set[:a]; s.replace(Set[1,2].compare_by_identity); s.compare_by_identity?)"#,
        r#"(s=Set[:a].compare_by_identity; s.replace([1,2]); [s.compare_by_identity?, s.to_a])"#,
        // classify / divide: the subsets compare like `self`, the
        // container of divide is a plain Set.
        r#"(s=Set[1,2,3,4].compare_by_identity; s.classify(&:odd?).values.map(&:compare_by_identity?))"#,
        r#"(s=Set[1,2,3,4].compare_by_identity; d=s.divide(&:odd?); [d.compare_by_identity?, d.map(&:compare_by_identity?)])"#,
        r#"(s=Set[1,2,3,4].compare_by_identity; d=s.divide{|a,b| (a-b).abs==1}; [d.compare_by_identity?, d.map(&:compare_by_identity?)])"#,
        // ... and are of `self`'s class, as every derived set is.
        r#"(class MySet < Set; end; s=MySet[1,2,3]; [(s&[1]).class, (s|[9]).class, (s-[1]).class, (s^[9]).class, s.flatten.class, s.classify(&:odd?).values.map(&:class), s.divide(&:odd?).class, s.divide(&:odd?).map(&:class), s.dup.map!{|x| x}.class])"#,
    ]);
}

#[test]
fn divide_enumerator_arity() {
    run_tests(&[
        // Arity-2 via the no-block Enumerator: graph/SCC grouping.
        r#"Set[1,2,3,4].divide.each { |a, b| (a + b).even? } == Set[Set[1, 3], Set[2, 4]]"#,
        // Arity-1 via the no-block Enumerator: classify grouping.
        r#"Set[1,2,3,4].divide.each { |x| x % 2 }.map { |s| s.to_a.sort }.sort"#,
        // No block -> Enumerator.
        r#"Set[1,2,3,4].divide.is_a?(Enumerator)"#,
        // Direct (non-enumerator) arity-2 / arity-1 still correct.
        r#"Set[1,3,4,6,9,10,11].divide { |x, y| (x - y).abs == 1 }.map { |s| s.to_a.sort }.sort"#,
        r#"Set[1,2,3,4].divide { |x| x % 2 }.map { |s| s.to_a.sort }.sort"#,
    ]);
}

#[test]
fn object_keys_use_ruby_hash_eql() {
    // Set#hash is order-independent and a Set works as a
    // content-based Hash/Set key (object keys dispatch to Ruby
    // #hash / #eql?).
    run_tests(&[
        r#"Set[1,3].hash == Set[3,1].hash"#,
        r#"Set[Set[3,1],Set[4,2]] == Set[Set[1,3],Set[2,4]]"#,
        r#"{Set[1,3] => :x}[Set[3,1]]"#,
        r#"Set[Set[1,2]].include?(Set[2,1])"#,
        r#"{[1,2] => :a}[[1,2]]"#,
        r#"({}[Object.new]).nil?"#,
    ]);
    // A user object's #hash / #eql? are consulted on Hash lookup.
    run_test(
        r#"
            class K
              def initialize(n); @n = n; end
              def hash; @n.hash; end
              def eql?(o); o.is_a?(K) && o.instance_variable_get(:@n) == @n; end
            end
            h = {}
            h[K.new(1)] = :a
            h[K.new(2)] = :b
            [h[K.new(1)], h[K.new(2)], h[K.new(3)]]
            "#,
    );
}

/// `Set.[]`, `|`, `&`, `-`, `^`, `flatten`, `flatten!` and `divide`
/// keep the Sets they build rooted while the members' `#hash` runs,
/// here with a collection in it.
#[test]
fn derived_sets_survive_gc_in_member_hash() {
    run_test_once(
        r##"
            class GcKey
              def initialize(n) = @n = n
              attr_reader :n
              def hash = (GC.start if $gc_in_hash; @n.hash)
              def eql?(o) = o.is_a?(GcKey) && o.n == @n
              def inspect = "k#{@n}"
            end
            def ks(*a) = a.map { GcKey.new(_1) }
            def mk(*a)
              $gc_in_hash = false
              s = Set.new(a)
              $gc_in_hash = true
              s
            end
            $gc_in_hash = true
            r = nil
            20.times do
              r = [
                Set[*ks(1, 2, 3)],
                Set[*ks(1, 2)] | ks(3, 4),
                mk(*ks(1, 2)) & ks(1, 2),
                mk(*ks(1, 2, 3)) - ks(2),
                mk(*ks(1, 2)) ^ ks(2, 3),
                mk(mk(*ks(1, 2)), *ks(3)).flatten,
                mk(mk(*ks(1, 2)), *ks(3)).flatten!,
                mk(*ks(1, 2, 3, 4)).divide { |x| x.n % 2 }.map { _1.to_a.map(&:n).sort }.sort,
              ].map { |x| x.is_a?(Set) ? x.to_a.map(&:n).sort : x }
            end
            $gc_in_hash = false
            r
            "##,
    );
}

/// `merge`, `subtract`, `replace`, `disjoint?`, `intersect?` and `|`
/// given an Enumerable that is neither an Array nor a Set keep the
/// members its `#to_a` answered rooted while the members' `#hash`
/// runs, here with a collection in it.
#[test]
fn enum_arguments_survive_gc_in_member_hash() {
    run_test_once(
        r##"
            class GcKey
              def initialize(n) = @n = n
              attr_reader :n
              def hash = (GC.start if $gc_in_hash; @n.hash)
              def eql?(o) = o.is_a?(GcKey) && o.n == @n
            end
            class GcEnum
              include Enumerable
              def each = (1..4).each { |i| yield GcKey.new(i) }
            end
            def mk
              $gc_in_hash = false
              s = Set.new([GcKey.new(0), GcKey.new(2)])
              $gc_in_hash = true
              s
            end
            r = nil
            20.times do
              r = [
                mk.merge(GcEnum.new).size,
                mk.subtract(GcEnum.new).size,
                mk.replace(GcEnum.new).size,
                mk.disjoint?(GcEnum.new),
                mk.intersect?(GcEnum.new),
                (mk | GcEnum.new).size,
              ]
            end
            $gc_in_hash = false
            r
            "##,
    );
}

/// `each`, `delete_if`, `keep_if`, `select!`, `reject!`, `map!`,
/// `classify` and `divide` walk the live table, as CRuby does: a
/// member the block deletes is not yielded, and a collection inside
/// the block frees nothing they still hold.
#[test]
fn walks_skip_members_deleted_by_the_block() {
    run_test_once(
        r##"
            r = nil
            30.times do
              r = %i[each delete_if select! keep_if reject! map! classify divide].map do |m|
                s = Set.new((1..6).map { |i| "n#{i}" * 3 })
                seen = []
                blk = proc do |x|
                  seen << x
                  s.delete(s.to_a.last) if s.size > 1
                  GC.start
                end
                case m
                when :each then s.each(&blk)
                when :delete_if, :reject! then s.send(m) { |x| blk.(x); false }
                when :select!, :keep_if then s.send(m) { |x| blk.(x); true }
                when :map! then s.map! { |x| blk.(x); x }
                when :classify, :divide then s.send(m) { |x| blk.(x); 1 }
                end
                [m, seen]
              end
            end
            r
            "##,
    );
}

/// The members are deleted as they are reached, as CRuby deletes them,
/// so the block sees the earlier deletions; `select!` / `reject!`
/// answer the set when the block itself removed members; adding a
/// member during the walk raises; and `clear` inside the walk ends it.
#[test]
fn deleting_walks_follow_cruby() {
    run_test_once(
        r##"
            def t
              yield
            rescue => e
              e.class
            end
            r = []
            s = Set[1, 2, 3, 4]
            r << t { seen = []; s.delete_if { |x| seen << [x, s.include?(1)]; x == 1 }; [seen, s.to_a] }
            s = Set[1, 2, 3, 4]
            r << t { seen = []; v = s.reject! { |x| seen << x; s.delete(4); false }; [seen, s.to_a, v.equal?(s)] }
            s = Set[1, 2, 3, 4]
            r << t { seen = []; v = s.select! { |x| seen << x; s.delete(4); true }; [seen, s.to_a, v.equal?(s)] }
            s = Set[1, 2, 3, 4]
            r << t { s.delete_if { |x| s << 9; false } }
            s = Set[1, 2, 3, 4]
            r << t { seen = []; s.delete_if { |x| seen << x; s.clear; false }; [seen, s.to_a] }
            s = Set[1, 2, 3, 4]
            r << t { seen = []; s.each { |x| seen << x; s.clear }; [seen, s.to_a] }
            s = Set[1, 2, 3, 4]
            r << t { s.keep_if { |x| x.even? }.to_a } << s.to_a
            r
            "##,
    );
}

/// `clear` inside a walk deletes the members where they stand, as
/// CRuby's does, without running their `#hash`: deleting them by key
/// ran it, and one that deleted the rest (here, with a collection)
/// left them to a snapshot nothing rooted. Inline sets, identity ones
/// among them, are cleared the same way.
#[test]
fn clear_inside_a_walk_hashes_nothing() {
    run_test_once(
        r##"
            def drop_last = ($s.delete($s.to_a.last); nil)
            class ClearKey
              def initialize(n) = @n = n
              attr_reader :n
              def hash
                if $in_clear
                  $in_clear = false
                  $hash_calls += 1
                  drop_last
                  GC.start
                end
                @n.hash
              end
              def eql?(o) = o.is_a?(ClearKey) && o.n == @n
            end
            def fill = ($s = Set.new((1..6).map { ClearKey.new("k#{_1}" * 3) }); nil)
            r = nil
            10.times do
              $hash_calls = 0
              fill
              seen = []
              $s.each { |x| seen << x.n; $in_clear = true; $s.clear; $in_clear = false }
              r = [seen, $s.size, $s.to_a, $hash_calls]
            end
            s = Set[1, 2]
            seen = []
            s.each { |x| seen << x; s.clear }
            r << [seen, s.size, (s << 3).to_a]
            s = Set["a".dup, "b".dup].compare_by_identity
            seen = []
            s.each { |x| seen << x; s.clear }
            r << [seen, s.size, s.compare_by_identity?, (s << "c").to_a]
            "##,
    );
}

/// `flatten`, `flatten!`, `disjoint?` / `intersect?` with a Set,
/// `join`, `hash`, `==`, `subset?`, `superset?`, `<`, `>` and `<=>`
/// keep every member they have yet to reach alive while a member's
/// `#hash` / `#to_s` deletes another one (from a method of its own, so
/// no frame holds it) and collects: they walk the live table, which
/// skips the deleted member as CRuby does, or, for `join`, a rooted
/// snapshot, as CRuby joins `to_a`.
#[test]
fn walks_root_members_deleted_by_member_hash() {
    run_test_once(
        r##"
            def kill_last = ($s.delete($s.to_a.last); nil)
            class WalkKey
              def initialize(v) = @v = v
              attr_reader :v
              def hash = ($evil && ($evil = false; kill_last; GC.start); @v.hash)
              def to_s = ($evil && ($evil = false; kill_last; GC.start); @v)
              def eql?(o) = o.is_a?(WalkKey) && o.v == @v
            end
            def keys(tag, n) = (1..n).map { WalkKey.new("#{tag}#{_1}" * 3) }
            def fill = ($s = Set.new(keys("n", 6)); nil)
            r = nil
            3.times do
              r = %i[flatten flatten! disjoint? intersect? join hash == subset? superset?
                     proper_subset? proper_superset? <=>].map do |m|
                $evil = false
                fill
                same = Set.new(keys("n", 6))
                more = Set.new(keys("n", 6) + keys("z", 1))
                far = Set.new(keys("m", 9))
                nested = Set[$s, WalkKey.new("z")]
                $evil = true
                res = case m
                      when :flatten then $s.flatten.size
                      when :flatten! then nested.flatten!.size
                      when :disjoint? then $s.disjoint?(far)
                      when :intersect? then $s.intersect?(far)
                      when :join then $s.join(",")
                      when :hash then $s.hash.class
                      when :== then $s == same
                      when :subset? then $s.subset?(more)
                      when :superset? then more.superset?($s)
                      when :proper_subset? then $s < more
                      when :proper_superset? then more > $s
                      when :<=> then $s <=> more
                      end
                $evil = false
                [m, res, $s.size]
              end
            end
            r
            "##,
    );
}

/// `delete_if`, `reject!`, `select!` and `keep_if` keep the member
/// they hand the block alive until they have deleted it: the block
/// may delete it first, and the deletion then hashes it once more,
/// here an Array whose elements' `#hash` collects with nothing else
/// holding the Array.
#[test]
fn deleting_walks_root_the_member_they_delete() {
    run_test_once(
        r##"
            class GcElem
              def initialize(n) = @n = n
              attr_reader :n
              def hash = (GC.start if $gc_in_hash; @n.hash)
              def eql?(o) = o.is_a?(GcElem) && o.n == @n
            end
            def fill = ($s = Set.new((1..4).map { |i| [GcElem.new(i), GcElem.new(i * 10)] }); nil)
            def drop(a) = ($s.delete(a); nil)
            r = nil
            10.times do
              r = %i[delete_if reject! select! keep_if].map do |m|
                $gc_in_hash = false
                fill
                $gc_in_hash = true
                v = case m
                    when :delete_if, :reject! then $s.send(m) { |a| drop(a) if a[0].n.odd?; a[0].n.odd? }
                    else $s.send(m) { |a| drop(a) if a[0].n.odd?; a[0].n.even? }
                    end
                $gc_in_hash = false
                [m, v.equal?($s), $s.to_a.map { |a| a.map(&:n) }]
              end
            end
            r
            "##,
    );
}

/// `initialize_copy` on a set that is being walked raises, as CRuby's
/// does, from a block or from a member's `#hash`, for an inline and a
/// boxed set: the copied table carries no iteration count, so the walk
/// released its guard on a table that never took it (an overflow
/// panic, or a set that refused every later insert).
#[test]
fn initialize_copy_inside_a_walk_raises() {
    run_test_once(
        r##"
            def t
              yield
            rescue => e
              [e.class, e.message]
            end
            class CopyKey
              def initialize(v) = @v = v
              attr_reader :v
              def hash = ($copy && ($copy = false; $s.send(:initialize_copy, $other)); @v.hash)
              def eql?(o) = o.is_a?(CopyKey) && o.v == @v
            end
            def keys(*a) = a.map { CopyKey.new(_1) }
            def copy! = $s.send(:initialize_copy, $other)
            def members = $s.to_a.map { _1.is_a?(CopyKey) ? _1.v : _1 }
            $other = Set[7, 8, 9, 10, 11]
            r = []
            [[1, 2], [1, 2, 3, 4, 5]].each do |init|
              %i[each delete_if keep_if select! reject! map! classify divide].each do |m|
                $s = Set.new(init)
                res = t do
                  case m
                  when :map! then $s.map! { |x| copy!; x }
                  when :classify, :divide then $s.send(m) { copy!; 1 }
                  else $s.send(m) { copy!; m == :keep_if || m == :select! }
                  end
                  :no_error
                end
                r << [m, res, members, t { ($s << 6).size }]
              end
            end
            %i[== subset? superset? proper_subset? proper_superset? <=> disjoint? intersect?
               hash flatten flatten!].each do |m|
              $s = Set.new(keys(1, 2, 3, 4, 5))
              same = Set.new(keys(1, 2, 3, 4, 5))
              more = Set.new(keys(1, 2, 3, 4, 5, 6, 7))
              far = Set.new(keys(*20..30))
              nested = Set[$s, CopyKey.new(0)]
              $copy = true
              res = t do
                case m
                when :== then $s == same
                when :subset? then $s.subset?(more)
                when :superset? then more.superset?($s)
                when :proper_subset? then $s < more
                when :proper_superset? then more > $s
                when :<=> then $s <=> more
                when :disjoint? then $s.disjoint?(far)
                when :intersect? then $s.intersect?(far)
                when :hash then $s.hash
                when :flatten then $s.flatten
                when :flatten! then nested.flatten!
                end
                :no_error
              end
              $copy = false
              r << [m, res, members, t { ($s << CopyKey.new(6)).size }]
            end
            r
            "##,
    );
}

/// The Set operators walk an argument by `each_entry`, or else by `each`,
/// and take nothing else (#3092).
#[test]
fn set_operators_with_any_enumerable() {
    run_test_with_prelude(
        r##"
        ops = %i[| & - ^ merge subtract superset? <=> == union + intersect? disjoint? difference]
        [C, E1, E2, E3, E4, E5, E6, E7].map { |k|
          ops.map { |o| m{Set[1, 7].send(o, k.new)} } +
          [m{Set.new(k.new)}, m{Set[1].replace(k.new)}, m{Set[1].merge(k.new, [3])}] } +
        [1..3, 'a'..'c', {a: 1}, [1].each, Struct.new(:a).new(1), 1, nil, "a", 1.0..2.0].map { |x|
          ops.map { |o| m{Set[1, 7].send(o, x)} } }
        "##,
        r##"
        def m
          yield.inspect.gsub(/0x\h+/, "XX")
        rescue Exception => e
          "#{e.class}: #{e.message}"
        end
        class C; def each; yield 1; yield 2, 3; yield [4, 5]; yield; end; end
        class E1; include Enumerable; def each; yield 1; yield 2, 3; yield [4, 5]; yield; self; end; def to_a = [9]; end
        class E2; def each_entry; yield 1; yield 8; end; end
        class E3; def to_a = [1]; end
        class E4; def each = raise("x"); end
        class E5; private def each; yield 1; end; end
        class E6; def method_missing(n, *a, &b) = n == :each ? b.(1) : super; def respond_to_missing?(n, p) = n == :each; end
        class E7; def respond_to?(*) = false; def each; yield 1; end; end
        "##,
    );
}
