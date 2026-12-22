extern crate monoruby;
use monoruby::tests::*;

#[test]
fn set() {
    run_tests(&[
        r##"
    s = Set.new
    s.add(1)
    s.add(2)
    s.add(1)
    s.size
    "##,
        r##"
    s = Set[1, 2, 3]
    s.to_a.sort
    "##,
        r##"
    s = Set[1, 2, 3]
    [s.include?(1), s.include?(4), s.member?(2)]
    "##,
        r##"
    s = Set[1, 2, 3]
    s.delete(2)
    s.to_a.sort
    "##,
        r##"
    s = Set[1, 2]
    [s.add?(3).nil?, s.add?(1).nil?]
    "##,
        r##"
    s = Set[1, 2, 3]
    [s.delete?(2).nil?, s.delete?(5).nil?]
    "##,
        r##"
    s = Set[3, 1, 2]
    a = []
    s.each { |x| a << x }
    a.sort
    "##,
        r##"
    s = Set[1, 2]
    res = [s.empty?]
    s.clear
    res << s.empty?
    res << s.size
    res
    "##,
        r##"
    a = Set[1, 2]
    b = Set[2, 3]
    (a | b).to_a.sort
    "##,
        r##"
    a = Set[1, 2]
    b = Set[2, 3]
    (a + b).to_a.sort
    "##,
        r##"
    a = Set[1, 2, 3]
    b = Set[2, 3, 4]
    (a & b).to_a.sort
    "##,
        r##"
    a = Set[1, 2, 3]
    b = Set[2, 3, 4]
    (a - b).to_a.sort
    "##,
        r##"
    a = Set[1, 2, 3]
    b = Set[2, 3, 4]
    (a ^ b).to_a.sort
    "##,
        r##"
    a = Set[1, 2]
    b = Set[1, 2, 3]
    [a.subset?(b), b.subset?(a), b.superset?(a), a.superset?(b)]
    "##,
        r##"
    a = Set[1, 2, 3]
    b = Set[3, 2, 1]
    c = Set[1, 2]
    [a == b, a == c, a == 42]
    "##,
        r##"
    s = Set[1, 2]
    s.merge([2, 3, 4])
    s.to_a.sort
    "##,
        r##"
    s = Set.new
    s << 1 << 2 << 1
    s.to_a.sort
    "##,
        r##"
    s = Set[1, 2, 3, 4, 5]
    s.select { |x| x > 3 }.sort
    "##,
        r##"
    s = Set[1, 2, 3]
    s.to_set.equal?(s)
    "##,
        r##"
    s = Set.new([1, 2, 3]) { |x| x * 2 }
    s.to_a.sort
    "##,
        r##"
    s = Set[1, 2, 3]
    [s.size, s.length]
    "##,
    ]);
}

#[test]
fn set_subclass_with_a_wider_initialize() {
    // `Set.new` hands every argument to `initialize`, so a subclass may
    // widen the constructor (chunky_png's `Palette < Set` takes a second
    // decoding map); the arity check is `initialize`'s.
    run_test(
        r#"
        class Palette < Set
          attr_reader :map
          def initialize(enum, map = nil)
            super(enum.sort)
            @map = map
          end
        end
        pal = Palette.new([3, 1, 2], { 1 => :a })
        e = begin
          Palette.new([1], 2, 3)
        rescue ArgumentError => e
          e.message
        end
        [pal.to_a, pal.map, pal.class, pal.include?(2), Set.new([1, 1, 2]).size, Set.new.size, e,
         Set.new([1, 2]) { |x| x * 10 }.to_a]
        "#,
    );
}

// Issue #2638: `Set#reset` enters the members again under their current
// `#hash` (CRuby's `set_i_reset`); it used to return `self` untouched.
#[test]
fn set_reset_rehashes_mutated_members() {
    run_test(
        r##"
    a = [1]
    t = Set[a, [2]]
    a << 0
    res = [t.include?([1, 0]), t.include?(a)]
    r = t.reset
    res << r.equal?(t) << t.include?([1, 0]) << t.include?(a) << t.include?([1])
    res << t.size << t.to_a
    "##,
    );
}

#[test]
fn set_reset_collapses_members_that_became_equal() {
    run_test(
        r##"
    a = [1]
    b = [2]
    c = [3]
    t = Set[a, b, c]
    c.replace([1])
    b.replace([1])
    res = [t.size]
    t.reset
    # the first of the members that are now eql? stays
    res << t.size << t.to_a << t.first.equal?(a)
    t << [1]
    res << t.size
    "##,
    );
}

#[test]
fn set_reset_during_iteration() {
    run_test(
        r##"
    res = []
    t = Set[[1], [2]]
    t.each { t.reset rescue res << [$!.class, $!.message] }
    t.map { |x| (t.reset rescue res << [$!.class, $!.message]); x }
    t.each { break }
    res << t.reset.equal?(t)
    # frozenness is reported before the walk under way
    f = Set[1, 2].freeze
    f.each { f.reset rescue res << [$!.class, $!.message] }
    res << (f.reset rescue [$!.class, $!.message])
    res << (Set[].freeze.reset rescue [$!.class, $!.message])
    res
    "##,
    );
}

#[test]
fn set_reset_keeps_the_comparison_mode_and_the_class() {
    run_test(
        r##"
    class ResetSet < Set; end
    a = "a"
    t = Set[a, "a".dup].compare_by_identity
    t << a.dup
    res = [t.size]
    t.reset
    res << t.size << t.compare_by_identity? << t.include?(a) << t.include?("a".dup)
    u = ResetSet[[1], [2]]
    res << u.reset.class << u.to_a
    e = Set[]
    res << e.reset.equal?(e) << e.size
    "##,
    );
}

#[test]
fn set_reset_with_a_raising_hash_leaves_the_set() {
    run_test(
        r##"
    class ResetKey
      attr_accessor :boom, :n
      def initialize(n) = @n = n
      def hash = @boom ? raise("boom") : @n.hash
      def eql?(o) = @n == o.n
    end
    a = ResetKey.new(1)
    b = ResetKey.new(2)
    t = Set[a, b]
    b.boom = true
    res = [(t.reset rescue [$!.class, $!.message])]
    b.boom = false
    res << t.size << t.include?(a) << t.include?(b)
    b.n = 3
    t.reset
    res << t.include?(b) << t.include?(ResetKey.new(3)) << t.include?(ResetKey.new(2))
    "##,
    );
}
