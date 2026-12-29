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
fn set_new_inherits_class_new_and_its_signature() {
    run_test_once(
        r#"
        m = Set.method(:new)
        info = [m, m.unbind, m.to_proc].map do |f|
          [f.arity, f.parameters, f.source_location.nil?]
        end
        [m.owner, m.original_name, m.receiver, m.unbind == Class.instance_method(:new),
         info, m.to_proc.call([1, 2]) { |n| n * 2 }.to_a]
        "#,
    );
}

#[test]
fn set_new_forwards_keywords_and_block_without_calling_allocate() {
    run_test_once(
        r#"
        class TaggedSet < Set::CoreSet
          attr_reader :tag, :opts
          def initialize(items, tag:, **opts)
            @tag = tag
            @opts = opts
            super(items)
            :ignored
          end
        end
        def build_set
          TaggedSet.new([1, 2], tag: :numbers, key: 3) { |n| n * 2 }
        end
        a = build_set
        30.times { build_set }
        def Set.allocate = raise("unexpected allocate")
        b = build_set
        [a.equal?(b), b.class, b.tag, b.opts, b.to_a, Set.new([3]).to_a]
        "#,
    );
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

// `Set#initialize` runs once per object (`set_i_initialize`, #2722): the
// mark is the object's own, so a copy starts without it and whatever
// rebuilds the table keeps it.
#[test]
fn set_initialize_runs_once() {
    run_test(
        r##"
    def t; r = yield; r.is_a?(Set) ? r.to_a : r; rescue => e; [e.class, e.message]; end
    class InitSub < Set; end
    class InitCore < Set::CoreSet; end
    class InitCoreTwice < Set::CoreSet; def initialize(a); super; super; end; end
    [
      t { s = Set.new([1]); s.send(:initialize, [2]); s },
      t { s = Set.new; s.send(:initialize); s },
      t { s = Set.new([1]); s.send(:initialize, nil); s },
      # A Set that did not come from `Set.new` accepts the first call.
      t { s = Set[1, 2]; s.send(:initialize, [5]); a = s.to_a; s.send(:initialize, [6]) rescue a << $!.message; a },
      t { s = Set.allocate; s.send(:initialize, [2]); s.send(:initialize, [3]); s },
      t { s = Set.new([1]).dup; s.send(:initialize, [2]); s },
      t { s = Set.new([1]).dup; s.send(:initialize, [2]); s.send(:initialize, [3]); s },
      t { s = Set.new([1]).clone; s.send(:initialize, [2]); s },
      t { s = Set.new([3]); d = s.dup; d.send(:initialize, [4]); s.send(:initialize, [5]); s },
      t { s = Set.new([1]) | [2]; s.send(:initialize, [3]); s },
      t { s = Marshal.load(Marshal.dump(Set.new([1]))); s.send(:initialize, [3]); s },
      t { s = [1].to_set; s.send(:initialize, [3]); s },
      # The mark stays through what empties, replaces or rebuilds the table.
      t { s = Set.new([1]); s.clear; s.send(:initialize, [3]); s },
      t { s = Set.new([1]); s.replace(Set[5]); s.send(:initialize, [3]); s },
      t { s = Set.allocate; s.replace(Set.new([5])); s.send(:initialize, [3]); s },
      t { s = Set.new([1]); s.compare_by_identity; s.send(:initialize, [3]); s },
      t { s = Set.new(1..9); s.send(:initialize, [3]); s },
      t { s = Set.allocate; s.merge(1..9); s.send(:initialize, [30]); s.send(:initialize, [31]); s },
      t { s = Set.new; s.merge(1..20); s.reset; s.send(:initialize, [3]); s },
      t { s = Set.new(["a", [1]]); s.delete("a"); s.select! { false }; s.send(:initialize, [3]); s },
      # It is set before anything else is looked at.
      t { s = Set.allocate; (s.send(:initialize, 1) rescue 0); s.send(:initialize, [1]); s },
      t { s = Set.allocate; (s.send(:initialize, [1]) { raise "x" } rescue 0); s.send(:initialize, [1]); s },
      t { s = Set.new([1]).freeze; s.send(:initialize); s },
      t { s = Set[1].freeze; s.send(:initialize); s.send(:initialize); s },
      # A direct subclass has `Set::SubclassCompatible#initialize` in front.
      t { s = InitSub.new([1]); s.send(:initialize, [2]); s.send(:initialize, [3]); s },
      t { s = InitCore.new([1]); s.send(:initialize, [2]); s },
      t { InitCoreTwice.new([1]) },
      t { Set.instance_method(:initialize).bind_call(InitSub.new([1]), [2]).to_a },
      t { s = InitSub.new([1]); m = Set.instance_method(:initialize); m.bind_call(s, [2]); m.bind_call(s, [3]); s },
    ]
    "##,
    );
}

// `Set#add?` sends the member's `#hash` once, new or not, as `add`
// does (#2723): the store itself tells whether the member was new.
#[test]
fn set_add_p_hashes_the_member_once() {
    run_test(
        r##"
    class AddQKey
      attr_reader :n
      def initialize(n) = @n = n
      def hash = ($h += 1; @n.hash)
      def eql?(o) = ($e += 1; @n == o.n)
    end
    def c; $h = 0; $e = 0; r = yield; [$h, $e, r.class]; rescue => e; [$h, $e, e.class, e.message]; end
    $h = $e = 0
    s = Set[AddQKey.new(0)]
    e = Set.new
    big = Set.new((0..20).map { AddQKey.new(_1) })
    emptied = Set[1, 2]
    [
      c { s.add?(AddQKey.new(1)) },
      c { s << AddQKey.new(2) },
      c { s.add?(AddQKey.new(1)) },
      c { s.add(AddQKey.new(1)) },
      c { e.add?(AddQKey.new(1)) },
      c { e.add?(AddQKey.new(1)) },
      c { e.add?(AddQKey.new(2)) },
      c { big.add?(AddQKey.new(100)) },
      c { big.add?(AddQKey.new(100)) },
      c { big.add?(AddQKey.new(5)) },
      # Under a walk nothing is stored: a member is nil, a new item raises.
      c { s.each { s.add?(AddQKey.new(1)) } },
      c { s.each { s.add?(AddQKey.new(50)) } },
      c { big.each { big.add?(AddQKey.new(51)) } },
      c { big.each { big.add?(AddQKey.new(5)); break } },
      c { emptied.each { emptied.clear; emptied.add?(AddQKey.new(1)) } },
      [s.size, e.size, big.size, emptied.size],
    ]
    "##,
    );
}

// What `add?` answers and stores, by kind of member and of table.
#[test]
fn set_add_p_answers() {
    run_test(
        r##"
    class AddQClear
      def initialize(s) = @s = s
      def hash = (@s.clear; 1)
      def eql?(o) = true
    end
    class AddQGrow
      def initialize(s) = @s = s
      def hash = (@s << 99; 1)
      def eql?(o) = true
    end
    res = []
    # An unfrozen String goes in as a frozen copy, unless by identity.
    str = +"abc"
    ss = Set.new
    res << ss.add?(str).equal?(ss) << ss.first.frozen? << ss.first.equal?(str) << str.frozen?
    res << ss.add?(+"abc") << ss.add?("abc")
    ci = Set.new.compare_by_identity
    res << ci.add?(str).equal?(ci) << ci.first.equal?(str) << ci.add?(str) << ci.add?(+"abc").size
    # A String with a singleton class is copied too; an instance of a
    # subclass goes in as it is, and is asked.
    sing = +"sing"
    def sing.foo = 1
    st = Set.new
    res << st.add?(sing).equal?(st) << st.first.equal?(sing) << st.first.frozen? << sing.frozen?
    res << st.add?(sing) << st.add?("sing")
    class AddQStr < String; end
    sub = AddQStr.new("sub")
    res << st.add?(sub).size << st.to_a.last.equal?(sub) << sub.frozen? << st.add?(sub) << st.add?(AddQStr.new("sub"))
    a = [1]
    res << ci.add?(a).size << ci.add?(a) << ci.add?([1]).size
    # A member whose `#hash` changes the set it is added to.
    m = Set[1, 2, 3]
    res << m.add?(AddQClear.new(m)).equal?(m) << m.size
    m = Set[1, 2, 3]
    res << m.add?(AddQGrow.new(m)).equal?(m) << m.size
    res << (Set[1].freeze.add?(1) rescue $!.class) << (Set[1].freeze.add?(2) rescue $!.class)
    res << Set[1].add?(1) << Set[1].add?(2).to_a << Set[1.0].add?(1.0) << Set[0.0].add?(-0.0)&.size
    res << Set[2**70].add?(2**70) << Set[:a].add?(:b).size << Set[nil].add?(nil) << Set[1].add?(1.0).size
    res << Set[1, 2, 3, 4, 5].add?(5) << Set[1, 2, 3, 4, 5].add?(6).size
    res << Set["a", "b", "c", "d"].add?("d") << Set["a", "b", "c", "d"].add?(+"e").to_a.last.frozen?
    res << Set[[1]].add?([1]) << Set[[1]].add?([2]).size
    # After deletions left tombstones behind.
    d = Set.new(1..40)
    (1..30).each { d.delete(_1) }
    res << d.add?(35) << d.add?(5).size << d.add?(5)
    res
    "##,
    );
}
