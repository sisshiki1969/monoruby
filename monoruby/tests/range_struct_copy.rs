extern crate monoruby;
use monoruby::tests::*;

// `dup` / `clone` of a Range, a Struct and a Data (#2824): the copy the
// hooks are handed is an allocated one (`nil..nil`, every member `nil`),
// and the class's own `initialize_copy` is what fills it. A Data's
// freezes it as well.

const HELPER: &str = r#"
  t = ->(&b) { begin; b.call; rescue Exception => e; [e.class.to_s, e.message]; end }
  show = ->(x) {
    case x
    when Range then [x.begin, x.end, x.exclude_end?]
    when Struct then x.to_a
    when Data then x.to_h
    else x
    end
  }
"#;

fn run(body: &str) {
    run_test(&format!("{HELPER}{body}"));
}

#[test]
fn range_copy_is_filled_by_initialize_copy() {
    run(r#"
        class FillRange < Range
          def initialize_copy(o)
            $seen = [self.begin, self.end, exclude_end?, frozen?, @x]
            super
            $seen << self.begin << self.end << exclude_end?
          end
        end
        class BareRange < Range; def initialize_copy(o); end; end
        class HookRange < Range
          def initialize_dup(o); $seen = [:dup, self.begin]; super; end
          def initialize_clone(o, freeze: nil); $seen = [:clone, self.begin, freeze]; super; end
        end
        res = []
        r = FillRange.new(1, 5, true)
        r.instance_variable_set(:@x, 1)
        c = r.dup
        res << [$seen, show.(c), c.frozen?, c.instance_variables, c.class.to_s, c.to_a, c == r]
        c = r.clone(freeze: true)
        res << [$seen, show.(c), c.frozen?]
        r.freeze
        c = r.dup
        res << [$seen, show.(c), c.frozen?]
        c = r.clone
        res << [$seen, show.(c), c.frozen?]
        c = r.clone(freeze: false)
        res << [$seen, show.(c), c.frozen?]
        # no `super`: an uninitialized range, which may still be filled once
        b = BareRange.new(1, 3, true)
        c = b.dup
        res << [show.(c), c.inspect, c.to_s, c == (nil..nil), c.frozen?, show.(b.clone), show.(b)]
        c.send(:initialize, 5, 6)
        res << [show.(c), c.frozen?, t.() { c.send(:initialize, 7, 8) }]
        c = b.clone
        c.send(:initialize_copy, BareRange.new(7, 8))
        res << show.(c)
        c = HookRange.new(1, 2).dup
        res << [$seen, show.(c)]
        c = HookRange.new(1, 2).clone(freeze: true)
        res << [$seen, show.(c), c.frozen?]
        res
    "#);
}

#[test]
fn range_initialize_copy_itself() {
    run(r#"
        class SubRange < Range; end
        res = []
        res << Range.instance_method(:initialize_copy).owner.to_s
        res << Range.private_instance_methods(false).include?(:initialize_copy)
        res << Range.instance_method(:initialize_copy).arity
        res << t.() { (1..2).send(:initialize_copy, 3..4) }
        res << t.() { SubRange.allocate.send(:initialize_copy, 3...4) }
        res << t.() { x = Range.allocate; x.send(:initialize_copy, 3...4); [show.(x), x.frozen?] }
        res << t.() { x = SubRange.allocate; x.send(:initialize_copy, SubRange.new(3, 4, true)); [show.(x), x.frozen?] }
        res << t.() { SubRange.new(1, 2).send(:initialize_copy, 3...4) }
        res << t.() { SubRange.new(1, 2).send(:initialize_copy, 5) }
        res << t.() { x = SubRange.new(1, 2); x.send(:initialize_copy, x) }
        res << t.() { SubRange.allocate.send(:initialize_copy, 5) }
        res << t.() { x = SubRange.allocate; x.send(:initialize_copy, x).equal?(x) }
        res << t.() { x = SubRange.allocate; show.(x.send(:initialize_copy, SubRange.allocate)) }
        # an allocated range reads as `nil..nil`
        x = Range.allocate
        res << [show.(x), x.inspect, x.to_s, x.frozen?, x == (nil..nil), x.eql?(nil..nil), x.hash == (nil..nil).hash]
        res << show.(Marshal.load(Marshal.dump(Range.allocate)))
        # plain copies
        res << [show.((1..2).dup), show.((1...2).clone), (1..2).dup.frozen?, (1..2).clone.frozen?]
        res << [Range.new(1, 2).dup.frozen?, (1..2).clone(freeze: false).frozen?, SubRange.new(1, 2).clone.frozen?]
        res
    "#);
}

#[test]
fn struct_copy_is_filled_by_initialize_copy() {
    run(r#"
        st = Struct.new(:a, :b)
        fill = Class.new(st) do
          def initialize_copy(o)
            $seen = [to_a, frozen?, @x]
            super
            $seen << to_a
          end
        end
        bare = Class.new(st) { def initialize_copy(o); end }
        hook = Class.new(st) do
          def initialize_dup(o); $seen = [:dup, to_a]; super; end
          def initialize_clone(o, freeze: nil); $seen = [:clone, to_a, freeze]; super; end
        end
        nohook = Class.new(st) do
          def initialize_dup(o); end
          def initialize_clone(o, freeze: nil); end
        end
        # more members than a struct keeps inline
        big = Struct.new(:a, :b, :c, :d, :e, :f, :g)
        bigfill = Class.new(big) { def initialize_copy(o); $seen = to_a; super; end }
        kw = Class.new(Struct.new(:a, keyword_init: true)) { def initialize_copy(o); $seen = to_a; super; end }
        res = []
        s = fill.new(1, [2])
        s.instance_variable_set(:@x, 1)
        c = s.dup
        res << [$seen, c.to_a, c.frozen?, c.instance_variables, c.class == fill, c.b.equal?(s.b), c == s]
        c = s.clone(freeze: true)
        res << [$seen, c.to_a, c.frozen?]
        s.freeze
        c = s.dup
        res << [$seen, c.to_a, c.frozen?]
        c = s.clone
        res << [$seen, c.to_a, c.frozen?]
        c = s.clone(freeze: false)
        res << [$seen, c.to_a, c.frozen?]
        b = bare.new(1, 2)
        res << [b.dup.to_a, b.clone.to_a, b.freeze.clone.frozen?, b.dup.frozen?, b.to_a]
        c = hook.new(1, 2).dup
        res << [$seen, c.to_a]
        c = hook.new(1, 2).clone(freeze: true)
        res << [$seen, c.to_a, c.frozen?]
        res << [nohook.new(1, 2).dup.to_a, nohook.new(1, 2).clone.to_a]
        c = bigfill.new(1, 2, 3, 4, 5, 6, [7]).dup
        res << [$seen, c.to_a]
        c = kw.new(a: 3).clone
        res << [$seen, c.to_a]
        # a hook of the singleton class, of an extending module
        x = st.new(1, 2)
        def x.initialize_copy(o); $seen = to_a; end
        res << [x.dup.to_a, x.clone.to_a, $seen]
        m = Module.new { def initialize_copy(o); $seen = [:mod, to_a]; super; end }
        y = st.new(3, 4).extend(m)
        res << [y.dup.to_a, y.clone.to_a, $seen]
        res
    "#);
}

#[test]
fn struct_initialize_copy_itself() {
    run(r#"
        st = Struct.new(:a, :b)
        sub = Class.new(st)
        res = []
        res << [Struct, st, sub].map { |c| c.instance_method(:initialize_copy).owner.to_s }
        res << Struct.private_instance_methods(false).include?(:initialize_copy)
        res << Struct.instance_method(:initialize_copy).arity
        res << t.() { x = st.new(1, 2); x.send(:initialize_copy, st.new(3, 4)); x.to_a }
        res << t.() { x = st.new(1, 2); x.send(:initialize_copy, sub.new(3, 4)); x.to_a }
        res << t.() { x = st.new(1, 2); x.send(:initialize_copy, Struct.new(:a, :b).new(3, 4)); x.to_a }
        res << t.() { x = st.new(1, 2); x.send(:initialize_copy, Struct.new(:q).new(3)); x.to_a }
        res << t.() { st.new(1, 2).send(:initialize_copy, 5) }
        res << t.() { st.allocate.send(:initialize_copy, 5) }
        res << t.() { st.new(1, 2).freeze.send(:initialize_copy, st.new(3, 4)).to_a }[0]
        res << t.() { x = st.new(1, 2); x.send(:initialize_copy, x).equal?(x) }
        res << t.() { x = st.new(1, 2).freeze; x.send(:initialize_copy, x).frozen? }
        # plain copies
        x = st.new(1, [2]).freeze
        c = x.dup
        res << [c.to_a, c.frozen?, c.b.equal?(x.b), x.clone.frozen?, x.clone(freeze: false).frozen?]
        res << [st.allocate.to_a, st.allocate.frozen?, st.allocate.dup.to_a]
        res
    "#);
}

#[test]
fn data_copy_is_filled_and_frozen_by_initialize_copy() {
    run(r#"
        d = Data.define(:a, :b)
        fill = Class.new(d) do
          def initialize_copy(o)
            $seen = [to_h, frozen?]
            super
            $seen << to_h << frozen?
          end
        end
        bare = Class.new(d) { def initialize_copy(o); end }
        res = []
        x = fill.new(a: 1, b: [2])
        c = x.dup
        res << [$seen, c.to_h, c.frozen?, c.class == fill, c.b.equal?(x.b), c == x]
        c = x.clone
        res << [$seen, c.to_h, c.frozen?]
        c = x.clone(freeze: false)
        res << [$seen, c.to_h, c.frozen?]
        c = x.clone(freeze: true)
        res << [$seen, c.to_h, c.frozen?]
        # no `super`: nothing filled it, and nothing froze it
        y = bare.new(a: 1, b: 2)
        res << [y.dup.to_h, y.dup.frozen?, y.clone.to_h, y.clone.frozen?, y.clone(freeze: false).frozen?]
        c = y.dup
        c.send(:initialize, a: 5, b: 6)
        res << [c.to_h, c.frozen?]
        # a plain Data: every copy is frozen
        z = d.new(a: 1, b: 2)
        c = z.dup
        res << [c.to_h, c.frozen?, c.equal?(z), c == z, c.with(a: 3).to_h]
        res << [z.clone.frozen?, z.clone(freeze: false).frozen?, z.clone(freeze: true).frozen?]
        res << [d.allocate.to_h, d.allocate.frozen?, d.allocate.dup.frozen?, d.allocate.clone.frozen?]
        # initialize_copy itself
        res << [Data, d].map { |c| c.instance_method(:initialize_copy).owner.to_s }
        res << Data.private_instance_methods(false).include?(:initialize_copy)
        res << t.() { d.new(a: 1, b: 2).send(:initialize_copy, d.new(a: 3, b: 4)) }[0]
        res << t.() { w = d.allocate; w.send(:initialize_copy, d.new(a: 3, b: 4)); [w.to_h, w.frozen?] }
        res << t.() { d.allocate.send(:initialize_copy, 5) }
        res << t.() { d.allocate.send(:initialize_copy, fill.new(a: 1, b: 2)) }
        res << t.() { w = d.allocate; w.send(:initialize_copy, w); w.frozen? }
        res
    "#);
}

#[test]
fn builtin_initialize_copy_redefined() {
    // Defined once the call sites are compiled: the copies stop being
    // the shallow ones.
    run_test_once(
        r#"
        St = Struct.new(:a, :b)
        Dt = Data.define(:a)
        def dup_of(x) = x.dup
        def clone_of(x) = x.clone
        res = []
        300.times { dup_of(1..2); dup_of(St.new(1, 2)); dup_of(Dt.new(a: 1)) }
        300.times { clone_of(1..2); clone_of(St.new(1, 2)); clone_of(Dt.new(a: 1)) }
        res << [dup_of(1..2), dup_of(St.new(1, 2)).to_a, dup_of(Dt.new(a: 1)).to_h, dup_of(Dt.new(a: 1)).frozen?]
        class Range; def initialize_copy(o); $seen = :range; end; end
        class Struct; def initialize_copy(o); $seen = :struct; end; end
        r = dup_of(1..2)
        res << [r.begin, r.end, $seen]
        res << [dup_of(St.new(1, 2)).to_a, $seen]
        r = clone_of(1..2)
        res << [r.begin, r.end, r.frozen?, clone_of(St.new(1, 2)).to_a]
        res << [dup_of(Dt.new(a: 1)).to_h, dup_of(Dt.new(a: 1)).frozen?]
        class Data; def initialize_copy(o); $seen = :data; end; end
        c = dup_of(Dt.new(a: 1))
        res << [c.to_h, c.frozen?, $seen]
        c = clone_of(Dt.new(a: 1))
        res << [c.to_h, c.frozen?]
        res
    "#,
    );
}
