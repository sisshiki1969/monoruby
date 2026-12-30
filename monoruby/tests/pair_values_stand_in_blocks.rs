//! Which blocks the pair yielders hand key and value as two values (#2836).
//!
//! CRuby's `Hash#each`, `Hash#any?`, `Struct#each_pair` and `ENV.each`
//! ask `rb_block_pair_yield_optimizable` of their block. A block written
//! in Ruby cannot tell one answer from the other, and a lambda is never
//! asked; the blocks that can are the C blocks of `Enumerable#find`
//! (always two values) and of `Enumerable#map` (two values when the block
//! `map` was given requires more than one). Those hand the values on to a
//! block that may be a lambda or a Method, so `h.each.find(&->(k, v) { })`
//! and `h.each.map(&method(:two))` work where the pair would be refused,
//! through whatever leads from the method to the yielder: an Enumerator,
//! a Lazy, an `each` that passes its block on, a chain.
extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r#"
    H = {a: 1, b: 2, c: 3}
    S = Struct.new(:a, :b)
    ST = S.new(1, 2)
    # What the block answers, without what differs from run to run: a
    # Lazy is walked, and a Proc (a curried lambda answers one) is named.
    def err
      r = yield
      r = r.first(5) if r.is_a?(Enumerator::Lazy)
      r.is_a?(Array) ? r.map { |x| x.is_a?(Proc) ? :proc : x } : r
    rescue ArgumentError, NoMethodError, TypeError => ex
      [ex.class.to_s, ex.message]
    end
    def two(k, v) = v > 1
    def one(kv) = kv[1] > 1
    def three(k, v, w) = [k, v, w]
    def any(*a) = a
    LAMBDAS = [
      ->(k, v) { v > 1 },
      ->(kv) { kv[1] > 1 },
      ->(k, v = 9) { v == 2 },
      ->(k, v, *w) { [v, w] == [2, []] },
      ->(k, *v) { v == [2] },
      ->(*a) { a == [[:b, 2]] },
      ->(k, v, w) { [v, w] == [2, nil] },
      ->(k, v, w = 7) { [v, w] == [2, 7] },
      -> { false },
    ]
    BLOCKS = LAMBDAS + [
      proc { |k, v| v == 2 },
      proc { |k, v, w| [v, w] == [2, nil] },
      proc { |*a| a == [[:b, 2]] },
      proc { |a| a == [:b, 2] },
      method(:two), method(:one), method(:three), method(:any),
      method(:two).to_proc, :itself, ->(k, v) { v > 1 }.curry,
    ]
    # An `each` that passes its block on, one that forwards everything,
    # and one that calls the block it was given from a block of its own.
    class Pass; include Enumerable; def initialize(h) = @h = h; def each(&b) = @h.each(&b); end
    class Fwd; include Enumerable; def initialize(h) = @h = h; def each(...) = @h.each(...); end
    class Relay; include Enumerable; def initialize(h) = @h = h; def each = @h.each { |*a| yield(*a) }; end
    class Sub < Hash; def each(&b) = super(&b); end
    SUB = Sub.new.merge!(H)
"#;

#[test]
fn find_and_map_through_an_enumerator_of_hash_each() {
    run_test_with_prelude(
        r#"
        BLOCKS.map { |b|
          [err { H.each.find(&b) }, err { H.each_pair.detect(&b) },
           err { H.each.map(&b) }, err { H.each_pair.collect(&b) }]
        }
        "#,
        PRELUDE,
    );
    run_test_with_prelude(
        r#"
        r = []
        H.each.find(&->(k, v) { r << [k, v]; false })
        H.each.map(&->(k, v) { r << [k, v] })
        H.each.find(&->(kv) { r << kv; false })
        H.each.map(&->(k, v, *w) { r << [k, v, w] })
        [r, H.each.find(-> { :none }, &->(k, v) { false }), {}.each.find(&->(k, v) { true }),
         H.to_enum.map(&method(:two)), H.enum_for(:each_pair).find(&->(k, v) { v > 2 })]
        "#,
        PRELUDE,
    );
}

#[test]
fn the_other_methods_keep_the_pair() {
    run_test_with_prelude(
        r#"
        l = ->(k, v) { v > 1 }
        %i[select reject partition group_by min_by max_by sort_by flat_map filter_map count
           all? none? one? find_index take_while drop_while each_entry sum uniq].map { |m|
          [m, err { H.each.__send__(m, &l) }]
        }
        "#,
        PRELUDE,
    );
    run_test_with_prelude(
        r#"
        r = []
        H.each.find { |k, v| r << [k, v]; false }
        H.each.find { |kv| r << kv; false }
        H.each.find { |*a| r << a; false }
        H.each.map { |k, v| r << [k, v] }
        H.each.map { |kv| r << kv }
        H.each.map { |*a| r << a }
        H.each.map { |k, (a, b)| r << [k, a, b] }
        H.each { |k, v| r << [k, v] }
        H.each { |kv| r << kv }
        H.each { |*a| r << a }
        H.each(&->(kv) { r << kv })
        [r, err { H.each(&->(k, v) { }) }, err { H.each_pair(&method(:two)) }]
        "#,
        PRELUDE,
    );
}

#[test]
fn enumerators_made_from_find_and_map() {
    run_test_with_prelude(
        r#"
        l = ->(k, v) { v > 1 }
        m = method(:two)
        [
          err { H.find.find(&l) }, err { H.detect.detect(&l) }, err { H.find.map(&l) }, err { H.find.map(&m) },
          err { H.map.map(&l) }, err { H.collect.collect(&m) }, err { H.map.find(&l) }, err { H.map.find(&m) },
          err { H.each.find.find(&l) }, err { H.each.map.map(&l) }, err { H.each.find.map(&l) },
          err { H.each.map.find(&l) }, err { H.find.find.find(&l) }, err { H.map.map.map(&m) },
          err { H.find.each(&l) }, err { H.map.each(&l) }, err { H.find.each_with_index.to_a },
          err { H.map.with_index(&->(kv, i) { [kv, i] }) },
          err { H.find.map(&->(k, v, w) { }) }, err { H.map.map(&->(k, v, *w) { [k, v, w] }) },
          err { H.map.map(&->(k, v = 5) { [k, v] }) }, err { H.find.find(&->(k, v = 5) { v == 5 }) },
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn hash_any_asks_its_block() {
    run_test_with_prelude(
        r#"
        l = ->(k, v) { v > 1 }
        r = []
        H.any? { |kv| r << kv; false }
        H.any? { |k, v| r << [k, v]; false }
        H.any? { |*a| r << a; false }
        [r, err { H.any?(&l) }, err { H.to_enum(:any?).find(&l) }, err { H.to_enum(:any?).map(&l) },
         err { H.to_enum(:any?).map(&->(kv) { kv }) }, H.any? { |k, v| v == 3 }, H.any? { |k, v| v == 4 }]
        "#,
        PRELUDE,
    );
}

/// `all?`, `any?`, `none?` and `one?` call `each` with a block that
/// takes the values one by one when the block they were given does
/// (`ENUM_BLOCK_CALL`), and hand them on as they come (#3276).
#[test]
fn all_any_none_one_hand_the_values_on() {
    run_test_with_prelude(
        r#"
        l = ->(k, v) { v > 1 }
        w = Pass.new(H)
        %i[all? any? none? one?].map { |m|
          [m] + [H, w, ST.to_enum(:each_pair), SUB, H.each, H.to_enum(:all?)].map { |o|
            [err { o.to_enum(m).find(&l) }, err { o.to_enum(m).map(&l) }, err { o.to_enum(m).map(&->(k, v, *r) { v }) },
             err { o.to_enum(m).find(&->(kv) { kv[1] > 1 }) }, err { o.to_enum(m).map(&:first) },
             err { o.to_enum(m).find { |k, v| v > 1 } }, err { o.to_enum(m).map { |*a| a } },
             err { o.to_enum(m).each_slice(2).to_a }, err { o.to_enum(m).with_index.map(&->(kv, i) { [kv, i] }) }]
          }
        }
        "#,
        PRELUDE,
    );
    // The methods themselves, with every kind of block.
    run_test_with_prelude(
        r#"
        pr = proc { |k, v| v > 1 }
        r = []
        [H, Pass.new(H), [[1, 2], [3, 4]], ST.to_enum(:each_pair), H.each_entry].map { |o|
          [o.all? { |k, v| r << [k, v]; v > 0 }, o.any? { |k, v| v > 1 }, o.none? { |k, v| v > 2 }, o.one? { |k, v| v > 1 },
           o.all? { |kv| r << kv; kv[1] }, o.one? { |*a| r << a; a.size > 1 }, o.all?(&pr), o.any?(&pr), o.none?(&pr),
           o.one?(&pr), err { o.all?(&->(k, v) { v }) }, err { o.one?(&->(kv) { kv }) }, o.all?(&:first), o.none?(&:last),
           o.to_enum(:one?).each(&pr), err { o.to_enum(:none?).each(&->(k, v) { v }) }]
        } << r
        "#,
        PRELUDE,
    );
}

/// What a Proc of the block `map` passes to `each` says of itself: the
/// counts of the block `map` was given, by the rule for a proc (#3277).
#[test]
fn arity_and_parameters_of_the_block_of_map() {
    run_test_with_prelude(
        r#"
        class Shows
          include Enumerable
          def each(&b) = ($seen << [b.arity, b.parameters, b.parameters(lambda: true), b.lambda?]; self)
        end
        def opt2(a, b = 1) = 1
        $seen = []
        o = Shows.new
        [->(k, v, w = 7) { }, ->(k, v = 1) { }, ->(k, v) { }, ->(*a) { }, ->(a, *b) { }, ->(a, k:) { }, ->(a, k: 1) { },
         ->(a, **k) { }, -> { }, method(:opt2), [].method(:push), method(:two), :itself, proc { |a, b = 1| }, proc { |a, *b| },
         ->(k, v) { }.curry].each { |b| o.map(&b); o.collect(&b); o.to_enum.map(&b) }
        o.map { |a, (b, c), d = 1| }
        o.map { |a, *b| }
        o.map { }
        o.map { |a| }
        o.map.with_index { |a, i| }
        $seen
        "#,
        PRELUDE,
    );
}

/// The same for a block of `map` that stands in for another block of
/// `map`, and for a Method that answers through `method_missing`; and
/// what `Hash#each` makes of such a block once it is a Proc.
#[test]
fn arity_of_a_block_of_map_given_a_block_of_map() {
    run_test_with_prelude(
        r#"
        class Shows2
          include Enumerable
          def each(&b) = ($seen << [b.arity, b.parameters, b.lambda?]; self)
        end
        class Nest; include Enumerable; def each(&b) = Shows2.new.map(&b); end
        class NestMoved; include Enumerable; def each(&b) = (pr = proc { 1 }; H.each(&b); pr); end
        class Missing
          def respond_to_missing?(n, p = false) = n == :mm
          def method_missing(n, *a) = n == :mm ? a : super
        end
        $seen = []
        [->(k, v, w = 7) { }, ->(k, v) { }, ->(*a) { }, :itself, proc { |a, b| }, Missing.new.method(:mm)].each { |b|
          Nest.new.map(&b)
          Shows2.new.map(&b)
        }
        Nest.new.map { |a, b| }
        [$seen] + [->(k, v) { v }, ->(k, v = 1) { v }, ->(k, v, *r) { v }, ->(kv) { kv }, proc { |k, v| v },
                   Missing.new.method(:mm), :first].map { |b|
          [err { NestMoved.new.map(&b).size }, err { NestMoved.new.each_entry.map(&b).size },
           err { NestMoved.new.map.map(&b).size }, err { NestMoved.new.to_enum.map.map(&b).size }]
        }
        "#,
        PRELUDE,
    );
}

/// `Kernel#__block_object?`, which `Enumerator::Chain#each` decides by
/// whether to hand its block on as it is: a block written at the call
/// is not an object, anything passed with `&` is.
#[test]
fn block_object_query() {
    let res = run_test_no_result_check(
        r##"
        def asks(&b) = __block_object?
        def from_a_block = [1].map { __block_object? }
        pr = proc { }
        r = [asks, asks { }, asks(&pr), asks(&:itself), asks(&-> { }), asks(&method(:p)), from_a_block { },
             from_a_block(&pr), [1].each_slice(1).map { asks { } }]
        expected = [false, false, true, true, true, true, [false], [true], [false]]
        $stderr.puts r.inspect unless r == expected
        r == expected ? 0 : 1
        "##,
    );
    assert_eq!(res.try_fixnum(), Some(0));
}

#[test]
fn struct_each_pair() {
    run_test_with_prelude(
        r#"
        BLOCKS.map { |b|
          [err { ST.each_pair.find(&b) }, err { ST.each_pair.map(&b) }, err { ST.each_pair(&b).equal?(ST) }]
        }
        "#,
        PRELUDE,
    );
    run_test_with_prelude(
        r#"
        r = []
        ST.each_pair { |k, v| r << [k, v] }
        ST.each_pair { |kv| r << kv }
        ST.each_pair { |*a| r << a }
        ST.each_pair.map { |*a| r << a }
        ST.each_pair.find { |*a| r << a; false }
        [r, err { ST.each_pair.find.find(&->(k, v) { v == 2 }) }, err { ST.each_pair.min_by(&->(k, v) { v }) }]
        "#,
        PRELUDE,
    );
}

/// The variables of the environment differ from one machine to the next,
/// so only what does not depend on them is compared.
#[test]
fn env_each() {
    run_test_with_prelude(
        r#"
        strs = ->(k, v) { k.is_a?(String) && v.is_a?(String) }
        [
          err { ENV.each.find(&strs).map(&:class) }, err { ENV.each_pair.map(&strs).uniq },
          err { ENV.each.find(&->(kv) { true }).size }, err { ENV.each.map(&method(:two)) }.class,
          err { ENV.each.min_by(&strs) }, err { ENV.each(&strs) },
          ENV.each.map { |*a| a.size }.uniq, ENV.each.find { |*a| true }.map(&:class),
          ENV.each { |k, v| break [k.class, v.class] }, ENV.each { |kv| break kv.map(&:class) },
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn lazy() {
    run_test_with_prelude(
        r#"
        l = ->(k, v) { v > 1 }
        [
          err { H.lazy.find(&l) }, err { H.each.lazy.find(&l) }, err { H.lazy.eager.find(&l) },
          err { H.lazy.eager.map(&l) }, err { H.lazy.map(&l).first(2) }, err { H.lazy.select { true }.find(&l) },
          err { H.lazy.select { true }.eager.map(&l) }, err { ST.each_pair.lazy.find(&l) },
          H.lazy.eager.class, H.lazy.eager.size, H.lazy.map { |k, v| v }.eager.to_a,
          H.lazy.eager.map { |*a| a }, H.lazy.select { |k, v| v > 1 }.eager.find { |*a| true },
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn an_each_that_hands_its_block_on() {
    run_test_with_prelude(
        r#"
        [Pass.new(H), Fwd.new(H), Relay.new(H), SUB, Pass.new(Pass.new(H)), Pass.new(H.each),
         Pass.new(ST.each_pair), Pass.new(H).each_entry, Pass.new(H).lazy, SUB.each].map { |o|
          BLOCKS.map { |b| [err { o.find(&b) }, err { o.map(&b) }] }
        }
        "#,
        PRELUDE,
    );
    run_test_with_prelude(
        r#"
        r = []
        w = Pass.new(H)
        w.find { |k, v| r << [k, v]; false }
        w.map { |*a| r << a }
        w.each { |kv| r << kv }
        SUB.map { |k, v| r << [k, v] }
        SUB.map { |*a| r << a }
        [r, err { w.min_by(&->(k, v) { v }) }, err { SUB.select(&->(k, v) { v }) }, SUB.map.class,
         err { SUB.collect(&->(k, v) { v }) }, err { SUB.map(&->(kv) { kv }) }]
        "#,
        PRELUDE,
    );
}

/// A block that reaches the yielder as a Proc is asked as a Proc (`find`'s
/// then takes the pair), which is what an `each` that reads its block
/// parameter before handing it on passes. A block that monoruby made a
/// Proc where it was held, because a frame moved to the heap
/// (`with_index` makes a Proc of the block it is given), is still the
/// block it was.
#[test]
fn a_block_made_a_proc_on_the_way() {
    run_test_with_prelude(
        r#"
        class Asks; include Enumerable; def initialize(h) = @h = h; def each(&b) = (b.arity; @h.each(&b); self); end
        class AsksMap; include Enumerable; def initialize(h) = @h = h; def each(&b) = (b.arity; @h.map(&b); self); end
        class AsksFind; include Enumerable; def initialize(h) = @h = h; def each(&b) = (b.lambda?; @h.find(&b); self); end
        l = ->(k, v) { v > 1 }
        i = ->(kv, i) { i == 1 }
        [
          err { H.each.with_index.find.find(&i) }, err { H.each.with_index.find.map(&->(kv, i) { [kv, i] }) },
          err { H.each.with_index.map.find(&i) }, err { H.each_with_index.find.find(&i) },
          err { Asks.new(H).find(&l) }, err { Asks.new(H).map(&l) }, err { Asks.new(H).map { |*a| a } },
          err { Asks.new(H).find { |*a| a[1] == 2 } }, err { AsksMap.new(H).find(&l) }, err { AsksMap.new(H).map(&l) },
          err { AsksFind.new(H).find(&l) }, err { AsksFind.new(H).map(&l) }, err { Asks.new(H).chain.map(&l) },
          err { Asks.new(H).chain.find(&l) }, err { Asks.new(H).chain.map { |*a| a } }, err { AsksMap.new(H).chain.map(&l) },
        ]
        "#,
        PRELUDE,
    );
}

/// A frame that moves to the heap has its block made a Proc there, in
/// CRuby too (`vm_make_env_each`), and `&b` passes that Proc from then
/// on: `find(&->(k, v) { })` gets the pair and raises. That is a frame
/// with a `proc { }`, a lambda or a `binding` in it, or a block that a
/// method of the program, `Enumerator::Chain#each` or a method of
/// `Enumerator::Lazy` made a Proc of (#3280); the block parameter of a
/// block is a Proc from the start. A block that only monoruby's core
/// made a Proc of (`with_index`, `with_object`) moves the frame in
/// monoruby alone, and the block stays what it was.
#[test]
fn an_each_whose_frame_moved_to_the_heap() {
    run_test_with_prelude(
        r#"
        def keep(&blk) = blk
        def pass = yield
        class Mv; include Enumerable; end
        class MvProc < Mv; def each(&b) = (pr = proc { 1 }; H.each(&b); pr); end
        class MvLambda < Mv; def each(&b) = (l = -> { 1 }; H.each(&b); l); end
        class MvBinding < Mv; def each(&b) = (binding; H.each(&b)); end
        class MvInBlock < Mv; def each(&b) = ([1].each { @x = proc { 2 } }; H.each(&b)); end
        class MvKept < Mv; def each(&b) = (keep { 1 }; H.each(&b)); end
        class MvRead < Mv; def each(&b) = (pr = proc { 1 }; b.arity; H.each(&b); pr); end
        class MvStruct < Mv; def each(&b) = (pr = proc { 1 }; ST.each_pair(&b); pr); end
        class MvNew < Mv; def each(&b) = (Enumerator.new { |y| y << 1 }.first; H.each(&b)); end
        class MvChain < Mv; def each(&b) = (([1].each + [2].each).each { |x| x }; H.each(&b)); end
        class MvLazy < Mv; def each(&b) = ([1].lazy.map { |x| x }.first(1); H.each(&b)); end
        class MvLazySelect < Mv; def each(&b) = ([1].lazy.select { |x| x }.with_index { |x, i| x }.to_a; H.each(&b)); end
        class MvDefine < Mv; define_method(:each) { |&b| H.each(&b) }; end
        class MvDefineStruct < Mv; define_method(:each) { |&b| ST.each_pair(&b) }; end
        class MvProcCall < Mv; def each(&b) = proc { |&c| H.each(&c) }.call(&b); end
        class NoChainObject < Mv; def each(&b) = (([1].each + [2].each).each(&:itself); H.each(&b)); end
        class NoYield < Mv; def each(&b) = (pass { 1 }; H.each(&b)); end
        class NoIndex < Mv; def each(&b) = ([1].each.with_index { |x, i| x }; H.each(&b)); end
        class NoEachIndex < Mv; def each(&b) = ([1].each.each_with_index { |x, i| x }; H.each(&b)); end
        class NoObject < Mv; def each(&b) = ([1].each.with_object([]) { |x, m| x }; H.each(&b)); end
        class NoCore < Mv
          def each(&b)
            [1, 2].group_by { |x| x }; [1].each_slice(1) { |x| x }; [3].sort_by { |x| x }
            [1].each_entry { |x| x }; [1].inject { |a, x| a }; [1].zip([2]) { |x| x }
            {a: 1}.each_with_index { |x, i| x }; [1].each_with_object([]) { |x, m| m }; 3.times.map { |x| x }
            H.each(&b)
          end
        end
        ls = [->(k, v) { v > 1 }, ->(kv) { kv[1] > 1 }, ->(k, v = 9) { v == 2 }, ->(k, v, w) { [k, v, w] },
              ->(*a) { a == [[:b, 2]] }, ->(k, v, *w) { [v, w] == [2, []] }]
        Mv.subclasses.sort_by(&:name).map { |c|
          o = c.new
          [c.name, o.find { |k, v| v == 2 }, o.map { |k, v| v }, o.map { |kv| kv }] + ls.map { |l|
            [err { o.find(&l) }, err { o.map(&l) }, err { o.to_enum.find(&l) }, err { o.each_entry.map(&l) },
             err { o.find.find(&l) }, err { (o.to_enum + []).map(&l) }, err { o.lazy.map(&l).to_a }]
          }
        }
        "#,
        PRELUDE,
    );
}

/// What a Symbol, a Method through `method_missing` and an object with
/// `to_proc` require, where the stand-in of `map` is asked.
#[test]
fn blocks_that_are_not_written_as_blocks() {
    run_test_with_prelude(
        r#"
        class MM
          def respond_to_missing?(*) = true
          def method_missing(name, *a) = a
        end
        o = Object.new
        def o.to_proc = ->(k, v) { v }
        m = MM.new.method(:zz)
        [
          err { H.each.map(&m) }, err { H.each.find(&m) }, err { H.map.map(&m) }, err { H.chain.map(&m) },
          err { H.each.map(&:itself) }, err { H.chain.map(&:itself) }, err { H.map.map(&:itself) },
          err { H.each.map(&o) }, err { H.chain.map(&o) }, err { H.each.find(&o) }, err { ST.each_pair.map(&o) },
        ]
        "#,
        PRELUDE,
    );
}

/// `Enumerator::Chain#each` hands its members the block as a Proc, and
/// the rule for a Proc is another: as many required as allowed.
#[test]
fn chain() {
    run_test_with_prelude(
        r#"
        [H.chain, H.each + {d: 4}.each, H.each.chain(ST.each_pair), H.chain.chain].map { |c|
          BLOCKS.map { |b| [err { c.find(&b) }, err { c.map(&b) }] }
        }
        "#,
        PRELUDE,
    );
    run_test_with_prelude(
        r#"
        r = []
        c = H.chain([[1, 2]])
        c.each { |k, v| r << [k, v] }
        c.each { |kv| r << kv }
        c.each { |*a| r << a }
        c.map { |k, v| r << [k, v] }
        c.find { |*a| r << a; false }
        [r, c.each { }.equal?(c), c.size, H.chain.each(&->(kv) { r << kv }).class]
        "#,
        PRELUDE,
    );
    // A block that is a Proc when the chain gets it, a member whose
    // `each` hands the chain's block on, and one whose frame has moved
    // to the heap by then.
    run_test_with_prelude(
        r#"
        class Moved; include Enumerable; def each(&b) = (pr = proc { 1 }; H.each(&b); pr); end
        r = []
        c = H.each + Pass.new(H).to_enum
        m = Moved.new.to_enum + Moved.new.to_enum
        c.each(&proc { |k, v| r << [k, v] })
        c.each(&proc { |kv| r << kv })
        m.each { |k, v| r << [k, v] }
        [r, c.find(&proc { |k, v| v == 2 }), c.map(&proc { |k, v| [k, v] }), c.map(&proc { |k, v, w| [k, v, w] }),
         err { (H.map + H.find).each(&->(k, v) { r << [k, v]; nil }).size }, err { (H.map + H.find).each(&->(k, v, *w) { }).size },
         err { H.find.chain.each(&->(k, v) { }).size }, err { H.select.chain.each(&->(k, v) { true }).class },
         err { (H.each + H.each).each(&->(k, v) { }).class }, err { (H.map + H.find).each(&method(:two)).class },
         err { ([[1, 2]].each + [3]).each(&:itself).class }, err { (H.each + H.each).each(&->(kv) { break 5 }).class },
         err { l = lambda { |x| return 9 }; ([1].each + [2].each).each(&l).class },
         err { ([1].each + [2].each).each_with_index.map(&->(x, i) { [x, i] }) },
         err { c.each(&method(:two)) }, err { c.each(&method(:any)).equal?(c) }, c.map(&method(:two)), c.map(&:first),
         c.find(&:first), err { m.map(&->(k, v) { v }) }, err { m.find(&->(k, v) { v }) }, err { m.map(&->(k, v = 1) { v }) },
         err { m.map(&->(k, v, *w) { w }) }, m.map { |k, v| v }, m.find { |k, v| v == 2 }, m.map(&method(:two))]
        "#,
        PRELUDE,
    );
}

/// The same `Hash#each` and the same `find` / `map`, compiled for a block
/// of a program first and reached by a stand-in afterwards, and the
/// other way round.
#[test]
fn one_call_site_sees_both_kinds_of_block() {
    run_test_with_prelude(
        r#"
        def walk(h, &b) = h.each(&b)
        def lit(h) = h.each { |k, v| return [k, v] if v > 1 }
        def enum_find(h, &b) = h.each.find(&b)
        def enum_map(h, &b) = h.each.map(&b)
        l = ->(k, v) { v > 1 }
        r = []
        30.times do |i|
          r << lit(H)
          walk(H) { |k, v| r << v }
          r << enum_find(H) { |k, v| v > 1 }
          r << err { enum_find(H, &l) }
          r << err { enum_map(H, &l) }
          r << enum_map(H) { |*a| a.size }
          r << err { Pass.new(H).find(&l) }
          r << Pass.new(H).find { |k, v| v > 2 }
          r << err { walk(H, &l) }
          r << H.find { |k, v| v > 1 }
          r << err { H.find.find(&l) }
          r << H.any? { |k, v| v > 2 }
        end
        r.uniq
        "#,
        PRELUDE,
    );
}
