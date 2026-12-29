//! Arguments that an iterator passes on: `each_with_index(*args)` of an
//! Array to the `each` it walks with (#3214), and the keywords of
//! `Enumerator::Generator#each` to the generator's body (#3193).

extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r#"
    def t
      yield
    rescue ArgumentError => e
      [e.class, e.message]
    end
    class Fwd < Array
      def each(*a, **k)
        yield [a, k]
        super() { |x| yield x }
      end
    end
    class Plain < Array; end
"#;

/// `Array#each_with_index` is Enumerable's in CRuby: without a block the
/// arguments are recorded, and with one `Array#each` refuses them.
#[test]
fn array_each_with_index() {
    run_test_with_prelude(
        r#"
        a = [3, 4]
        [
          a.method(:each_with_index).arity,
          t { a.each_with_index(1).size },
          t { a.each_with_index(1).inspect },
          t { a.each_with_index(1).to_a },
          t { a.each_with_index(1) { } },
          t { a.each_with_index(k: 1) { } },
          t { a.each_with_index(*[], **{}).to_a },
          t { a.send(:each_with_index, 1, 2) { } },
          t { Plain[3, 4].each_with_index(1) { } },
          t { r = []; [a.each_with_index { |x, i| r << [x, i] }.equal?(a), r] },
        ]
        "#,
        PRELUDE,
    );
}

/// A subclass whose `each` takes arguments gets them.
#[test]
fn array_subclass_each_with_index() {
    run_test_with_prelude(
        r#"
        a = Fwd[3, 4]
        [
          t { r = []; a.each_with_index(1, 2, z: 1) { |x, i| r << [x, i] }; r },
          t { r = []; a.each_with_index { |x, i| r << [x, i] }; r },
          t { a.each_with_index(1).to_a },
          t { a.each_with_index(1).size },
        ]
        "#,
        PRELUDE,
    );
}

/// The keywords of a direct call are the body's keywords; a Hash stays an
/// argument.
#[test]
fn generator_each_keywords() {
    run_test_with_prelude(
        r#"
        h = { q: 1 }
        g = Enumerator::Generator.new { |y, *a, **k| [a, k] }
        [
          g.each(1, k: 3) { },
          g.each(k: 3) { },
          g.each(1, "s" => 2) { },
          g.each(1, **h) { },
          g.each(*[1], **h) { },
          g.each(1, **{}) { },
          g.each({ k: 3 }) { },
          g.each(1, h) { },
          g.each(*[1, h]) { },
          g.each(k: 1),
          g.send(:each, 1, k: 3) { },
          g.method(:each).call(1, k: 3) { },
          g.to_enum(:each, 1, k: 3).each { },
          # the Enumerator records a Hash
          Enumerator.new { |y, *a, **k| [a, k] }.each(1, k: 3) { },
        ]
        "#,
        PRELUDE,
    );
}

/// Bodies with other parameters: named keywords, none at all, a lambda.
#[test]
fn generator_each_keywords_bound_by_the_body() {
    run_test_with_prelude(
        r#"
        h = { k: 3 }
        g = Enumerator::Generator
        named = g.new { |y, a, k: 9| [a, k] }
        rest = g.new { |y, *a| [a, a.last.equal?(h)] }
        strict = g.new(->(y, a, k:) { [a, k] })
        [
          t { named.each(1, k: 3) { } },
          t { named.each(1, z: 3) { } },
          t { named.each(h) { } },
          t { rest.each(1, k: 3) { } },
          t { rest.each(**h) { } },
          t { rest.each(h) { } },
          t { strict.each(1, k: 3) { } },
          t { strict.each(1, h) { } },
          t { g.new(->(y, a) { a }).each(k: 3) { } },
        ]
        "#,
        PRELUDE,
    );
}

/// One call site, compiled, with and without keywords in turns.
#[test]
fn generator_each_keywords_compiled() {
    run_test(
        r#"
        g = Enumerator::Generator.new { |y, *a, **k| y << a.size << k.size; [a, k] }
        s = 0
        r = nil
        120.times do |i|
          r = i.odd? ? g.each(1, k: i) { |x| s += x } : g.each(i) { |x| s += x }
          g.each { |x| s += x }
        end
        [s, r, g.each(7) { }]
        "#,
    );
}

/// A `ruby2_keywords` method called with positional arguments alone takes
/// them as they are, a flagged Hash included.
#[test]
fn ruby2_keywords_method_positional_arguments() {
    run_test_with_prelude(
        r#"
        h = { k: 1 }
        flagged = r2k(k: 1).last
        res = [r2k, r2k(1, 2), opt(1), opt(1, 2, 3), r2k(h).last.equal?(h)]
        res << [h, r2k(h).last, flagged, r2k(flagged).last].map { |x| Hash.ruby2_keywords_hash?(x) }
        res << show(*r2k(1, k: 2)) << show(*r2k(1, h)) << show(*r2k(flagged))
        res << begin; opt; rescue ArgumentError => e; e.message; end
        res
        "#,
        r#"
        ruby2_keywords def r2k(*a) = a
        ruby2_keywords def opt(x, y = 5, *a) = [x, y, a]
        def show(*a, **k) = [a, k]
        "#,
    );
}

/// `Enumerable#to_a`, `#entries` and `#reverse_each` call `each` with the
/// keywords they were given as keywords, and a Hash as an argument (#3231).
#[test]
fn enumerable_to_a_keywords() {
    run_test_with_prelude(
        r#"
        c = Args.new
        h = { k: 3 }
        res = %i[to_a entries].flat_map do |m|
          [
            c.send(m), c.send(m, 1), c.send(m, 1, k: 3), c.send(m, **h),
            c.send(m, h), c.send(m, 1, "s" => 2), c.send(m, **{}),
          ]
        end
        res << c.to_a(1, k: 3) << c.entries(1, k: 3) << c.to_a(1, h) << c.to_a(*[1], **h)
        res << [].tap { |r| c.reverse_each(1, k: 3) { |x| r << x } }
        res << [].tap { |r| c.reverse_each(1, h) { |x| r << x } }
        res << c.reverse_each { }.equal?(c)
        [
          c.reverse_each, c.reverse_each(1), c.reverse_each(1, k: 3),
          c.reverse_each(1, h), c.reverse_each(k: 3), c.reverse_each(**{}),
        ].each { |e| res << e.to_a << e.size << e.inspect }
        res << t { [1].reverse_each(k: 1) { } } << h
        res
        "#,
        ARGS,
    );
}

const ARGS: &str = r#"
    def t
      yield
    rescue ArgumentError, TypeError => e
      [e.class, e.message]
    end
    class Args
      include Enumerable
      def each(*a, **k)
        yield [a, k]
        yield 2
      end
      def inspect = "args"
    end
    def m(*a, **k) = yield([a, k])
    def inspect = "main"
"#;

/// The same through a method that is a C function: the keywords reach it
/// as `rb_scan_args` keywords.
#[test]
fn enumerable_to_a_keywords_of_an_io() {
    run_test(
        r#"
        require "stringio"
        class << self
          ruby2_keywords def r2k(s, *a) = s.each(*a) { |x| ($r ||= []) << x }
          ruby2_keywords def r2k1(s, x, *a) = s.each(x, *a) { |x| ($r ||= []) << x }
        end
        io = -> { StringIO.new("a\nb\n") }
        $r = []
        res = [
          io.().to_a(chomp: true), io.().entries("b", chomp: true), io.().to_a("b"),
          io.().reverse_each(chomp: true).to_a, io.().each_entry(chomp: true).inspect[/:each.*/],
        ]
        r2k(io.(), chomp: true); r2k(io.()); r2k1(io.(), "b", chomp: true)
        res << $r
        res << begin; r2k(io.(), { chomp: true }); rescue TypeError => e; e.message; end
        File.open("/dev/null") do |f|
          res << f.to_a(chomp: true)
          res << begin; f.each_line("b", {}, 1) { }; rescue ArgumentError => e; e.message; end
        end
        res
        "#,
    );
}

/// `Enumerator#each` with arguments: they go behind the recorded ones,
/// whose keywords are a Hash from then on (#3232).
#[test]
fn enumerator_each_with_arguments() {
    run_test_with_prelude(
        r#"
        q = to_enum(:m, 1, k: 3)
        res = [
          q.each(5).to_a, q.each(5, z: 1).to_a, q.each(z: 1).to_a, q.each(5).each(6).to_a,
          q.each(5).inspect, q.each(5, z: 1).inspect, q.each(5).size,
          q.each(**{}).equal?(q), q.each.equal?(q), q.to_a, q.to_a(7, y: 1), q.inspect,
        ]
        q.each(5, z: 1) { |x| res << x }
        res << to_enum(:m, 1, k: 3) { 9 }.each(5).size
        res
        "#,
        ARGS,
    );
}

/// It works on a copy, made as `dup` makes one.
#[test]
fn enumerator_each_with_arguments_copies() {
    run_test_with_prelude(
        r#"
        class Sub < Enumerator
          attr_accessor :v
          def initialize_copy(o)
            super
            ($log ||= []) << :copy
          end
        end
        $log = []
        s = Sub.new(3) { |y, *a| y << a }
        s.v = 5
        x = s.each(1)
        res = [x.class, x.to_a, x.size, s.size, x.v, s.to_a]
        s.each(1) { |v| res << v }
        res << $log.size
        res << s.freeze.each(1).frozen?
        e = Enumerator.new { |y, *a| y << a << 2 }
        e.next
        res << t { e.each(1) } << t { e.each(1) { } } << t { e.each { } .class }
        e.rewind
        res << t { e.each(1).to_a }
        2.times { e.next }
        begin; e.next; rescue StopIteration; end
        res << t { e.each(1).to_a }
        res << t { Enumerator.allocate.each(1) } << t { 1.step(5).each(1) }
        res
        "#,
        ARGS,
    );
}

/// A last argument that is a Hash of Symbol keys reads as keywords,
/// however it was passed.
#[test]
fn enumerator_inspect_last_hash() {
    run_test_with_prelude(
        r#"
        h = { k: 3 }
        es = [
          to_enum(:m, {}), to_enum(:m, 1, {}), to_enum(:m, { k: nil, j: :v, s: "x" }),
          to_enum(:m, h, 2), to_enum(:m, 1, { "a" => 1, b: 2 }), to_enum(:m, 1, h),
          to_enum(:m, 1, k: 3), to_enum(:m, "a" => 1), [1].each_entry(k: 1),
          [1].each_entry(1, h), [1].each_with_index(k: 1), [1].each_slice(2),
        ]
        l = Args.new.lazy
        es.push(l.to_enum(:m, {}), l.to_enum(:m, 1, { k: nil, j: :v }), l.to_enum(:m, h, 2),
                l.each_entry(1, k: "s"), l.each_slice(2))
        es.map(&:inspect)
        "#,
        ARGS,
    );
}

/// `Enumerator::Chain#each` hands its arguments to every member.
#[test]
fn enumerator_chain_each_with_arguments() {
    run_test_with_prelude(
        r#"
        c = to_enum(:m) + to_enum(:m, 1, k: 2)
        r = []
        res = [c.each(5, z: 1) { |x| r << x }.equal?(c), r]
        res << c.each(5).to_a << c.each(5).size << c.each(5).class << c.each(z: 1).to_a
        res << c.to_a(3, k: 1) << c.each_entry(3, k: 1).to_a << c.reverse_each(4, k: 7).to_a
        res << c.to_a << c.size << t { ([1].each + [2]).each(1) { } }
        res << c.method(:each).arity
        res
        "#,
        ARGS,
    );
}

/// A Lazy with arguments, and what is chained on top of it.
#[test]
fn enumerator_lazy_each_with_arguments() {
    run_test_with_prelude(
        r#"
        l = Args.new.lazy
        [
          l.each(1).to_a, l.each(1, k: 2).force, l.force(1, k: 2), l.to_a(1, k: 3),
          l.each(1).map { |x| [x] }.to_a, l.each(1).select { |x| x != 2 }.first(1),
          l.map { |x| [x] }.each(1).to_a, l.flat_map { |x| [x] }.each(1).to_a,
          l.each(1).inspect, l.each(1).each(2, z: 1).inspect, l.each_slice(2).each(1).inspect,
          l.each(1).map { |x| x }.inspect, l.each_entry(1, k: 2).to_a, l.eager.to_a(1),
          l.each(1).size, l.inspect, l.to_enum(:each, 1, k: 2).to_a, l.to_enum(:each, 1, { k: 2 }).to_a,
          l.reverse_each(1, k: 2).to_a,
        ]
        "#,
        ARGS,
    );
}

/// `to_set` with a class, arguments and a block, on Set, on Enumerable and
/// on Range, and the warnings (#3233).
#[test]
fn to_set_arguments() {
    run_test_with_prelude(
        r#"
        res = [Set[1, 2], S2[1, 2], [1, 2], 1..2].map do |x|
          [
            t { [x.to_set.class, x.to_set.equal?(x)] },
            t { [x.to_set(Set).class, x.to_set(Set).equal?(x)] },
            t { [x.to_set(S2).class, x.to_set(S2).to_a, x.to_set(S2).equal?(x)] },
            t { x.to_set(S3, 5).a },
            t { x.to_set(Set, 1, 2) },
            t { [x.to_set { |v| v * 2 }.to_a, x.to_set(S2) { |v| v * 2 }.to_a] },
            t { x.to_set(nil) },
            t { x.to_set(k: 1) },
            t { x.to_set(Set, k: 1) },
          ]
        end
        res << t { (1..).to_set } << t { (1..).to_set(S2) }
        x = Set.new.compare_by_identity
        res << x.to_set(S2).compare_by_identity? << x.to_set(Set).equal?(x)
        res
        "#,
        TO_SET,
    );
}

const TO_SET: &str = r#"
    $VERBOSE = nil
    def t
      yield
    rescue ArgumentError, TypeError, NoMethodError, RangeError => e
      [e.class, e.message]
    end
    class S2 < Set; end
    class S3 < Set
      attr_reader :a
      def initialize(e, a) = (super(e); @a = a)
    end
"#;

#[test]
fn to_set_warnings() {
    run_test_once(
        r#"
        $log = []
        def Warning.warn(m, **k) = $log << [m[/\d+: .*/], k]
        s2 = Class.new(Set)
        run = -> do
          Set[1].to_set(s2)
          [1].to_set(s2)
          (1..2).to_set(Set)
          Set[1].to_set { |x| x }
          (1..2).to_set { |x| x }
          [1].to_set
          Set[1].to_set
          $log << :-
        end
        verbose = $VERBOSE
        [[nil, true], [false, false], [false, true], [true, false], [true, true]].each do |v, d|
          $VERBOSE = v
          Warning[:deprecated] = d
          run.()
        end
        $VERBOSE = verbose
        Warning[:deprecated] = false
        class << Warning; remove_method :warn; end
        $log
        "#,
    );
}
