//! `ObjectSpace.count_objects` and objspace's `count_symbols` and
//! `count_tdata_objects`. The numbers are of monoruby's own heap, so what
//! is compared with CRuby is what they grow by when a program makes a
//! hundred objects of a kind.

use monoruby::tests::*;

/// Each kind of object is counted under CRuby's type for it, also where
/// monoruby keeps it in another way (a Set is a Hash's table, a Mutex or a
/// Random an object of a class written in Ruby).
#[test]
fn count_objects_by_type() {
    run_test_once(
        r##"
        require "monitor"
        cos_struct = Struct.new(:a)
        cos_data = Data.define(:a)
        cos_mutex = Class.new(Thread::Mutex)
        cos_set = Class.new(Set)
        kinds = {
          T_OBJECT: [-> { Object.new }, -> { RuntimeError.new }, -> { Object.new.extend(Comparable) }],
          T_CLASS: [-> { Class.new }], T_MODULE: [-> { Module.new }], T_ICLASS: [-> { Class.new { include Comparable } }],
          T_FLOAT: [-> { 1e300 * 1.5 }], T_BIGNUM: [-> { 2**70 }], T_COMPLEX: [-> { Complex(1, 2) }], T_RATIONAL: [-> { Rational(1, 3) }],
          T_STRING: [-> { "a" * 3 }], T_ARRAY: [-> { [1, 2] }], T_HASH: [-> { { a: 1 } }], T_REGEXP: [-> { Regexp.new("cos") }],
          T_MATCH: [-> { /a/.match("a") }], T_FILE: [-> { File.open("/dev/null") }],
          T_STRUCT: [-> { Range.new(1, 2) }, -> { cos_struct.new(1) }, -> { cos_data.new(a: 1) }],
          T_DATA: [
            -> { proc {} }, -> { Set.new }, -> { cos_set.new }, -> { Time.now }, -> { [].each }, -> { 1.step(3) },
            -> { 1.method(:+) }, -> { Integer.instance_method(:+) }, -> { binding },
            -> { ObjectSpace::WeakMap.new }, -> { ObjectSpace::WeakKeyMap.new }, -> { Fiber.new {} },
            -> { Thread::Mutex.new }, -> { cos_mutex.new }, -> { Thread::Queue.new }, -> { Thread::SizedQueue.new(1) },
            -> { Thread::ConditionVariable.new }, -> { Monitor.new }, -> { ThreadGroup.new }, -> { TracePoint.new(:line) {} },
            -> { Random.new(1) }, -> { Dir.new("/") }, -> { File.stat("/") }, -> { Encoding::Converter.new("UTF-8", "EUC-JP") },
            -> { [].lazy }, -> { [].each + [] }, -> { Enumerator::Product.new([1]) },
          ],
        }
        kinds.map do |type, makers|
          makers.map do |make|
            make.() # what the first one of a kind loads
            GC.start
            GC.disable
            before = ObjectSpace.count_objects
            keep = Array.new(30) { make.() }
            after = ObjectSpace.count_objects
            GC.enable
            keep.each { |x| x.close if x.is_a?(IO) || x.is_a?(Dir) }
            grown = %i[T_OBJECT T_STRUCT T_FILE T_MATCH T_REGEXP].select do |t|
              after.fetch(t, 0) - before.fetch(t, 0) >= 30
            end
            [type, after.fetch(type, 0) - before.fetch(type, 0) >= 30, grown]
          end
        end
        "##,
    );
}

/// `TOTAL` is the free cells and the ones of each type, a type nothing is
/// of is left out, and a dead object is not counted.
#[test]
fn count_objects_totals() {
    run_test_once(
        r##"
        def cos_drop(n) = n.times { Complex(_1, 2) }
        c = ObjectSpace.count_objects
        types = c.reject { |k, _| %i[TOTAL FREE].include?(k) }
        GC.start
        before = ObjectSpace.count_objects.fetch(:T_COMPLEX, 0)
        cos_drop(5000)
        3.times { GC.start }
        after = ObjectSpace.count_objects.fetch(:T_COMPLEX, 0)
        [c.keys.first(2), c[:TOTAL] == c[:FREE] + types.values.sum, c[:FREE] >= 0,
         types.values.all?(&:positive?), types.keys.all? { |k| k.start_with?("T_") },
         after - before < 1000, c.key?(:T_ZOMBIE), c.key?(:T_NODE)]
        "##,
    );
}

/// The Hash a count is stored in: the values it already has become 0, its
/// order and its default stay, and it must be a Hash that can be changed.
#[test]
fn the_hash_of_a_count() {
    run_test_once(
        r##"
        require "objspace"
        o = ObjectSpace
        err = ->(&b) { (b.call; :ok) rescue [$!.class.to_s, $!.message] }
        %i[count_objects count_symbols count_tdata_objects].map do |m|
          h = { x: 5, "y" => :z, TOTAL: "t" }
          sub = Class.new(Hash).new(7)
          [o.send(m, h).equal?(h), h.keys.first(3), h[:x], h["y"], h[:TOTAL] == "t",
           o.send(m, sub).equal?(sub), sub[:nothing],
           err.() { o.send(m, 3) }, err.() { o.send(m, nil) }, err.() { o.send(m, Set[]) },
           err.() { o.send(m, {}.freeze) }, err.() { o.send(m, { x: 1 }.freeze) },
           o.method(m).arity]
        end
        "##,
    );
}

/// The `T_DATA` objects by class: a singleton class and a subclass count
/// for themselves.
#[test]
fn count_tdata_objects_by_class() {
    run_test_once(
        r##"
        require "objspace"
        cos_queue = Class.new(Thread::Queue)
        own = Set.new
        def own.x = 1
        makers = {
          Proc => -> { proc {} }, Set => -> { Set.new }, Time => -> { Time.now }, Enumerator => -> { [].each },
          Method => -> { 1.method(:+) }, Binding => -> { binding }, Thread::Mutex => -> { Thread::Mutex.new },
          cos_queue => -> { cos_queue.new }, Random => -> { Random.new(1) }, own.singleton_class => -> { own },
        }
        makers.values.each(&:call)
        GC.start
        GC.disable
        before = ObjectSpace.count_tdata_objects
        keep = makers.values.map { |make| Array.new(30) { make.() } }
        after = ObjectSpace.count_tdata_objects
        GC.enable
        [makers.keys.map { |c| after.fetch(c, 0) - before.fetch(c, 0) >= 30 },
         after[own.singleton_class], after[Encoding] == Encoding.list.size, after.key?(String), after.key?(Object),
         keep.size]
        "##,
    );
}

/// A new Symbol is counted, as one of a kind or another: monoruby has no
/// Symbol that is ever collected.
#[test]
fn count_symbols_total() {
    run_test_once(
        r##"
        require "objspace"
        before = ObjectSpace.count_symbols
        keep = Array.new(10) { "cos_symbol_#{_1}_#{Process.pid}".to_sym }
        after = ObjectSpace.count_symbols
        sum = ->(c) { c[:mortal_dynamic_symbol] + c[:immortal_symbol] }
        [before.keys, sum.(after) - sum.(before) >= 10, keep.size,
         after[:immortal_symbol] == after[:immortal_dynamic_symbol] + after[:immortal_static_symbol]]
        "##,
    );
}
