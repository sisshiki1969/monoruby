//! The methods CRuby writes in C read the receiver itself (`RHASH_SIZE`,
//! `RANGE_BEG`, `rb_block_given_p()`); monoruby writes many of them in
//! Ruby (`builtins/*.rb`), and what a subclass or a program defines as
//! `size`, `begin` or `block_given?` must be no part of them either
//! (#3186, #3195). Where CRuby does call a method of the receiver — `each`
//! under Enumerable, `size` for Enumerable's Enumerators — so does
//! monoruby.

extern crate monoruby;
use monoruby::tests::*;

/// `ro_hits(base, args, names, ops) { new instance }`: for each of *names*
/// defined on a subclass of *base*, the *ops* which called it. Each op is
/// called with each of *args*, without a block and with one.
const HITS: &str = r##"
    class ROHit < Exception; end
    def ro_hits(base, args, names, ops)
      block = ->(*a) { true }
      names.to_h do |name|
        cls = Class.new(base) do
          define_method(name) { |*a, **kw, &b| $ro_on ? raise(ROHit) : super(*a, **kw, &b) }
        end
        hits = ops.product(args, [nil, block]).filter_map do |op, arg, blk|
          obj = yield(cls)
          arg = arg.map(&:dup)
          begin
            $ro_on = true
            r = obj.__send__(op, *arg, &blk)
            r.size if Enumerator === r
            nil
          rescue ROHit
            "#{op}#{arg}#{blk ? '{}' : ''}"
          rescue StandardError
            nil
          ensure
            $ro_on = false
          end
        end
        [name, hits]
      end
    end
    "##;

#[test]
fn array_methods_and_an_overridden_helper() {
    run_test_with_prelude(
        r##"
        ro_hits(Array, [[], [1], [[1]]],
                %i[block_given? size frozen? to_enum loop nil? length [] []= Rational caller_locations],
                %i[each each_index map map! collect select select! reject! keep_if
                   delete_if sort_by! index rindex find_index find count sum any? all? none? one?
                   take_while drop_while bsearch bsearch_index permutation combination
                   repeated_permutation repeated_combination product uniq first last
                   flat_map inject min max minmax to_set fill delete fetch]) { |c| c.new([3, 1, 2]) }
        "##,
        HITS,
    );
}

#[test]
fn hash_methods_and_an_overridden_helper() {
    run_test_with_prelude(
        r##"
        ro_hits(Hash, [[], [1], [{ 1 => 6 }], [1, 2]],
                %i[block_given? size empty? each to_a [] []= key? fetch delete dup default default=
                   default_proc compare_by_identity? frozen? method nil? to_enum warn],
                %i[each each_pair each_key each_value to_h any? map collect find detect flat_map min_by
                   transform_keys transform_keys! transform_values transform_values! slice except
                   compact compact! flatten to_a fetch_values dig invert select reject filter_map
                   each_with_object to_set]) { |c| h = c.new; h[1] = 2; h[3] = nil; h }
        "##,
        HITS,
    );
}

/// Methods that are Enumerable's in CRuby walk the Hash's own `each`.
#[test]
fn hash_enumerable_methods_over_an_own_each() {
    run_test_with_prelude(
        r##"
        h = ROEach.new
        h[:a] = 1
        [h.all? { |x| x == :x }, h.all? { |k, v| v.nil? }, h.count, h.count(:x), h.count { |x| x },
         h.each_with_object([]) { |x, acc| acc << x }, h.map { |x| x }, h.find { |x| x },
         h.any? { |k, v| v == 1 }, h.to_a, h.flatten, h.to_h, h.compact, h.sort_by { |x| x.to_s },
         h.reverse_each.to_a]
        "##,
        r##"
        class ROEach < Hash
          def each
            yield :x
            yield :y
            self
          end
        end
        "##,
    );
}

#[test]
fn range_methods_and_an_overridden_endpoint() {
    run_test_with_prelude(
        r##"
        ro_hits(Range, [[], [2], [1..2]],
                %i[block_given? begin end exclude_end? size to_a step to_enum nil?],
                %i[each map flat_map select reject to_a sum count min max minmax first last size step %
                   cover? include? === == eql? overlap? reverse_each bsearch inject each_slice
                   each_with_index sort find to_set]) { |c| c.new(1, 4) }
        "##,
        HITS,
    );
}

#[test]
fn struct_and_set_methods_and_an_overridden_size() {
    run_test_with_prelude(
        r##"
        struct = ro_hits(Struct.new(:a, :b), [[], [0], [:a], ["b", 1]],
                         %i[block_given? size to_a frozen? nil? to_enum],
                         %i[each each_pair to_a values [] []= dig values_at select filter map sum sort
                            reverse_each each_with_index first find to_set]) { |c| c.new(1, 2) }
        set = ro_hits(Set, [[], [1], [Set[1]]],
                      %i[block_given? size to_a nil? to_enum],
                      %i[each map select! reject! divide classify sort reverse_each first find
                         include? | & to_set]) { |c| c.new([1, 2]) }
        [struct, set]
        "##,
        HITS,
    );
}

#[test]
fn string_methods_and_an_overridden_helper() {
    run_test_with_prelude(
        r##"
        ro_hits(String, [[], ["c"], ["11"]],
                %i[block_given? bytesize getbyte bytesplice length ascii_only? <=> to_enum],
                %i[each_byte clear upto]) { |c| c.new("8") }
        "##,
        HITS,
    );
}

/// The enumerator a method makes without a block counts the receiver
/// itself, or asks `size` where CRuby's Enumerable does.
#[test]
fn enumerator_size_of_a_receiver_with_its_own_size() {
    run_test_with_prelude(
        r##"
        h = ROSizeH.new.merge!(1 => 2)
        s = ROSizeS.new(1, 2)
        z = ROSizeZ.new([1, 2, 3])
        r = ROSizeR.new(1, 4)
        [h.each, h.each_key, h.transform_values, h.select, h.map, h.each_with_object(1),
         s.each, s.each_pair, s.select, s.map, z.each, z.select!, z.map, r.each, r.map, r.flat_map,
         r.each_slice(2)].map(&:size)
        "##,
        r##"
        class ROSizeH < Hash; def size = 42; end
        class ROSizeS < Struct.new(:a, :b); def size = 42; end
        class ROSizeZ < Set; def size = 42; end
        class ROSizeR < Range; def size = 42; end
        "##,
    );
}

/// `block_given?` of the program, everywhere: only its own calls see it.
#[test]
fn program_wide_block_given() {
    run_test_with_prelude(
        r##"
        o = RoBg.new
        [o.each.to_a, o.map { |x| x + 1 }, o.each_slice(1).to_a, o.asks, o.asks { },
         [1, 2].each_slice(1).to_a]
        "##,
        r##"
        class RoBg
          include Enumerable
          def block_given? = false
          def each
            return to_enum unless defined?(yield)
            yield 1
            yield 2
          end
          def asks = block_given?
        end
        "##,
    );
}

/// #3195: the conversions are `rb_Rational` / `rb_Complex` / `rb_Float`.
#[test]
fn numeric_conversions_and_the_programs_constructors() {
    run_test_with_prelude(
        r##"
        [3.to_r, 3.rationalize, 3.to_c, nil.to_r, nil.rationalize, nil.to_c, 3.quo(2), 3.i,
         1.5.coerce(2), 3.coerce(1.5), 3r.coerce(2), 3r.coerce(1i), 0.3r.rationalize(1/10r),
         3.coerce("2.5"), RoNum.new.coerce(2.5),
         (Rational(1, 2) rescue $!.message), (Complex(1) rescue $!.message), (Float(1) rescue $!.message)]
        "##,
        r##"
        class RoNum < Numeric; def to_f = 7.5; end
        class Object
          def Rational(*) = raise("own Rational")
          def Complex(*) = raise("own Complex")
          def Float(*, **) = raise("own Float")
        end
        "##,
    );
}

/// #3210: what kind of Hash the copying methods answer.
#[test]
fn class_of_a_hash_made_from_a_hash() {
    run_test_with_prelude(
        r##"
        fill = ->(h) { h[:a] = 1; h["b"] = nil; h[3] = 3; h }
        hashes = [fill[{}], fill[Hash.new(9)], fill[Hash.new { 8 }], fill[RoHash.new], fill[RoHash.new(9)],
                  fill[RoHash.new { 7 }], fill[RoHash.new(5)].compare_by_identity, RoHash.new(4),
                  fill[RoHash.new(5)].freeze]
        hashes.map do |h|
          [h.compact, h.to_h, h.except(:a), h.except, h.slice(:a, 3, :zz), h.transform_keys(&:to_s),
           h.transform_values(&:to_s), h.select { true }, h.reject { false }].map do |r|
            [r.class, r, r.default, !!r.default_proc, r.compare_by_identity?, r.instance_variables,
             r.frozen?, r.equal?(h)]
          end
        end + [$ro_copies]
        "##,
        r##"
        $ro_copies = 0
        class RoHash < Hash
          def initialize(...)
            super
            @iv = 1
          end
          def initialize_copy(o)
            $ro_copies += 1
            super
          end
        end
        "##,
    );
}

#[test]
fn hash_fetch_values_and_compact_bang() {
    run_tests(&[
        r#"{a: 1, b: 2}.fetch_values(:b, :a)"#,
        r#"{a: 1}.fetch_values(:b, :a, :c) { |k| k.to_s * 2 }"#,
        r#"{a: 1}.fetch_values(:b) { |k| break k }"#,
        r#"{a: 1}.fetch_values"#,
        r#"begin; {a: 1}.fetch_values(:a, :b); rescue KeyError; [$!.message, $!.key, $!.receiver]; end"#,
        r#"h = {a: nil, b: 1, c: nil}; [h.compact!.equal?(h), h, h.compact!, h.keys]"#,
        r#"h = (1..20).to_h { |x| [x, x.odd? ? nil : x] }; h.compact!; h[1] = 0; [h, h.size, h.first]"#,
        r#"h = {a: nil, b: 1}; h.each { h.compact! }; h"#,
        r#"Hash.new.freeze.compact! rescue $!.message"#,
        r#"h = {1 => 2, 3 => 4}; h.transform_keys({1 => 3}) { |k| k * 10 }"#,
        r#"h = {1 => 2, 3 => 4}; h.transform_keys!({1 => 3}) { |k| k * 10 }"#,
        r#"h = {1 => 2, 3 => 4}; h.transform_keys!({1 => nil}); h"#,
    ]);
}

/// The loops that yield stop for no exception of the block's.
#[test]
fn stop_iteration_from_a_block_is_not_swallowed() {
    run_test(
        r##"
        [-> { [1, 2, 3].permutation(2) { raise StopIteration } },
         -> { [1, 2, 3].combination(2) { raise StopIteration } },
         -> { [1, 2].repeated_permutation(2) { raise StopIteration } },
         -> { [1, 2].repeated_combination(2) { raise StopIteration } },
         -> { (1.0..).step(0.5) { raise StopIteration } },
         -> { (1..).step(2) { raise StopIteration } },
         -> { 1.0.step(by: 0.5) { raise StopIteration } },
         -> { (..3).reverse_each { raise StopIteration } },
         -> { (0..).bsearch { raise StopIteration } }].map do |f|
          f.call
          :swallowed
        rescue StopIteration
          :raised
        end
        "##,
    );
}
