//! The visibility of an operator the interpreter and the JIT answer without a
//! method call: `private :==` in `String` makes `a == b` an error (#3124), in
//! compiled code as well, while the core library, C in CRuby, goes on using
//! the operator. And a redefined `Hash#[]=` (#3138), which had a fast path
//! nothing turned off.
//!
//! These change basic operations of the whole process, so the script only
//! collects texts, and reports with methods that are still public.

extern crate monoruby;
use monoruby::tests::*;

/// Each operator made private, before and after the loop is compiled.
#[test]
fn private_operators() {
    run_test_once(
        r##"
        res = []
        try = proc { |&b| begin; b.call; rescue NoMethodError => e; e.message; end }
        s = "a"; y = :a; f = 1.5; n = nil; t = true; i = 7; a = [1]; h = {a: 1}
        round = proc {
          [
            try.() { s == s }, try.() { s != s }, try.() { s === s }, try.() { s < s }, try.() { s[0] },
            try.() { y === y }, try.() { f == f }, try.() { f < f }, try.() { f * f }, try.() { -f },
            try.() { n == n }, try.() { n === n }, try.() { !n }, try.() { t == t }, try.() { !t },
            try.() { i == i }, try.() { i * i }, try.() { i & i }, try.() { i << 1 }, try.() { -i }, try.() { i >= i },
            try.() { i != i }, try.() { i[0] },
            try.() { a == a }, try.() { a[0] }, try.() { a[0] = 1 },
            try.() { h == h }, try.() { h[:a] }, try.() { h[:a] = 1 },
            try.() { s.instance_eval { self == self } }, try.() { i.instance_eval { self * self } },
            try.() { case i when 7 then :one end }, try.() { [i].index(7) }, try.() { [s].include?("a") },
          ]
        }
        k = 0
        while k < 100
          r = round.()
          k = k + 1
        end
        res.push(r)
        class String; private :==, :!=, :===, :<, :[]; end
        class Symbol; private :===; end
        class Float; private :==, :<, :*, :-@; end
        class NilClass; private :==, :===, :!; end
        class TrueClass; private :==, :!; end
        class Integer; private :==, :*, :&, :<<, :-@, :>=, :!=, :[]; end
        class Array; private :==, :[], :[]=; end
        class Hash; private :==, :[], :[]=; end
        k = 0
        while k < 100
          r = round.()
          k = k + 1
        end
        res.push(r)
        class Integer; public :==, :*; end
        res.push(round.())
        res
        "##,
    );
}

/// The Ruby-written core calls a private operator of a builtin class as C
/// does.
#[test]
fn core_library_ignores_the_visibility() {
    run_test_once(
        r##"
        class Array; private :[], :[]=, :<<, :size, :empty?, :==; end
        class Hash; private :[], :[]=, :size; end
        class Integer; private :<=>, :<, :+, :==; end
        class NilClass; private :nil?, :==; end
        class VboE; include Enumerable; def each; yield 3; yield 1; yield 2; end; end
        a = [3, 1, 2]; e = VboE.new; r = nil; k = 0
        while k != 50
          r = [
            a.map { |x| x * 2 }, a.select { |x| x > 1 }, a.sort_by { |x| -x }, a.group_by { |x| x % 2 },
            a.min_by { |x| x }, a.partition { |x| x > 1 }, a.sum, a.each_with_index.to_a, a.each_slice(2).to_a,
            e.map { |x| x * 2 }, e.select { |x| x > 1 }, e.sort_by { |x| -x }, e.group_by { |x| x % 2 },
            e.any?, e.count, e.first(2), e.sort, e.find { |x| x > 2 }, e.include?(2),
            {a: 1, b: 2}.map { |x, v| v }, {a: 2, b: 1}.sort_by { |x, v| v }, (1..3).select { |x| x > 1 },
          ]
          k = k.succ
        end
        r
        "##,
    );
}

/// `h[k] = v` calls the program's `Hash#[]=` wherever it runs.
#[test]
fn redefined_hash_index_assign() {
    run_test_once(
        r##"
        def vbo_set(h, v) = h[1] = v
        h = {}
        res = []
        80.times { |i| vbo_set(h, i) }
        class Hash
          def []=(k, v)
            $vbo = $vbo.to_i + 1
            store(k, v)
          end
        end
        res << vbo_set(h, 1) << $vbo
        80.times { |i| vbo_set(h, i) }
        i = 0
        while i < 200
          h[i] = i
          i += 1
        end
        res << $vbo << [1, 2, 3].group_by(&:odd?) << $vbo << h.size
        "##,
    );
}

/// As the redefinition of the operator is, it is reported.
#[test]
fn performance_warning() {
    run_test_once(
        r##"
        $vbo_w = []
        def Warning.warn(m, category: nil) = $vbo_w << [m[/warning.*/], category]
        Warning[:performance] = true
        class String; private :==; end
        class String; private :==; end
        class Hash; private :[]=; end
        class Integer; private :%; end
        Warning[:performance] = false
        $vbo_w
        "##,
    );
}
