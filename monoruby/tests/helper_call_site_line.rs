//! A method that an instruction calls through its runtime helper rather
//! than through a send — `[]` / `[]=` and the unary operators off their
//! fast paths, string and regexp interpolation's `to_s`, `case`/`when`'s
//! `===` (`when *list` too), a splat's `to_a`, a multiple assignment's
//! `to_ary`, and the `coerce` of a numeric operator — has the line of
//! that instruction as its caller's, in `caller` and in backtraces, as a
//! send has (#2000; the binary operators were #1982).

extern crate monoruby;
use monoruby::tests::*;

/// The interpreter's paths. Each method keeps its caller's line, the
/// file name stripped. The `coerce` case drops the `Integer#+` /
/// `Float#+` frame CRuby has and monoruby computes without one (#1999).
#[test]
fn caller_line_through_helpers() {
    run_test_once(
        r##"
        strip = ->(l) { l.sub(/\A.*:(\d+:in )/, '\1') }
        $strip = strip
        class B2000
          def [](i) = $strip.(caller(0)[1])
          def []=(i, v); $r = $strip.(caller(0)[1]); end
          def -@ = $strip.(caller(0)[1])
          def +@ = $strip.(caller(0)[1])
          def ! = $strip.(caller(0)[1])
          def ~ = $strip.(caller(0)[1])
          def to_s = ($r = $strip.(caller(0)[1]); "s")
          def ===(o) = ($r = $strip.(caller(0)[1]); true)
          def coerce(o) = ($c = caller(0).map(&$strip).reject { _1.include?("#+") }[1]; [B2000.new, 1])
          def +(o) = caller(0).map(&$strip).reject { _1.include?("Integer#") || _1.include?("Float#") }[1]
          def to_a = ($r = $strip.(caller(0)[1]); [1])
          def to_ary = ($r = $strip.(caller(0)[1]); [1])
        end
        b = B2000.new
        res = []
        res << b[1]
        b[1] = 2; res << $r
        res << -b
        res << +b
        res << !b
        res << ~b
        "#{b}"; res << $r
        "a#{1}#{b}c"; res << $r
        /#{b}/; res << $r
        case 1
        when b then res << $r
        end
        a = [3, b]
        case 1
        when *a then res << $r
        end
        res << (1 + b) << $c
        res << (1.5 + b) << $c
        x = [*b]; res << $r
        x, y = b; res << $r
        x, *y = b; res << $r
        res
        "##,
    );
}

/// What the `[]` / `[]=` helpers call themselves for an Array or a Hash:
/// the index's `to_int`, the key's `hash` (CRuby calls them under
/// `Array#[]` / `Hash#[]`, at the line of the `[]`).
#[test]
fn caller_line_through_index_conversions() {
    run_test_once(
        r##"
        $strip = ->(l) { l.sub(/\A.*:(\d+:in )/, '\1') }
        class I2000
          def to_int = ($r = $strip.(caller(0)[1]); 0)
        end
        class K2000
          def hash = ($r = $strip.(caller(0)[1]); 1)
          def eql?(o) = true
        end
        i = I2000.new
        k = K2000.new
        a = [1, 2]
        h = {}
        res = []
        a[i]; res << $r
        a[i] = 5; res << $r
        h[k] = 1; res << $r
        h[k]; res << $r
        res
        "##,
    );
}

/// The same from compiled code: the helpers the JIT calls (interpolation,
/// `when *list`, a splat, a multiple assignment) and the polymorphic
/// paths that dispatch through the generic helpers (`[]`, `===`).
#[test]
fn caller_line_through_helpers_jit() {
    run_test_with_prelude(
        r##"
        r = nil
        30.times { |i| r = f2000(i.even? ? B2000J.new : C2000J.new) }
        r
        "##,
        r##"
        $strip = ->(l) { l.sub(/\A.*:(\d+:in )/, '\1') }
        class B2000J
          def [](i) = $strip.(caller(0)[1])
          def []=(i, v); $r = $strip.(caller(0)[1]); end
          def -@ = $strip.(caller(0)[1])
          def ! = $strip.(caller(0)[1])
          def to_s = ($r = $strip.(caller(0)[1]); "s")
          def ===(o) = ($r = $strip.(caller(0)[1]); true)
          def coerce(o) = ($c = caller(0).map(&$strip).grep(/f2000/)[0]; [B2000J.new, 1])
          def +(o) = caller(0).map(&$strip).grep(/f2000/)[0]
          def to_a = ($r = $strip.(caller(0)[1]); [1])
          def to_ary = ($r = $strip.(caller(0)[1]); [1])
        end
        class C2000J < B2000J; end
        def f2000(b)
          res = []
          res << b[1]
          b[1] = 2; res << $r
          res << -b
          res << !b
          "#{b}"; res << $r
          /#{b}/; res << $r
          case 1
          when b then res << $r
          end
          a = [b]
          case 1
          when *a then res << $r
          end
          res << (1 + b) << $c
          x = [*b]; res << $r
          x, y = b; res << $r
          res
        end
        "##,
    );
}

/// An error a multiple assignment's or an interpolation's helper raises
/// itself is at the line of the assignment / the literal, not the first
/// line of the frame: the two instructions now carry their node's
/// location.
#[test]
fn helper_error_line() {
    run_test_once(
        r##"
        strip = ->(bt) { bt.map { |l| l.sub(/\A.*:(\d+:in )/, '\1') } }
        class Bad2000
          def to_ary = 1
          def to_s = raise("x")
        end
        b = Bad2000.new
        res = []
        begin
          x, y = b
        rescue => e
          res << strip.(e.backtrace)
        end
        begin
          x = "a#{b}"
        rescue => e
          res << strip.(e.backtrace)
        end
        res
        "##,
    );
}
