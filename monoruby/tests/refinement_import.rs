//! `Refinement#import_methods` makes a method of its own of each one it
//! imports (#3119): the copy sees the refinement, and the module's method,
//! written elsewhere, does not.

extern crate monoruby;
use monoruby::tests::*;

/// *code*, which sets `$ri`, as a file's top level (where `using` is legal).
fn top_level(code: &str) {
    run_test_once(&format!(
        "eval(<<~'RI_RUBY', TOPLEVEL_BINDING, 'ri_fixture.rb', 1)\n{code}\nRI_RUBY\n$ri"
    ));
}

/// Not compared with CRuby: there the two still share their inline caches,
/// and 4.0.9 answers with what the one that ran first resolved.
#[test]
fn the_module_keeps_its_methods() {
    run_test_no_result_check(
        r##"
        eval(<<~'RUBY', TOPLEVEL_BINDING)
          class RiY; def hi = :plain; end
          module RiImp
            def one = RiY.new.hi
            def nest = [1, 2].map { |x| [x].map { |y| [x, y, RiY.new.hi] } }
            def dm = Object.new.instance_eval { def zz = RiY.new.hi; zz }
            def cls = Class.new { def q = RiY.new.hi }.new.q
            def th = Thread.new { RiY.new.hi }.value
            eval "def ev(a) = [a, RiY.new.hi, __LINE__]"
          end
          class RiW; include RiImp; end
          module RiR; refine(RiY) { def hi = :refined; import_methods RiImp }; end
          using RiR
          $ri = [[RiW.new, :plain], [RiY.new, :refined]].map do |o, hi|
            want = [hi, [[[1, 1, hi]], [[2, 2, hi]]], hi, hi, hi, [1, hi, 1]]
            all = -> { [o.one, o.nest, o.dm, o.cls, o.th, o.ev(1)] }
            [want, all]
          end
        RUBY
        60.times do
          $ri.each { |want, all| raise "#{all.()} for #{want}" if all.() != want }
        end
        "##,
    );
}

/// What the copy takes over from the module's method.
#[test]
fn the_copy_is_the_same_method() {
    top_level(
        r##"
          class RiC; def hi = :plain; end
          module RiK
            C = 1
            module Imp
              @@cv = 7
              def con = C
              def cv = @@cv
              def kw(a, b = a + 1, *r, k:, o: b, **kr, &blk) = [a, b, r, k, o, kr, blk&.call]
              def fwd(...) = kw(...)
              def re(s) = s =~ /h(?<n>.)/ ? [$~[:n], $~.begin(0)] : nil
              def rs = (raise "x" rescue "#{$!.message}#{__method__}")
              def ca(x) = case x; in {a: Integer => n} then n; in [*, 3, *] then :three; else :no; end
              def where = [__FILE__, __LINE__, caller_locations(0, 1)[0].lineno]
              def ret; [1, 2].each { |x| return x }; end
              protected def prot = 1
              private def priv = 2
              def both = [priv, prot]
            end
          end
          module RiCR; refine(RiC) { import_methods RiK::Imp }; end
          using RiCR
          c = RiC.new
          $ri = [c.con, c.cv, c.kw(1, k: 2, z: 3) { 5 }, c.fwd(1, k: 0), c.re("xhq"), c.rs,
                 c.ca({a: 3}), c.ca([1, 3, 4]), c.ca(1), c.where, c.ret, c.both]
          $ri << (c.priv rescue $!.class) << (c.prot rescue $!.class)
          i, m = RiCR.refinements[0].instance_method(:kw), RiK::Imp.instance_method(:kw)
          $ri << (i.source_location == m.source_location) << (i.parameters == m.parameters) << i.arity
          $ri << RiCR.refinements[0].instance_methods(false).sort
        "##,
    );
}

/// A refinement of the module made after the import is visible in the copy.
#[test]
fn a_refinement_made_after_the_import() {
    top_level(
        r##"
          module RiLate
            refine(Integer) { import_methods Module.new { def ri_a = "s".ri_b } }
            refine(String) { def ri_b = :late }
          end
          module RiLateUse; using RiLate; $ri = 1.ri_a; end
        "##,
    );
}

/// Two methods written on one line, one inside the other, and one body that
/// two modules import.
#[test]
fn several_imports_of_one_source() {
    top_level(
        r##"
          class RiS; def hi = :plain; end
          module RiS1; def a = RiS.new.hi; def b = Object.new.instance_eval { def c = [:c, RiS.new.hi]; c }; end
          module RiSA; refine(RiS) { def hi = :ra; import_methods RiS1 }; end
          module RiSB; refine(RiS) { def hi = :rb; import_methods RiS1 }; end
          module RiSU; using RiSA; $ri = [RiS.new.a, RiS.new.b]; end
          module RiSV; using RiSB; $ri << RiS.new.a << RiS.new.b; end
        "##,
    );
}

/// A source that is not UTF-8 is not kept byte for byte, so its `def`s are
/// not found again: the body is shared, and runs.
#[test]
fn a_source_in_another_encoding() {
    run_test_once(
        r##"
        path = "/tmp/monoruby_ri_#{$$}.rb"
        File.binwrite(path, "# encoding: euc-jp\nX_RI = '\xA4\xA2'\nmodule RiEuc; def ri_e = ['\xA4\xA4'.encoding.to_s, ri_f]; end\n".b)
        load path
        File.delete(path)
        m = Module.new { refine(Integer) { def ri_f = :f; import_methods RiEuc } }
        $ri_m = m
        eval("using $ri_m; $ri_e = 1.ri_e", TOPLEVEL_BINDING.dup)
        $ri_e
        "##,
    );
}

/// `Coverage` counts the copy as a method of its own, on the lines and the
/// branches of the module's.
#[test]
fn coverage_of_imported_methods() {
    run_test_once(
        r##"
        require "coverage"
        Coverage.start(lines: true, branches: true, methods: true, eval: true)
        eval(<<~'RUBY', TOPLEVEL_BINDING, "ri_cov.rb", 1)
          module RiCovImp
            def a(x)
              if x
                [1].map { |z|
                  z + 1 }
              else
                2
              end
            end
          end
          class RiCovW; include RiCovImp; end
          class RiCovY; end
          module RiCovR
            refine(RiCovY) { import_methods RiCovImp }
          end
          using RiCovR
          RiCovW.new.a(1)
          3.times { RiCovY.new.a(1) }
          RiCovY.new.a(nil)
        RUBY
        r = Coverage.result["ri_cov.rb"]
        [r[:lines], r[:branches], r[:methods].map { |k, v| [k[0].inspect, *k[1..], v] }.sort_by(&:inspect)]
        "##,
    );
}
