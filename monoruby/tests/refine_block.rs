//! What sees the refinements of a `refine` block: the bodies written in it,
//! the blocks included, and not a body that an `alias` or a
//! `define_method(name, method)` only puts into the refinement (#3114).

extern crate monoruby;
use monoruby::tests::*;

/// The method an alias in `refine` is made of is still the class's own.
#[test]
fn a_body_from_elsewhere() {
    run_test_once(
        r##"
        eval(<<~'RUBY', TOPLEVEL_BINDING)
          class RbY; def hi = :plain; def call_hi = hi; def call2 = hi; def blk = [1].map { hi }; end
          module RbM; def mm = RbY.new.hi; def nn = [1].map { RbY.new.hi }; end
          class RbZ; include RbM; end
          module RbR
            refine(RbY) do
              def hi = :refined
              alias other call_hi
              alias_method :am, :blk
              define_method(:dm, RbY.instance_method(:call2))
              define_method(:nn, RbM.instance_method(:nn))
              def own = hi
              alias own2 own
              def gone = hi
              alias kept gone
              remove_method :gone
            end
          end
          $rb = [RbY.new.call_hi, RbY.new.call2, RbY.new.blk, RbZ.new.mm, RbZ.new.nn]
          module RbUse
            using RbR
            y = RbY.new
            $rb << [y.call_hi, y.other, y.call2, y.dm, y.blk, y.am, y.nn, y.own, y.own2, y.kept, RbZ.new.nn]
          end
        RUBY
        $rb
        "##,
    );
}

/// A block written in a `refine` block is called after it has returned.
#[test]
fn blocks_in_a_refine_block() {
    run_test_once(
        r##"
        eval(<<~'RUBY', TOPLEVEL_BINDING)
          class RcA; def n = :a; end
          class RcB; def n = :b; end
          module RcL
            [RcA, RcB].each do |k|
              refine(k) { def n = [:r, super]; define_method(:nn) { [n, RcA.new.n, RcB.new.n] } }
            end
            $outside = -> { RcA.new.n }
          end
          $rc = [RcA.new.n, RcB.new.n, $outside.call]
          module RcUse; using RcL; 100.times { $x = [RcA.new.nn, RcB.new.nn] }; $rc << $x; end

          # A refinement made later is visible in the earlier block.
          module RcS
            refine(RcA) { $early = -> { RcB.new.n }; $rc << $early.call }
            $rc << $early.call
            refine(RcB) { def n = :rb }
            $rc << $early.call
          end

          # The block starts from what its scope has activated.
          module RcU; refine(String) { def shout = upcase + "!" }; end
          module RcV
            using RcU
            refine(RcA) { define_method(:sh) { "x".shout }; def sh2 = ["y"].map { |s| s.shout } }
          end
          module RcW; using RcV; $rc << RcA.new.sh << RcA.new.sh2; end

          module RcX
            begin
              refine(RcA) { def n = :x; raise "in refine" }
            rescue => e
              $rc << e.message << RcA.new.n
            end
          end
        RUBY
        $rc
        "##,
    );
}

/// `define_method` takes the methods of the refined class and of what it
/// inherits from.
#[test]
fn a_refinement_binds_as_the_refined_class() {
    run_test_once(
        r##"
        eval(<<~'RUBY', TOPLEVEL_BINDING)
          class RdBase; def bb = :bb; end
          class RdDer < RdBase; def dd = :dd; end
          class RdOther; def oo = :oo; end
          $rd = []
          module RdR
            refine(RdDer) do
              define_method(:b2, RdBase.instance_method(:bb))
              define_method(:o2, RdOther.instance_method(:oo)) rescue $rd << [$!.class, $!.message]
            end
            refine(RdBase) do
              define_method(:d2, RdDer.instance_method(:dd)) rescue $rd << [$!.class, $!.message]
            end
          end
          module RdUse; using RdR; $rd << RdDer.new.b2; end
        RUBY
        $rd
        "##,
    );
}
