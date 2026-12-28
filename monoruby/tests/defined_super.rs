extern crate monoruby;
use monoruby::tests::*;

/// Every place `defined?(super)` can be written in, with a `super` and
/// without one.
#[test]
fn defined_super_shapes() {
    run_test_with_prelude(
        r##"
        [DsShapes.new, DsShapesSub.new].map do |o|
          %i[a none pv pt orig al dm dn mo iff blk lam ie_self ie_other ev args to_s zork zq].map do |m|
            [m, o.send(m)]
          end
        end + [DsShapes.s, DsShapesSub.s, defined?(super)]
        "##,
        r##"
        class DsBase
          def a = 1
          def dm = 1
          def al = 1
          def iff = 2
          def self.s = 3
          private def pv = 1
          protected def pt = 1
        end
        module DsMod
          def mo = 1
        end
        class DsShapes < DsBase
          include DsMod
          def a; defined?(super); end
          def none; defined?(super); end
          def pv; defined?(super); end
          def pt; defined?(super); end
          def orig; defined?(super); end
          alias al orig
          define_method(:dm) { defined?(super) }
          define_method(:dn) { defined?(super) }
          def mo; defined?(super); end
          def iff; defined?(super) ? super + 1 : 0; end
          def blk; [1].map { defined?(super) }[0]; end
          def lam; -> { [defined?(super)] }.call; end
          def ie_self; instance_eval { defined?(super) }; end
          def ie_other; 1.instance_eval { defined?(super) }; end
          def ev; eval("defined?(super)"); end
          def args; defined?(super(1)); end
          def to_s; defined?(super); end
          def respond_to_missing?(*) = true
          def method_missing(name, *) = name == :zork ? defined?(super) : :mm
          def self.s; [defined?(super), super]; end
        end
        class DsShapesSub < DsShapes
          def a; [defined?(super), super]; end
          def none; [defined?(super), super]; end
        end
        "##,
    );
}

/// The answer is a constant in compiled code: it has to go with the
/// hierarchy it was folded under.
#[test]
fn defined_super_follows_the_hierarchy() {
    run_test_once(
        r##"
        class DsH0; end
        class DsH1 < DsH0
          def x; defined?(super) ? super : :none; end
          def loop_x
            i = 0
            r = []
            while i < 400
              v = defined?(super)
              r << v unless r.last.equal?(v)
              i += 1
              yield if i == 350 && block_given?
            end
            r
          end
        end
        class DsH2 < DsH1; end
        o = DsH1.new
        s = DsH2.new
        call = -> { r = nil; 200.times { r = [o.x, s.x] }; r }
        log = [call[]]
        class DsH0; def x = :h0; end
        log << call[]
        class DsH0; undef_method :x; end
        log << call[]
        class DsH0; def x = :again; end
        log << call[]
        class DsH0; remove_method :x; end
        log << call[]
        module DsHM; def x = :mod; end
        class DsH1; include DsHM; end
        log << call[]
        module DsHM; remove_method :x; end
        log << call[]
        class Object; def x = :object; end
        log << call[]
        class Object; remove_method :x; end
        log << call[]
        def s.x; [:singleton, defined?(super), super]; end
        log << call[]
        class DsH1; prepend(Module.new { def x; [:pre, defined?(super), super]; end }); end
        log << call[]
        log << o.loop_x
        log << o.loop_x { DsH0.class_eval { def loop_x = 1 } }
        log << o.loop_x { DsH0.class_eval { remove_method :loop_x } }
        log
        "##,
    );
}

/// "There is no `super`" was compiled in, and then the same body comes to
/// be in the chain twice: the first occurrence has the second for `super`.
/// The second position may be under another name, as the `super` that is
/// called shows too.
#[test]
fn defined_super_of_a_body_met_twice() {
    run_test_once(
        r##"
        module DsTwice; def z; [defined?(super), (super if defined?(super))]; end; end
        class DsT0; include DsTwice; end
        class DsT1 < DsT0; end
        o = DsT1.new
        q = DsT0.new
        call = -> { r = nil; 200.times { r = [o.z, q.z] }; r }
        log = [call[]]
        class DsT1; prepend DsTwice; end
        log << call[]

        class DsN; def a; [defined?(super), (super if defined?(super))]; end; end
        class DsN1 < DsN; end
        n = DsN1.new
        r = nil
        200.times { r = n.a }
        log << r
        class DsN1; define_method(:c, DsN.instance_method(:a)); end
        200.times { r = [n.a, n.c] }
        log << r

        class DsP; def a = :p; end
        class DsP1 < DsP; def a; [:p1, super]; end; end
        class DsP2 < DsP1; end
        n = DsP2.new
        200.times { r = n.a }
        log << r
        class DsP2; define_method(:c, DsP1.instance_method(:a)); end
        200.times { r = [n.a, n.c] }
        log << r
        log
        "##,
    );
}

/// A method that only a refinement defines does not count, an unbound
/// method asks the receiver it is bound to, and a receiver may get a
/// singleton class while the method runs.
#[test]
fn defined_super_of_the_receiver() {
    run_test_once(
        r##"
        class DsR0; end
        module DsRef
          refine(DsR0) { def rf = 1 }
        end
        module DsBound; def bd; defined?(super); end; end
        module DsExt; def g; [:ext, super]; end; end
        class DsR1 < DsR0
          def rf; defined?(super); end
          def g(ext = false)
            before = defined?(super)
            extend(DsExt) if ext
            [before, defined?(super)]
          end
        end
        log = []
        o = DsR1.new
        um = DsBound.instance_method(:bd)
        r = nil
        200.times { r = [o.rf, um.bind_call(3), um.bind_call("s"), o.g] }
        log << r
        class String; def bd = 1; end
        200.times { r = [um.bind_call(3), um.bind_call("s")] }
        class String; remove_method :bd; end
        log << r
        e = DsR1.new
        log << e.g(true) << (e.g(false) rescue $!.class) << o.g
        log
        "##,
    );
}

/// `super if defined?(super)` in methods small enough to run without a
/// frame, where it is a constant and where the frame is needed.
#[test]
fn defined_super_guards() {
    run_test_with_prelude(
        r##"
        o = DsGuard.new
        sum = 0
        i = 0
        while i < 300
          sum += o.yes(i) + o.no(i) + o.dyn(i) + o.blk { |x| x + i }
          i += 1
        end
        [sum, o.yes(1).class, o.str.equal?(o.str), o.str.frozen?, o.str.encoding.to_s]
        "##,
        r##"
        class DsGuard0
          def yes(x) = x
          def dyn(x) = x * 2
          def str = 0
        end
        class DsGuard < DsGuard0
          def yes(x); defined?(super) ? super : 1000; end
          def no(x); defined?(super) ? 1000 : x; end
          define_method(:dyn) { |x| defined?(super) ? x : 1000 }
          def blk; defined?(super) ? 1000 : yield(3); end
          def str; defined?(super); end
        end
        "##,
    );
}
