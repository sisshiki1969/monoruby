//! `private :m` and its relatives in a `refine` block, for a method of the
//! class refined: the refinement gives it a visibility, and its body stays
//! the class's (#3121).
//!
//! Left out, because CRuby 4.0.9 fails on them: `method(:m)` of such a method
//! (it never returns), one taken from a prepended module or, by `send`, a
//! native one (a bogus NotImplementedError), and one the class removed
//! (SystemStackError).

extern crate monoruby;
use monoruby::tests::*;

/// Every form of a call sees the visibility, in compiled code as well.
#[test]
fn calls() {
    run_test_once(
        r##"
        eval(<<~'RUBY', TOPLEVEL_BINDING)
          class RvZ; def inh = :inh; end
          class RvA < RvZ
            attr_accessor :v
            def pt = :pt; def cmp(o) = o.pt; def k(a, k: 1) = [a, k]; def [](i) = i
            private def pr = :pr
          end
          class RvB < RvA; def pt = [:B, super]; end
          class RvOwn < RvA; def k = :own; end
          class RvPub < RvA; public :inh; end
          module RvI; def im = :im; end
          class RvC; include RvI; def self.s = :s; end
          module RvR
            refine(RvA) { protected :pt; private :v=, :k, :[], :inh; public :pr }
            refine(RvI) { private :im }
            refine(RvC.singleton_class) { private :s }
            refine(String) { private :upcase; def zork = [upcase, self.upcase] }
            refine(Integer) { private :succ, :+ }
          end
          $rv = [[RvA.new.k(1), RvA.new[1], 1.succ, 1 + 1]]
          using RvR
          class RvA; def in(o) = o.pt; def fn = [k(1, k: 2), self.k(3), (self.v = 3), inh]; end
          class RvD; def in(o) = o.pt; end
          def rv_try
            yield
          rescue NoMethodError => e
            e.message
          end
          i = 0
          while i < 100
            i = i.next
            a = RvA.new
            r = [
              rv_try { a.pt }, rv_try { a.in(a) }, rv_try { RvD.new.in(a) }, rv_try { a.cmp(a) },
              rv_try { RvB.new.pt }, rv_try { a.k(1) }, rv_try { a.v = 1 }, rv_try { a[1] },
              rv_try { a.v }, rv_try { a.inh }, rv_try { a.pr }, rv_try { a.fn },
              rv_try { a&.k(1) }, rv_try { [a].map(&:inh) }, rv_try { a.send(:k, 1) },
              rv_try { a.public_send(:k, 1) }, rv_try { a.instance_eval { k(1) } },
              rv_try { RvOwn.new.k }, rv_try { RvPub.new.inh }, rv_try { RvC.new.im },
              rv_try { RvC.s }, rv_try { "a".upcase }, rv_try { "a".zork },
              rv_try { 1.succ }, rv_try { 1 + 1 }, a.respond_to?(:k), a.respond_to?(:k, true),
              defined?(a.k), defined?(a.pr)
            ]
          end
          $rv << r
        RUBY
        $rv
        "##,
    );
}

/// The body is the one the class has at the call, from an alias, too.
#[test]
fn body_stays_the_class_s() {
    run_test_once(
        r##"
        eval(<<~'RUBY', TOPLEVEL_BINDING)
          class RvE; def ch = [:ch]; def pu = [:pu]; private def pr = [:pr]; def nw = [:nw]; end
          class RvF < RvE; def ch = [:F, super]; end
          module RvS
            refine(RvE) do
              private :ch
              alias_method :al, :ch
              alias al2 ch
              public :pr
              alias al3 pr
              alias al4 pu
              private :al4
              def nw = [:refined, super]
              private :nw
              alias al5 nw
              public :ch
              private "ch"
              $rvs = [
                [instance_methods(false).sort, private_instance_methods(false).sort],
                %i[al ch al5].map { instance_method(it).original_name },
                (private(:zork) rescue [$!.class, $!.message]),
                (alias_method(:x, :zork) rescue [$!.class, $!.message]),
                private(:ch, :al)
              ]
            end
          end
          using RvS
          names = %i[ch al al2 al3 al4 al5 nw]
          ask = -> { names.map { |m| [m, (RvE.new.public_send(m) rescue $!.class), RvE.new.send(m)] } }
          $rvs << ask.() << RvF.new.ch
          class RvE; def ch = [:new_ch]; def pr = [:new_pr]; end
          $rvs << ask.() << RvF.new.ch
          module RvS2; refine(RvE) { def ch = [:RvS2, super] }; end
          using RvS2
          $rvs << RvE.new.ch << RvF.new.ch
          module RvS3; refine(RvE) { private :ch }; end
          using RvS3
          $rvs << (RvE.new.ch rescue $!.class) << RvE.new.send(:ch)
          module RvS3; refine(RvE) { remove_method :ch }; end
          $rvs << RvE.new.ch
        RUBY
        $rvs
        "##,
    );
}

/// A definition the class loses is lost to the refinement as well.
#[test]
fn removed_from_the_class() {
    run_test_no_result_check(
        r##"
        eval(<<~'RUBY', TOPLEVEL_BINDING)
          class RvG; def ch = :ch; end
          module RvT; refine(RvG) { private :ch }; end
          using RvT
          raise unless RvG.new.send(:ch) == :ch
          class RvG; remove_method :ch; end
          begin
            RvG.new.send(:ch)
          rescue NoMethodError
          else
            raise "still there"
          end
          raise if RvG.new.respond_to?(:ch, true)
        RUBY
        "##,
    );
}

/// What a refinement answers about its methods: its own, then the refined
/// class's.
#[test]
fn reflection() {
    run_test_once(
        r##"
        eval(<<~'RUBY', TOPLEVEL_BINDING)
          class RvZ; def inh = 1; def zz = 1; private def pz = 1; end
          class RvH < RvZ
            def hi = 1; def ch = 1; def un = 1; private def pr = 1; protected def pt = 1
          end
          module RvM; def mm = 1; def m2 = 1; private def mp = 1; end
          $rvr = []
          def rv_show(r)
            names = %i[hi ch un pr pt inh zz pz mm m2 mp to_s puts nosuch]
            obj = Object.instance_methods + Object.private_instance_methods
            $rvr << %i[instance_methods public_instance_methods protected_instance_methods
                       private_instance_methods].map { |l| [r.send(l, false).sort, (r.send(l) - obj).sort] }
            $rvr << names.map { |m|
              [m, %i[method_defined? public_method_defined? protected_method_defined?
                     private_method_defined?].map { |q| [r.send(q, m), r.send(q, m, false)] },
               (r.instance_method(m).owner.inspect rescue $!.class),
               (r.public_instance_method(m).owner.inspect rescue $!.message)]
            }
          end
          module RvU; $c = refine(RvH) {}; $m = refine(RvM) { def m2 = 3 }; end
          rv_show($c); rv_show($m)
          module RvU
            refine(RvH) { private :hi, :inh; public :pr; protected :ch }
            refine(RvM) { private :mm; public :mp }
          end
          rv_show($c); rv_show($m)
          module RvU; refine(RvH) { undef_method :un; private(:un) rescue $rvr << $!.message }; end
          rv_show($c)
          using RvU
          $rvr << [RvH.instance_method(:hi).owner.inspect, RvH.method_defined?(:hi)]
          module RvU2; refine(RvH) { $rvr << instance_method(:hi).owner }; end
        RUBY
        $rvr
        "##,
    );
}

/// `module_function` in a `refine` block finds the class's method, too.
#[test]
fn module_function_of_the_class_s_method() {
    run_test_once(
        r##"
        eval(<<~'RUBY', TOPLEVEL_BINDING)
          class RvK; def mf = [:mf, self.class.name]; end
          module RvV
            refine(RvK) do
              module_function :mf
              $rvk = [mf, private_instance_methods(false), (module_function(:zork) rescue $!.message)]
            end
          end
          using RvV
          $rvk << (RvK.new.mf rescue $!.message)
        RUBY
        $rvk
        "##,
    );
}

/// `undef_method` in a `refine` block undefines the class's method for the
/// calls of the scope, and `super` does not reach it either (#3123).
/// Left out: `send`, `respond_to?`, `method` and other lookups by name, which
/// in CRuby 4.0.9 still reach the class's method.
#[test]
fn undefined_in_a_refinement() {
    run_test_once(
        r##"
        eval(<<~'RUBY', TOPLEVEL_BINDING)
          class RuC
            def un = [:un]; def hi = [:hi]; def cu = un; def ==(o) = :eq
          end
          class RuD < RuC; def un = [:D, super]; end
          class RuE < RuC; end
          class RuF < RuC; public :un; end
          class RuMm < RuC; def method_missing(n, *) = [:mm, n]; end
          module RuI; def im = [:im]; end
          class RuG; include RuI; def self.s = :s; end
          module RuV
            refine(RuC) { undef_method :un; undef hi; undef_method :== }
            refine(RuI) { undef_method :im }
            refine(RuG.singleton_class) { undef_method :s }
            refine(String) { undef_method :upcase }
            refine(Integer) { undef_method :+; undef_method :succ }
          end
          module RuBack
            refine(RuC) { undef_method :un; def un = [:back, super] }
          end
          $ru = [[RuC.new.un, 1 + 2, "a".upcase]]
          using RuV
          class RuC; def cu2 = un; def su2 = self.un; end
          class RuH < RuC; def hi = [:H, super]; end
          def ru_try
            yield
          rescue NameError => e
            e.message[/\A[^\n]*/].sub(/#<.*>/, "obj")
          end
          i = 0
          while i < 100
            i = i.next
            a = RuC.new
            r = [
              ru_try { a.un }, ru_try { a&.un }, ru_try { a.cu }, ru_try { a.cu2 }, ru_try { a.su2 },
              ru_try { RuE.new.hi }, ru_try { RuD.new.un }, ru_try { RuF.new.un }, ru_try { RuH.new.hi },
              ru_try { RuMm.new.un }, ru_try { RuG.new.im }, ru_try { RuG.s }, ru_try { "a".upcase },
              ru_try { 1 + 2 }, ru_try { 1.succ }, ru_try { a == 1 },
            ]
          end
          $ru << r
          using RuBack
          $ru << ru_try { a.un }
        RUBY
        $ru
        "##,
    );
}
