extern crate monoruby;
use monoruby::tests::*;

// `super` in a method that a class below aliased under its own name
// (`alias_method :m, :m`, `alias m m`): the alias is an entry of the
// lower class's table for a body whose definition lives further up, and
// `super` starts above the class the *definition* is in, not above the
// class the entry is in. monoruby locates a `super` by where the running
// body sits in the receiver's ancestors, and used to take the alias's
// table for that place, so the body ran once per alias on the way up
// (issue #2593: every `FFI::Buffer.new` initialized twice, since the ffi
// gem's Ruby half aliases the inherited `initialize`).

#[test]
fn alias_method_of_an_inherited_method_under_its_own_name() {
    run_test(
        r#"
        class SnaA; def m(x) = [:A, x]; def o(x) = [:Ao, x]; end
        class SnaB < SnaA
          def m(x) = [:B, x, super(x + 1)]
          def o(x) = [:Bo, x, super(x + 1)]
        end
        class SnaC < SnaB
          alias_method :m, :m
          alias_method :n, :m
        end
        class SnaD < SnaB; alias_method :m, :o; end
        class SnaE < SnaB; alias m m; end
        [SnaC.new.m(0), SnaC.new.n(0), SnaD.new.m(0), SnaE.new.m(0)]
        "#,
    );
}

/// The definition is in a module, or the alias sits on top of a chain of
/// aliases, each in a class of its own.
#[test]
fn alias_of_a_module_method_and_chains_of_aliases() {
    run_test(
        r#"
        class SnaBase; def m(x) = [:Base, x]; end
        module SnaM; def m(x) = [:M, x, super(x + 1)]; end
        class SnaF < SnaBase; include SnaM; alias_method :m, :m; end
        class SnaMid < SnaBase; def m(x) = [:Mid, x, super(x + 1)]; end
        class SnaG < SnaMid; def m(x) = [:G, x, super(x + 1)]; alias_method :m, :m; end
        class SnaH < SnaG; alias_method :m, :m; end
        class SnaI < SnaH; alias_method :m, :m; end
        [SnaF.new.m(0), SnaG.new.m(0), SnaH.new.m(0), SnaI.new.m(0)]
        "#,
    );
}

/// What ffi does: the inherited `initialize` aliased in the subclass, and
/// a zsuper in it.
#[test]
fn aliased_initialize_runs_once() {
    run_test(
        r#"
        class SnaMem
          def initialize(n) = (@log = [[:Mem, n]])
          attr_reader :log
        end
        class SnaBuf < SnaMem
          def initialize(n)
            super
            @log << [:Buf, n]
          end
        end
        class SnaBuf2 < SnaBuf
          alias_method :initialize, :initialize
          private :initialize
        end
        [SnaBuf2.new(3).log, SnaBuf2.instance_method(:initialize).owner]
        "#,
    );
}

/// The class the alias was made from has redefined the method since: the
/// alias still runs the old body, and its `super` still starts above that
/// class.
#[test]
fn alias_of_a_method_redefined_afterwards() {
    run_test(
        r#"
        class SnaRA; def m = [:RA]; end
        class SnaRB < SnaRA; def m = [:RB1, super]; end
        class SnaRC < SnaRB; alias_method :m, :m; alias_method :k, :m; end
        class SnaRB; def m = [:RB2, super]; end
        class SnaRD < SnaRC; def m = [:RD, super]; end
        [SnaRC.new.m, SnaRC.new.k, SnaRB.new.m, SnaRD.new.m]
        "#,
    );
}
