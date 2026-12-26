//! `super` where there is no method (#3149): the body of a script or of a
//! class, or a block of either. CRuby raises a NoMethodError without a name,
//! a receiver or arguments, and never asks `method_missing`.

use monoruby::tests::*;

const REPORT: &str = r##"
        def report
          yield
        rescue NoMethodError => e
          [e.message, e.name, e.args, (e.receiver.inspect rescue $!.class)]
        rescue RuntimeError => e
          e.message
        end
        class SomA
          def foo = :foo
          def inspect = "#<SomA>"
        end
        def kernel_sup = [1].each { super() }
        "##;

#[test]
fn error() {
    run_test_with_prelude(
        r##"
        [
          report { super },
          report { super() },
          report { super(1, 2) },
          report { eval("super", TOPLEVEL_BINDING) },
          report { class SomA; super(); end },
          report { class SomA; super; end },
          report { module SomM; super; end },
          report { class << self; super; end },
          report { class << self; super(); end },
          report { SomA.class_eval { super() } },
          report { SomA.class_eval "super()" },
          report { SomA.new.instance_eval { super } },
          report { [1].each { super } },
          report { Proc.new { super() }.call },
          report { lambda { super() }.() },
          report { Class.new(SomA) { super } },
          report { Fiber.new { super() }.resume },
          report { eval "BEGIN { super() }", TOPLEVEL_BINDING },
          report { defined?(super) },
          report { class SomA; $som = defined?(super()); end; $som },
          report { class << self; $som = defined?(super); end; $som },
        ]
        "##,
        REPORT,
    );
}

/// The call site answers the same each time it runs.
#[test]
fn again() {
    run_test_with_prelude(
        r##"
        class SomB < SomA
          define_method(:nf2) { super }
        end
        r = []
        b = SomB.new
        50.times do
          r << report { super() } << report { b.nf2 } << report { class SomA; super; end }
        end
        i = 0
        while i < 50
          i += 1
          begin
            super
          rescue NoMethodError => e
            r << e.message
          end
        end
        r.uniq
        "##,
        REPORT,
    );
}

/// The name of the class body is not the name of a method: `Kernel` has a
/// method `Integer`, `Kernel#String`, ….
#[test]
fn class_named_as_a_method() {
    run_test_with_prelude(
        r##"
        [report { class String; super(1); end }, report { class String; defined?(super) ? 1 : 2; end }]
        "##,
        REPORT,
    );
}

/// Neither `method_missing` nor a method that can use `super` is affected.
#[test]
fn in_a_method() {
    run_test_with_prelude(
        r##"
        class SomB < SomA
          define_method(:foo) { [super()] }
          define_method(:nf) { super() }
          define_method(:nf2) { super }
          def ev = eval("super()")
          def self.kl = super
        end
        class SomC < SomA
          def method_missing(name, *args) = [:mm, name, args]
          def respond_to_missing?(*) = true
          def sup = super(3)
        end
        b = SomB.new
        [
          b.foo,
          report { b.nf },
          report { b.nf2 },
          report { b.ev },
          report { SomB.kl },
          report { kernel_sup }.first(3),
          report { SomC.new.sup },
          report { SomC.new.instance_eval { super(4) } },
        ]
        "##,
        REPORT,
    );
}
