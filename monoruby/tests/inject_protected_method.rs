//! `inject(sym)` and a protected method (#2654).
//!
//! CRuby's `inject(:name)` calls with `rb_funcallv_public`, whose protected
//! check is made against the `self` of the frame that calls — the receiver
//! of `inject`. A protected method is therefore callable when that receiver
//! is of the owner's kind, as in a call written inside the method, and
//! refused (through `method_missing`) for any other receiver. A private
//! method is refused either way. `Enumerable#inject` is Ruby here and says
//! `public_send`, which a core method's frame gets with that rule;
//! `Kernel#public_send` written by a program still refuses every protected
//! method.
extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r#"
    class V
      include Enumerable
      attr_reader :v
      def initialize(v, kids = []) = (@v = v; @kids = kids)
      def each(&b) = @kids.each(&b)
      protected def -(o) = V.new(@v - o.v)
      protected def plus(o) = V.new(@v + o.v)
      private def priv(o) = V.new(@v + o.v)
    end
    class W < V; end
    # Enumerable, but not a V.
    class E
      include Enumerable
      def initialize(*a) = @a = a
      def each(&b) = @a.each(&b)
    end
    module M
      protected def mplus(o) = self.class.new(v + o.v)
    end
    class V; include M; end
    class A < Array
      attr_accessor :n
      def self.of(n) = new.tap { |a| a.n = n }
      protected def plus(o) = A.of(n + o.n)
    end
    # A refused call goes to `method_missing`.
    class MM
      def initialize(v) = @v = v
      protected def plus(o) = MM.new(0)
      def method_missing(name, *args) = [name, args.size]
    end
    def err
      r = yield
      V === r ? r.v : r
    rescue NoMethodError
      [$!.class, $!.message]
    end
"#;

#[test]
fn enumerable_inject_calls_a_protected_method_of_the_receivers_kind() {
    run_test_with_prelude(
        r#"
        t = V.new(0, [V.new(5), V.new(2)])
        [
          t.inject(:-).v, t.inject(:plus).v, t.reduce(:plus).v, t.inject("plus").v,
          t.inject(V.new(10), :plus).v, t.inject(V.new(10), "plus").v,
          # The owner is a module the receiver includes.
          t.inject(:mplus).v,
          # The receiver is of a subclass of the owner.
          W.new(0, [V.new(5), V.new(2)]).inject(:plus).v,
          # One element: no call at all.
          V.new(0, [V.new(5)]).inject(:plus).v, V.new(0).inject(:plus),
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn enumerable_inject_refuses_a_protected_method_for_another_receiver() {
    run_test_with_prelude(
        r#"
        t = V.new(0, [V.new(5), V.new(2)])
        [
          err { E.new(V.new(5), V.new(2)).inject(:plus) },
          err { E.new(V.new(5), V.new(2)).inject(V.new(1), :plus) },
          err { E.new(V.new(5), V.new(2)).inject(:-) },
          # An enumerator over the receiver is not a V.
          err { t.each_entry.inject(:plus) },
          err { t.lazy.inject(:plus) },
          # A private method is refused whoever asks.
          err { t.inject(:priv) },
          err { t.inject(V.new(1), :priv) },
          err { E.new(MM.new(1), MM.new(2)).inject(:plus) },
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn array_inject_checks_a_protected_method_against_the_array() {
    run_test_with_prelude(
        r#"
        a = A.new
        a << A.of(3) << A.of(4)
        [
          a.inject(:plus).n, a.inject(A.of(1), :plus).n,
          err { [A.of(3), A.of(4)].inject(:plus) },
          err { [V.new(5), V.new(2)].inject(:plus) },
          err { [V.new(5), V.new(2)].inject(V.new(1), :plus) },
          err { [MM.new(1), MM.new(2)].inject(:plus) },
        ]
        "#,
        PRELUDE,
    );
}

/// `Kernel#public_send` written by a program refuses a protected method
/// even where an ordinary call would be allowed, and so does an `inject`
/// over an Array called from inside the owner.
#[test]
fn public_send_of_a_program_still_refuses_a_protected_method() {
    run_test_with_prelude(
        r#"
        class V
          def send_plus(o) = o.public_send(:plus, self)
          def call_plus(o) = o.plus(self)
          def array_plus(o) = [o, self].inject(:plus)
        end
        a = V.new(1)
        b = V.new(2)
        [err { a.send_plus(b) }, a.call_plus(b).v, err { a.array_plus(b) }]
        "#,
        PRELUDE,
    );
}

/// Enough elements for the block of `inject` to be compiled.
#[test]
fn enumerable_inject_protected_method_in_compiled_code() {
    run_test_with_prelude(
        r#"
        big = V.new(0, Array.new(300) { |i| V.new(i) })
        other = E.new(*Array.new(300) { |i| V.new(i) })
        res = []
        5.times do
          res << big.inject(:plus).v << big.inject(V.new(1), :plus).v
          res << err { other.inject(:plus) }
        end
        res
        "#,
        PRELUDE,
    );
}
