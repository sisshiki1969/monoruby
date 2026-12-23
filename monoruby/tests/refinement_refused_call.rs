extern crate monoruby;
use monoruby::tests::*;

// A call that is refused because the method a *refinement* supplies is
// private or protected raises the NoMethodError CRuby words by the
// refusal — "private method 'q' called for …" — not "undefined method"
// (#2907). The default `method_missing` looks the name up again to word
// the error, and has to do so under the refinements the call was made
// with.

const HELPER: &str = r#"
  class RrC
    def pub = :pub
    def call_q(o) = o.q
    def call_r(o) = o.r
  end
  class RrD < RrC; end
  class RrSuper
    def method_missing(name, *args) = super
  end
  class RrAnswer
    def method_missing(name, *args) = name == :zz ? [:answered, name, args] : super
    def respond_to_missing?(name, priv = false) = name == :zz
  end
  module RrRef
    refine RrC do
      def q(*) = :q
      private :q
      def r(*) = :r
      protected :r
      def pub = :refined_pub
      private :pub
      def ==(o) = :eq
      private :==
      def +(o) = :plus
      protected :+
      def [](i) = :idx
      private :[]
      def x=(v); end
      private :x=
    end
    refine RrSuper do
      def q = :q
      private :q
      def r = :r
      protected :r
    end
    refine RrAnswer do
      def q = :q
      private :q
    end
  end
  module RrScope
    using RrRef
    def self.t
      yield
    rescue NameError => e
      [e.class.to_s, e.message, e.name, e.receiver.class.to_s,
       (e.args if e.is_a?(NoMethodError)), (e.private_call? if e.is_a?(NoMethodError))]
    end
"#;

/// *body* is the rest of `module RrScope`, where the refinements are
/// active; *call* is evaluated after it.
fn run(body: &str, call: &str) {
    run_test(&format!("{HELPER}{body}\n  end\n{call}"));
}

#[test]
fn refused_call_is_worded_by_the_visibility() {
    run(
        r#"
    def self.go
      o = RrC.new
      d = RrD.new
      [t { o.q }, t { o.r }, t { d.q }, t { d.r }, t { o.q(1, 2) }, t { o.r(:a) },
       t { o&.q }, t { o.then { |x| x.q } }, t { o.nothing(3) }]
    end
        "#,
        "RrScope.go",
    );
}

#[test]
fn refused_operator_is_worded_by_the_visibility() {
    run(
        r#"
    def self.go
      o = RrC.new
      [t { o == 1 }, t { o + 1 }, t { o[1] }, t { o.x = 1 }, t { o != 1 }]
    end
        "#,
        "RrScope.go",
    );
}

#[test]
fn refused_public_send_is_worded_by_the_visibility() {
    run(
        r#"
    def self.go
      o = RrC.new
      [t { o.public_send(:q) }, t { o.public_send(:r, 1) }, t { o.public_send(:pub) },
       t { o.send(:q) }, t { o.__send__(:r) }, t { [o].map(&:q) }]
    end
        "#,
        "RrScope.go",
    );
}

#[test]
fn a_public_method_a_refinement_makes_private() {
    // Private where the refinement is active, public everywhere else;
    // a method only the refinement has is undefined everywhere else.
    run(
        r#"
    def self.go(o) = [t { o.pub }, t { o.q }]
    def self.blk(o) = proc { o.pub }
        "#,
        r#"
        o = RrC.new
        out = ->(&b) { begin; b.call; rescue NoMethodError => e; [e.message, e.args]; end }
        [RrScope.go(o), out.() { o.pub }, out.() { o.q }, out.() { RrScope.blk(o).call },
         out.() { o.call_q(o) }, out.() { o.call_r(o) }, out.() { o.pub }]
        "#,
    );
}

#[test]
fn method_missing_that_calls_super() {
    run(
        r#"
    def self.go
      o = RrSuper.new
      [t { o.q }, t { o.r }, t { o.nothing(1) }, t { o.public_send(:q) }]
    end
        "#,
        "RrScope.go",
    );
}

#[test]
fn method_missing_that_answers() {
    // The scope of an answered call is not the scope of a later
    // `method_missing` called by hand.
    run(
        r#"
    def self.go
      o = RrAnswer.new
      [t { o.zz(1) }, t { o.q }, t { o.zz; o.send(:method_missing, :q) },
       t { o.zz; RrC.new.send(:method_missing, :q, 5) }]
    end
        "#,
        "RrScope.go",
    );
}

#[test]
fn refused_call_in_compiled_code() {
    run(
        r#"
    def self.count(o)
      i = 0
      q = r = 0
      while i < 300
        begin
          o.q
        rescue NoMethodError => e
          q += 1 if e.message == "private method 'q' called for an instance of RrC"
        end
        begin
          o.r
        rescue NoMethodError => e
          r += 1 if e.message == "protected method 'r' called for an instance of RrC"
        end
        i += 1
      end
      [q, r]
    end
        "#,
        "RrScope.count(RrC.new)",
    );
}

#[test]
fn top_level_using() {
    run_test_once(
        r#"
        class RrTop; end
        module RrTopRef
          refine RrTop do
            def q = :q
            private :q
            def r = :r
            protected :r
          end
        end
        using RrTopRef
        o = RrTop.new
        [:q, :r].map do |m|
          begin
            m == :q ? o.q : o.r
          rescue NoMethodError => e
            [e.message, e.name, e.args, e.private_call?]
          end
        end + [o.instance_eval { q }, o.instance_eval { r }, o.send(:q), o.respond_to?(:q)]
        "#,
    );
}

// `NoMethodError#args` of a refused call holds the call's arguments, as
// that of a call of a method that does not exist does.

#[test]
fn refused_call_carries_its_arguments() {
    run_test(
        r#"
        class RrArgs
          private def pv(*) = 1
          protected def pt(*) = 2
        end
        a = RrArgs.new
        t = ->(&b) { begin; b.call; rescue NoMethodError => e; [e.message, e.name, e.args, e.private_call?]; end }
        [t.() { a.pv(1, 2) }, t.() { a.pt(:x) }, t.() { a.pv }, t.() { a.public_send(:pv, 3) },
         t.() { [a].each(&:pv) }, t.() { a.nothing(4) }]
        "#,
    );
}
