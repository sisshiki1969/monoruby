//! `__callee__` in a block, a Proc or a Binding answers the name the method
//! around it was called by, whether or not that method is still running
//! (#3218).

extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r##"
    class CalleeC
      def a = proc { __callee__ }
      alias b a
      def m = binding
      alias n m
      def l = lambda { [__method__, __callee__] }
      alias k l
      def nest = proc { proc { __callee__ } }
      alias nest2 nest
      def live = [__callee__, proc { __callee__ }.call, [1].map { __callee__ }]
      alias live2 live
      def fib = Fiber.new { __callee__ }
      alias fib2 fib
      def th = Thread.new { __callee__ }
      alias th2 th
      def ev = proc { eval("__callee__") }
      alias ev2 ev
      def match = ("abc" =~ /b/; proc { [$~[0], __callee__] })
      alias match2 match
      def dflt(x = proc { __callee__ }) = x
      alias dflt2 dflt
      body = proc { proc { [__method__, __callee__] } }
      define_method(:d1, &body)
      define_method(:d2, &body)
      alias d3 d1
      def method_missing(n, *) = proc { __callee__ }
      alias missing2 method_missing
      def respond_to_missing?(*) = true
    end
    class CalleeD < CalleeC
      def a = proc { super() }
      alias a2 a
      alias c b
    end
    module CalleeM
      def mf = proc { __callee__ }
      alias mf2 mf
      module_function :mf, :mf2
    end
"##;

#[test]
fn a_proc_of_a_finished_method() {
    run_test_with_prelude(
        r##"
        o = CalleeC.new
        [o.a.call, o.b.call, o.l.call, o.k.call, o.nest.call.call, o.nest2.call.call,
         o.live, o.live2, o.ev.call, o.ev2.call, o.match.call, o.match2.call,
         o.dflt.call, o.dflt2.call, o.d1.call, o.d2.call, o.d3.call,
         o.zork.call, o.missing2(1).call, CalleeM.mf.call, CalleeM.mf2.call]
        "##,
        PRELUDE,
    );
}

#[test]
fn a_binding_a_fiber_and_a_thread() {
    run_test_with_prelude(
        r##"
        o = CalleeC.new
        [o.m.eval("__callee__"), o.n.eval("__callee__"), o.n.eval("__method__"),
         o.b.binding.eval("__callee__"),
         o.fib.resume, o.fib2.resume, o.th.value, o.th2.value]
        "##,
        PRELUDE,
    );
}

#[test]
fn every_way_to_call_the_method() {
    run_test_with_prelude(
        r##"
        o = CalleeC.new
        d = CalleeD.new
        [o.send(:b), o.public_send(:b), o.method(:b).call, o.method(:b).to_proc.call,
         CalleeC.instance_method(:b).bind_call(o), [o].map(&:b)[0], o.b.dup, o.b.curry,
         d.c, d.b, d.a.call, d.a2.call].map(&:call)
        "##,
        PRELUDE,
    );
}

/// The name is kept in the frame, not looked up later.
#[test]
fn the_name_survives_the_alias() {
    run_test_once(
        r##"
        class CalleeGone
          def a = proc { __callee__ }
          alias b a
        end
        x = CalleeGone.new.b
        CalleeGone.remove_method(:b)
        GC.start
        10000.times { "x" * 10 }
        GC.start
        [x.call, x.binding.eval("__callee__")]
        "##,
    );
}
