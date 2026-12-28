//! `super` in a block that outlives its method's frame, or runs on another
//! thread (#3120). Which method it calls depends on the entry the method was
//! called through, when several share one body: a block given to
//! `define_method` under two names, or a `def` that ran twice.

extern crate monoruby;
use monoruby::tests::*;

/// `SeA` and `se_def`, which makes a subclass of it with one body under two
/// names.
const PRELUDE: &str = r##"
        class SeA
          def a(*x) = [:A, *x]
          def b(*x) = [:Ab, *x]
        end
        def se_def(names = [:a, :b], &body)
          Class.new(SeA) { names.each { |n| define_method(n, &body) } }.new
        end
"##;

#[test]
fn super_in_a_proc_that_was_returned() {
    run_test_with_prelude(
        r##"
        o = se_def { |*x| proc { [:V] + super(*x) } }
        n = se_def { |*x| proc { proc { super(*x) } } }
        l = se_def { |*x| lambda { |y| super(*x, y) } }
        r = [o.a.call, o.b.call, o.b(1).call, n.b(2).call.call, l.b(3).call(4), l.a(5).call(6)]
        # Each Proc has the entry of its own call.
        x, y = o.a, o.b
        r << [x.call, y.call, x.call]
        # In the method, on a thread, and after it.
        q = se_def { pr = proc { super() }; [pr.call, Thread.new(&pr).value, pr] }.b
        r << q[0] << q[1] << q[2].call
        r
        "##,
        PRELUDE,
    );
}

#[test]
fn super_in_a_block_kept_by_something_else() {
    run_test_with_prelude(
        r##"
        r = []
        r << se_def { [:W] + Thread.new { super() }.value }.b
        e = se_def { Enumerator.new { |y| y << super() } }
        r << e.b.next << e.b.to_a << e.a.next
        r << se_def { Fiber.new { super() } }.b.resume
        o = se_def { |&b| $se_kept = proc { super() }; b.call }
        r << o.b { o.a {}; $se_kept.call } << $se_kept.call
        r
        "##,
        PRELUDE,
    );
}

/// The ways a method is entered.
#[test]
fn the_entry_of_a_method_entered_in_other_ways() {
    run_test_with_prelude(
        r##"
        o = se_def { proc { [:S] + super() } }
        k = o.class
        k.alias_method :c, :b
        [
          o.send(:b).call, o.public_send(:b).call, o.method(:b).call.call, o.c.call,
          k.instance_method(:b).bind(o).call.call, k.instance_method(:b).bind_call(o).call,
          %i[a b].map(&o.method(:send)).map(&:call),
        ]
        "##,
        PRELUDE,
    );
}

/// One `def` in two modules of the chain, whose `super` meets the other.
#[test]
fn super_in_a_def_that_ran_twice() {
    run_test_with_prelude(
        r##"
        mk = -> { Module.new { def a(*x) = [:M] + Thread.new { super }.value } }
        k = Class.new(SeA)
        2.times { k.include(mk.()) }
        kept = -> { Module.new { def a(*x) = proc { super } } }
        k2 = Class.new(SeA)
        2.times { k2.include(kept.()) }
        [k.new.a(1), k2.new.a(2).call.call]
        "##,
        PRELUDE,
    );
}

/// Code whose `super` is only there once `eval` has compiled it, which can
/// be after the method has returned.
#[test]
fn super_in_evaluated_code() {
    run_test_with_prelude(
        r##"
        [
          se_def { binding }.b.eval("super()"),
          se_def { eval("proc { super() }") }.b.call,
          se_def { proc { eval("super()") } }.b.call,
          se_def { proc { proc { eval("[:E] + super()") } } }.b.call.call,
          se_def { proc { binding } }.b.call.eval("super()"),
        ]
        "##,
        PRELUDE,
    );
}

#[test]
fn defined_super_in_a_proc_that_was_returned() {
    run_test_with_prelude(
        r##"
        o = se_def([:a, :c]) { proc { [defined?(super), defined?(super()) && super()] } }
        # With nothing but the question in the block.
        q = [
          se_def([:c, :a]) { proc { defined?(super) } },
          se_def([:c, :a]) { proc { defined?(super()) } },
          se_def([:c, :a]) { proc { defined?([super]) ? 1 : 0 } },
          se_def([:c, :a]) { proc { defined?(super.size) } },
        ]
        [o.a.call, o.c.call, q.map { |s| [s.a.call, s.c.call] }]
        "##,
        PRELUDE,
    );
}

/// `super` in a refined method, which is kept apart from the class's own.
#[test]
fn super_in_an_escaped_block_of_a_refined_method() {
    run_test_once(
        r##"
        eval(<<~'RUBY', TOPLEVEL_BINDING)
          class SeR; def a = [:A]; def b = [:Ab]; end
          module SeRef
            refine(SeR) { sh = proc { proc { [:R] + super() } }; %i[a b].each { |n| define_method(n, &sh) } }
          end
          using SeRef
          $se_r = [SeR.new.a.call, SeR.new.b.call]
        RUBY
        $se_r
        "##,
    );
}

/// The frame keeps `$~` and the default definee next to the entry.
#[test]
fn the_entry_and_the_other_things_a_frame_keeps() {
    run_test_with_prelude(
        r##"
        mk = -> {
          Module.new do
            def a = ("xay" =~ /a/; proc { [super(), $~ && $~.pre_match] })
            def b = (pr = proc { [super(), $~ && $~.pre_match] }; "xyaz" =~ /a/; pr)
          end
        }
        k = Class.new(SeA)
        2.times { k.include(mk.()) }
        before, after = k.new.a, k.new.b
        GC.start
        r = [before.call, after.call, before.call]
        r.map { |pr, m| [pr.call, m] }
        "##,
        PRELUDE,
    );
}

/// Code brought into the block after it was compiled, by ways that nothing
/// in the block gives away (#3184).
#[test]
fn super_brought_into_a_block_later() {
    run_test_with_prelude(
        r##"
        by = {
          se_def { proc { se_binding } } => ->(q) { q.call.eval("super()") },
          se_def { proc { 1 } } => ->(q) { q.binding.eval("super()") },
          se_def { lambda { 1 } } => ->(q) { q.binding.eval("super()") },
          se_def { proc { proc { 1 } } } => ->(q) { q.call.binding.eval("super()") },
          se_def { proc { instance_eval("super()") } } => :call.to_proc,
          se_def { proc { se_eval("super()") } } => :call.to_proc,
          se_def { proc { send(:eval, "super()") } } => :call.to_proc,
          se_def { proc { method(:eval).call("super()") } } => :call.to_proc,
          se_def { proc { se_eval("defined?(super) && [super()]") } } => :call.to_proc,
          se_def { Thread.new { se_eval("super()") }.value } => :itself.to_proc,
          se_def { Fiber.new { se_eval("super()") } } => :resume.to_proc,
        }
        by.map { |o, f| [f.(o.a), f.(o.b), f.(o.a)] }
        "##,
        &format!("{PRELUDE}\nmodule Kernel; alias se_binding binding; alias se_eval eval; end"),
    );
}

#[test]
fn __method___brought_into_a_block_later() {
    run_test_with_prelude(
        r##"
        by = {
          se_def { proc { __method__ } } => :call.to_proc,
          se_def { proc { send(:__method__) } } => :call.to_proc,
          se_def { proc { se_method } } => :call.to_proc,
          se_def { proc { 1 } } => ->(q) { q.binding.eval("__method__") },
        }
        by.map { |o, f| [f.(o.a), f.(o.b), f.(o.a)] }
        "##,
        &format!("{PRELUDE}\nmodule Kernel; alias se_method __method__; end"),
    );
}

/// Whether a body has one entry can change while its Procs are alive.
#[test]
fn an_entry_added_after_the_proc_was_made() {
    run_test_with_prelude(
        r##"
        ask = ->(q) { q.binding.eval("[super(), __method__]") }
        body = proc { proc { 1 } }
        k = Class.new(SeA) { define_method(:a, &body) }
        x = k.new.a
        k.define_method(:b, &body)
        y = k.new.b
        r = [ask[x], ask[y], ask[k.new.a]]
        # One `def` or body in several classes, or under another name.
        l = Class.new(SeA) { define_method(:b, &body) }
        r << ask[l.new.b] << ask[k.new.a]
        m = Class.new(SeA) { def a = proc { 1 }; define_method(:b, instance_method(:a)) }
        r << ask[m.new.a] << ask[m.new.b]
        n = Class.new(m) { alias_method :b, :a }
        r << ask[n.new.a] << ask[n.new.b]
        r << ask[m.dup.new.a]
        r
        "##,
        PRELUDE,
    );
}

/// One module at two places of a chain: each has its own `super`.
#[test]
fn a_proc_of_a_module_that_is_in_the_chain_twice() {
    run_test_with_prelude(
        r##"
        mod = Module.new { def a = proc { 1 } }
        k = Class.new(SeA) { include mod; prepend mod }
        q = k.new.a
        n = 0
        while q.is_a?(Proc) && n < 5
          q = q.binding.eval("super()")
          n += 1
        end
        [q, n]
        "##,
        PRELUDE,
    );
}

/// The entry is that of the call that entered the method, whatever the
/// method calls through an invoker before it asks.
#[test]
fn an_entry_under_another_invoker_dispatch() {
    run_test_with_prelude(
        r##"
        by = [
          se_def { Thread.new { super() }.value },
          se_def { Object.new.send(:then) { proc { super() }.call } },
          se_def { Object.new.then { [1].public_send(:map) { proc { [super(), __method__] }.call } } },
        ]
        by.map { |o|
          [:a, :b].map { |n|
            [o.send(n), o.__send__(n), o.public_send(n), o.method(n).call,
             o.class.instance_method(n).bind_call(o), [o].map(&n)]
          }
        }
        "##,
        PRELUDE,
    );
}
