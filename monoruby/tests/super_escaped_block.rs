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
