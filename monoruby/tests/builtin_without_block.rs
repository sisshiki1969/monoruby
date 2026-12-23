//! What a builtin that needs a block says when it gets none.
//!
//! CRuby has three ways to say it, and which one a method uses is part
//! of what a program sees in `rescue => e; e.message`:
//!
//! - `yield` without a block: `LocalJumpError`, "no block given (yield)";
//! - a C function that needs one (`rb_need_block`, or `rb_yield` with
//!   none): `LocalJumpError`, "no block given";
//! - a C function that turns its block into a Proc first
//!   (`rb_block_proc()`): `ArgumentError`, "tried to create Proc object
//!   without a block" — raised before the method looks at its arguments.

use monoruby::tests::*;

const PRELUDE: &str = r#"
    def t
      v = yield
      [:ok, v]
    rescue Exception => e
      [e.class, e.message]
    end
"#;

#[test]
fn catch_without_a_block() {
    run_test_with_prelude(
        r#"
        [
          t { catch },
          t { catch(:a) },
          t { Kernel.catch },
          t { catch(1, 2) },
          t { catch(1, 2) {} },
          # the block is still called with the tag
          t { catch { |tag| tag.class } },
          t { catch(:a) { |tag| tag } },
          # and a `yield` keeps its own wording
          t { def (o = Object.new).y = yield; o.y },
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn fiber_without_a_block() {
    run_test_with_prelude(
        r#"
        [
          t { Fiber.new },
          t { Fiber.new(blocking: true) },
          t { Fiber.new(1) },
          t { Fiber.new(1) {}.class },
          t { Fiber.blocking },
          t { Fiber.new { 1 }.resume },
        ]
        "#,
        PRELUDE,
    );
}

/// `Enumerator#initialize` makes the Proc before it counts its
/// arguments, converts the size after that, and looks at the receiver
/// last.
#[test]
fn enumerator_new_without_a_block() {
    run_test_with_prelude(
        r#"
        bad = Object.new
        [
          t { Enumerator.new },
          t { Enumerator.new(3) },
          t { Enumerator.new(1, 2) },
          t { Enumerator.new(bad) },
          t { Enumerator.new(1, 2) {} },
          t { Enumerator.new("x") {} },
          t { Enumerator.new(3) { |y| y << 1 }.size },
          t { Enumerator.new { |y| y << 1 << 2 }.to_a },
          t { Enumerator.allocate.freeze.send(:initialize) },
          t { Enumerator.allocate.freeze.send(:initialize, 1, 2) {} },
          t { Enumerator.allocate.freeze.send(:initialize, "x") {} },
          t { Enumerator.allocate.freeze.send(:initialize) {} },
          t { Enumerator.allocate.freeze.send(:initialize, 3) {} },
        ]
        "#,
        PRELUDE,
    );
}

/// `Enumerator::Generator.new` takes its body as the block or, with one
/// argument, as that Proc.
#[test]
fn generator_new_without_a_block() {
    run_test_with_prelude(
        r#"
        seen = []
        body = proc { |y, *a| y << 1; y.yield 2; a }
        [
          t { Enumerator::Generator.new },
          t { Enumerator::Generator.new(1) },
          t { Enumerator::Generator.new(nil) },
          t { Enumerator::Generator.new(-> {}, 1) },
          t { Enumerator::Generator.new(1) {} },
          t { Enumerator::Generator.new(body).each(7) { |v| seen << v } },
          t { Enumerator::Generator.new(body).to_a },
          t { Enumerator::Generator.new { |y| y << 3 }.each { |v| seen << v }.class.to_s },
          # a body that never yields needs no block; one that does, does
          t { Enumerator::Generator.new { 9 }.each },
          t { Enumerator::Generator.new(body).each },
          seen,
        ]
        "#,
        PRELUDE,
    );
}

/// A block next to the Proc is reported and not used.
#[test]
fn generator_new_with_a_proc_and_a_block() {
    run_test_with_prelude(
        r#"
        $warned = []
        def Warning.warn(m, **) = ($warned << m.sub(/\A.*?:(\d+): /) { "L#{$1.to_i - __LINE__}: " })
        seen = []
        g = Enumerator::Generator.new(proc { |y| y << 1 }) { |y| y << 2 }
        g.each { |v| seen << v }
        class << Warning; remove_method :warn; end
        [seen, $warned]
        "#,
        PRELUDE,
    );
}

/// `ObjectSpace.define_finalizer`: one or two arguments; with one the
/// block is the finalizer, with two the block is not looked at. The
/// object is checked before the finalizer.
#[test]
fn define_finalizer_arguments() {
    run_test_with_prelude(
        r#"
        o = Object.new
        fin = proc {}
        priv = Class.new { private def call(*) = nil }.new
        [
          t { ObjectSpace.define_finalizer(o) },
          t { ObjectSpace.define_finalizer(1) },
          t { ObjectSpace.define_finalizer },
          t { ObjectSpace.define_finalizer(o, fin, 2) },
          t { ObjectSpace.define_finalizer(o, nil) },
          t { ObjectSpace.define_finalizer(o, nil) {} },
          t { ObjectSpace.define_finalizer(o, 1) },
          t { ObjectSpace.define_finalizer(o, 1) {} },
          t { ObjectSpace.define_finalizer(1) {} },
          t { ObjectSpace.define_finalizer(:a) {} },
          t { ObjectSpace.define_finalizer(1, 1) },
          t { ObjectSpace.define_finalizer(nil, 1) },
          t { ObjectSpace.define_finalizer("".freeze, 1).class },
          t { ObjectSpace.define_finalizer("".freeze) {}.class },
          t { v = ObjectSpace.define_finalizer(Object.new, fin) { 2 }; [v[0], v[1].equal?(fin), v.frozen?] },
          t { v = ObjectSpace.define_finalizer(Object.new) { 2 }; [v[0], v[1].class, v[1].lambda?, v.frozen?] },
          t { ObjectSpace.define_finalizer(Object.new, priv)[1].equal?(priv) },
        ]
        "#,
        PRELUDE,
    );
}

/// The warning about a finalizer that holds its object names the line of
/// the call, and comes before the object is checked.
#[test]
fn define_finalizer_warns_about_its_own_object() {
    run_test_with_prelude(
        r#"
        $warned = []
        def Warning.warn(m, **) = ($warned << m.sub(/\A.*?:(\d+): /) { "L#{$1.to_i - __LINE__}: " })
        o = Object.new
        def o.fin = ObjectSpace.define_finalizer(self) {}
        def o.done(*) = nil
        r = [
          t { ObjectSpace.define_finalizer(o, o.method(:done)).size },
          t { o.fin.size },
          t { ObjectSpace.define_finalizer(1, 1.method(:to_s)) },
          t { f = "".freeze; ObjectSpace.define_finalizer(f, f.method(:to_s)).class },
          t { ObjectSpace.define_finalizer(Object.new, o.method(:done)).size },
        ]
        class << Warning; remove_method :warn; end
        [r, $warned]
        "#,
        PRELUDE,
    );
}

/// `Thread.handle_interrupt` asks for its block before it reads the
/// mask, and the mask is converted with `to_hash`.
#[test]
fn handle_interrupt_without_a_block() {
    run_test_with_prelude(
        r#"
        like = Object.new
        def like.to_hash = { RuntimeError => :never }
        [
          t { Thread.handle_interrupt },
          t { Thread.handle_interrupt(1) },
          t { Thread.handle_interrupt(RuntimeError => :never) },
          t { Thread.handle_interrupt(RuntimeError => :bad) },
          t { Thread.handle_interrupt(1) {} },
          t { Thread.handle_interrupt(nil) {} },
          t { Thread.handle_interrupt(RuntimeError => :bad) {} },
          t { Thread.handle_interrupt(like) { 7 } },
          t { Thread.handle_interrupt(RuntimeError => :never) { 8 } },
        ]
        "#,
        PRELUDE,
    );
}

#[test]
fn other_builtins_without_a_block() {
    run_test_with_prelude(
        r#"
        o = Object.new
        [
          t { IO::Buffer.new(3).locked },
          t { IO::Buffer.string(3) },
          t { o.instance_exec },
          t { Class.new.class_exec },
          t { Module.new.module_exec },
          t { Proc.new },
          t { Class.new { define_method(:a) } },
          t { Thread.new },
          t { Mutex.new.synchronize },
          t { Enumerator::Lazy.new([1]) },
          t { [1].lazy.map },
          t { Enumerator.produce(1) },
          # written in Ruby in CRuby too: `yield`'s wording
          t { o.tap },
          t { 1.times.class },
        ]
        "#,
        PRELUDE,
    );
}
