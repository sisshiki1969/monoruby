//! A Proc `define_method` made a method of is still a Proc (#3154): called
//! directly it runs as the block it is, in whatever method it is written
//! in, and only the frame tells the two apart. And one Proc may be several
//! methods, each with its own `__method__`.

use monoruby::tests::*;

const INSTALLED: &str = r##"
        def report
          yield
        rescue StandardError => e
          "#{e.class}: #{e.message}"
        end
        class DcPar
          def sup = [:sup, __method__]
          def nested = :nested
          def implicit(*a) = [:implicit, a]
          def defd = 1
        end
        def dc_return = proc { return 1; 2 }
        PROCS = {
          meth: proc { __method__ },
          callee: proc { __callee__ },
          sup: proc { super() },
          nested: proc { [1].map { super() } },
          implicit: proc { |*a| super },
          defd: proc { defined?(super) },
          ret: dc_return,
          brk: proc { break 3; 4 },
          args: proc { |a, b| [a, b] },
          inner: proc { [1].map { __method__ } },
          evald: proc { eval("__method__") },
          bound: proc { binding.eval("__method__") },
          given: proc { block_given? },
          lam: lambda { __method__ },
        }
        class DcSub < DcPar
          PROCS.each { |name, pr| define_method(name, &pr) }
          define_method(:meth2, PROCS[:meth])
        end
        "##;

#[test]
fn direct_call_is_a_block() {
    run_test_with_prelude(
        r##"
        o = DcSub.new
        PROCS.map { |name, pr|
          args = name == :args || name == :implicit ? [[1, 2]] : []
          [name,
           report { pr.call(*args) },
           report { o.send(name, *(name == :args ? [1, 2] : args)) },
           report { pr.(*args) },
           report { pr.yield(*args) },
           report { o.instance_exec(*args, &pr) }]
        } + [
          report { o.args([1, 2]) }, report { o.args(1) }, o.args(1, 2), PROCS[:args].call(1),
          o.meth, o.meth2, o.meth, PROCS[:meth].call, [1].map(&PROCS[:meth]),
          o.method(:inner).call, o.method(:inner).to_proc.call, PROCS[:inner].call,
          Fiber.new(&PROCS[:meth]).resume, Thread.new(&PROCS[:meth]).value,
        ]
        "##,
        INSTALLED,
    );
}

/// Compiled call sites of both kinds, in both orders.
#[test]
fn direct_call_in_a_loop() {
    run_test_with_prelude(
        r##"
        o = DcSub.new
        meth, sup, defd = PROCS.values_at(:meth, :sup, :defd)
        got = []
        i = 0
        while i < 300
          got << [o.meth, meth.call, o.sup, report { sup.call }, o.defd, defd.call]
          i += 1
        end
        [got.uniq, got.size]
        "##,
        INSTALLED,
    );
}

/// The Proc is written in a method: called directly it is that method's.
#[test]
fn in_the_method_it_is_written_in() {
    run_test_once(
        r##"
        class DwPar
          def foo = :pfoo
          def bar = :pbar
          def baz = :pbaz
          def qux = :pqux
          def lup = :plup
          def lup2 = :plup2
        end
        class DwSub < DwPar
          def foo = ($dw_foo ||= proc { super() }).call
          def baz = ($dw_baz ||= proc { [1].map { super() } }).call
          def lup
            ($dw_lup ||= proc { |n| r = nil; j = 0; while j < n; r = super(); j += 1; end; r }).call(400)
          end
          def name1 = ($dw_name ||= proc { __method__ }).call
          def ret
            pr = proc { return :ret }
            self.class.define_method(:ret2, &pr)
            r = ret2
            [pr.call, r]
          end
          def brk
            pr = proc { break :brk }
            self.class.define_method(:brk2, &pr)
            [(begin; pr.call; rescue LocalJumpError => e; e.message; end), brk2]
          end
        end
        o = DwSub.new
        # Compiled as blocks, with the `super` of the method around them.
        200.times { o.foo; o.baz }
        3.times { o.lup }
        o.name1
        DwSub.define_method(:bar, &$dw_foo)
        DwSub.define_method(:qux, &$dw_baz)
        DwSub.define_method(:lup2, &$dw_lup)
        DwSub.define_method(:name2, &$dw_name)
        DwSub.define_method(:name3, &$dw_name)
        got = []
        200.times do
          got << [o.bar, o.foo, o.qux, o.baz, o.name1, o.name2, o.name3, $dw_name.call, o.brk]
        end
        [got.uniq, o.lup2(3), o.lup, o.lup2(400), o.lup, o.ret,
         o.define_singleton_method(:sing, &$dw_name), o.sing, o.name1]
        "##,
    );
}

/// `method_added` runs when the method is there already.
#[test]
fn called_from_method_added() {
    run_test_once(
        r##"
        class DaPar
          def foo = :pfoo
          def bar = :pbar
        end
        class DaSub < DaPar
          def self.method_added(name)
            ($da ||= []) << DaSub.new.foo << DaSub.new.bar << DaSub.new.foo if name == :bar
          end
          def foo = ($da_foo ||= proc { super() }).call
        end
        60.times { DaSub.new.foo }
        DaSub.define_method(:bar, &$da_foo)
        $da
        "##,
    );
}

/// `__method__` and `__callee__` of one Proc that is several methods.
#[test]
fn one_proc_under_several_names() {
    run_test_with_prelude(
        r##"
        o = SnSub.new
        [o.a, o.b, o.c, o.al, -o, o + 1, o.send(:b), o.public_send(:b), o.method(:b).call,
         o.method(:al).call, o.method(:b).unbind.bind_call(o), [o].map(&:b), o.sup,
         SN.call, o.keep_a.call, o.keep_b.call, o.keep_c.call]
        "##,
        r##"
        SN = proc { |*| [__method__, __callee__, [1].map { __method__ }, eval("__method__"),
                         Fiber.new { __method__ }.resume, Thread.new { __method__ }.value] }
        class SnPar
          define_method(:a, &SN)
          define_method(:b, &SN)
          define_method(:c, SN)
          define_method(:-@, &SN)
          define_method(:+, &SN)
          define_method(:sup, &SN)
          alias al b
          %i[keep_a keep_b keep_c].each { |n| define_method(n) { proc { __method__ } } }
        end
        class SnSub < SnPar
          define_method(:sup) { [super(), __method__] }
        end
        "##,
    );
}

/// The method's name in a TracePoint, and the events of either call.
#[test]
fn trace_events() {
    run_test_once(
        r##"
        tr = proc { 1 }
        k = Class.new { define_method(:t1, &tr); define_method(:t2, &tr) }
        o = k.new
        ev = []
        tp = TracePoint.new(:call, :return, :b_call, :b_return) { |t| ev << [t.event, t.method_id] }
        tp.enable
        o.t1
        o.t2
        tr.call
        tp.disable
        ev.reject { |_, name| name == :disable }
        "##,
    );
}
