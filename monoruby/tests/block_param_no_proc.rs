//! A `&blk` parameter that is only tested (`if blk`) or only called
//! (`blk.call(..)`) needs no Proc: the test reads the frame's block
//! handler (`BlockParamTruth`), and the call is a `yield` when the
//! parameter still stands for the block the method was given
//! (`BlockParamYields` / `BlockParamRecv`). Making the Proc captures the
//! caller's frame, after which its loops run interpreted (#2615), so
//! neither may make one, and both must answer as the Proc would have.

extern crate monoruby;
use monoruby::tests::*;

const PRELUDE: &str = r##"
    def truth(&b) = b ? :given : :none
    def untruth(&b)
      return :none unless b
      :given
    end
    def bc(x, &b) = b.call(x)
    def bc0(&b) = b.call
    def bcs(*a, &b) = b.call(*a)
    def bckw(x, &b) = b.call(x, k: x)
    def bcdot(x, &b) = b.(x)
    def guarded(x, &b)
      if b
        b.call(x)
      else
        :none
      end
    end
    def safe(x, &b) = b&.call(x)
    def nested(a, &b) = a.map { |x| b.call(x) }
    def nested2(a, &b) = a.map { |x| [x].map { |y| b.call(y) }.first }
    def try
      yield
    rescue StandardError => e
      [e.class, e.message.sub(/0x\h+/, "XX")]
    end
"##;

fn prelude(extra: &str) -> String {
    format!("{PRELUDE}{extra}")
}

/// The truth of the parameter, for every kind of block argument.
#[test]
fn truth_of_every_kind_of_block() {
    run_test_with_prelude(
        r##"
        pr = proc { 1 }
        [
          truth { },
          truth,
          truth(&pr),
          truth(&:to_s),
          truth(&nil),
          truth(&1.method(:+)),
          untruth { },
          untruth,
          untruth(&pr),
          untruth(&nil),
        ]
        "##,
        PRELUDE,
    );
}

/// An assigned parameter answers with what was assigned, whatever the
/// frame's block is.
#[test]
fn truth_of_an_assigned_parameter() {
    run_test_with_prelude(
        r##"
        [
          t_nil { }, t_nil,
          t_false { }, t_false,
          t_obj { }, t_obj,
          t_float { }, t_float,
          t_default { }, t_default,
          t_cond(true) { }, t_cond(false) { }, t_cond(true), t_cond(false),
        ]
        "##,
        &prelude(
            r##"
        def t_nil(&b)
          b = nil
          b ? :t : :f
        end
        def t_false(&b)
          b = false
          b ? :t : :f
        end
        def t_obj(&b)
          b = Object.new
          b ? :t : :f
        end
        def t_float(&b)
          b = 1.5
          b ? :t : :f
        end
        def t_default(&b)
          b = :default unless b
          b ? b.class : :f
        end
        def t_cond(c, &b)
          b = nil if c
          b ? :t : :f
        end
        "##,
        ),
    );
}

/// Every place a condition is written.
#[test]
fn truth_in_every_kind_of_condition() {
    run_test_with_prelude(
        r##"
        [
          c_and(1) { }, c_and(1), c_and(nil) { },
          c_or(nil) { }, c_or(nil), c_or(1),
          c_while { }, c_while,
          c_until { }, c_until,
          c_mod { }, c_mod,
          c_not { }, c_not,
          c_case { }, c_case,
        ]
        "##,
        &prelude(
            r##"
        def c_and(x, &b)
          if x && b
            :both
          else
            :not
          end
        end
        def c_or(x, &b) = (x || b) ? :either : :neither
        def c_while(&b)
          i = 0
          i += 1 while b && i < 3
          i
        end
        def c_until(&b)
          i = 0
          i += 1 until b || i >= 3
          i
        end
        def c_mod(&b)
          r = :a
          r = :b if b
          r = :c unless b
          r
        end
        def c_not(&b) = !b ? :none : :given
        def c_case(&b)
          case
          when b then :given
          else :none
          end
        end
        "##,
        ),
    );
}

/// The parameter of an enclosing frame, and a block's own.
#[test]
fn truth_from_a_nested_block() {
    run_test_with_prelude(
        r##"
        pr = proc { |&b| b ? :given : :none }
        la = lambda { |&b| b ? :given : :none }
        o = Object.new
        o.define_singleton_method(:dm) { |&b| b ? :given : :none }
        [
          n1 { }, n1,
          n2 { }, n2,
          n_assigned { }, n_assigned,
          pr.call { }, pr.call,
          la.call { }, la.call,
          o.dm { }, o.dm,
        ]
        "##,
        &prelude(
            r##"
        def n1(&b) = [1, 2].map { |x| b ? x : -x }
        def n2(&b) = [1].map { |x| [2].map { |y| b ? x + y : 0 } }
        def n_assigned(&b)
          b = nil
          [1, 2].map { |x| b ? x : -x }
        end
        "##,
        ),
    );
}

/// The parameter read as a value after it was tested is one Proc.
#[test]
fn value_after_truth() {
    run_test_with_prelude(
        r##"
        [
          v_same { },
          v_same,
          v_call { |x| x * 2 },
          v_call,
          v_arity { |a, b| },
          v_store { 5 }.call,
        ]
        "##,
        &prelude(
            r##"
        def v_same(&b)
          return :none unless b
          b.equal?(b) && b.class
        end
        def v_call(&b) = b ? b.call(21) : :none
        def v_arity(&b) = b ? b.arity : :none
        def v_store(&b)
          @b = b if b
          @b
        end
        "##,
        ),
    );
}

/// `blk.call` for every kind of block argument, and without one.
#[test]
fn call_every_kind_of_block() {
    run_test_with_prelude(
        r##"
        pr = proc { |x| x * 2 }
        la = lambda { |x| x + 1 }
        [
          bc(1) { |x| x + 10 },
          bc(1, &pr),
          bc(1, &la),
          bc(1, &:succ),
          bc(1, &1.method(:+)),
          bc(1, &:succ.to_proc),
          bcdot(1) { |x| x + 10 },
          bcdot(1, &:succ),
          try { bc(1) },
          try { bc(1, &nil) },
          try { bc(1, &:no_such_method) },
          try { bc0(&:upcase) },
          guarded(1) { |x| x + 10 },
          guarded(1),
          guarded(1, &pr),
          safe(1) { |x| x + 10 },
          safe(1),
          safe(1, &:succ),
        ]
        "##,
        PRELUDE,
    );
}

/// Arguments bind as they do for the Proc: a literal block takes them as
/// a block does, a lambda as a method does.
#[test]
fn call_binds_arguments() {
    run_test_with_prelude(
        r##"
        [
          bcs(1, 2) { |a| a },
          bcs(1, 2) { |a, b| [a, b] },
          bcs(1) { |a, b| [a, b] },
          bcs([1, 2]) { |a, b| [a, b] },
          bcs([1, 2]) { |a| a },
          bcs([1, 2], 3) { |(a, b), c| [a, b, c] },
          bcs { |a| a },
          bcs(1, 2, 3) { |a, *r| [a, r] },
          bcs(1, 2, 3) { |*r| r },
          bcs(1) { |a, b = 5| [a, b] },
          bckw(1) { |a, k: 0| [a, k] },
          bckw(1) { |a, **o| [a, o] },
          bckw(1) { |a, b| [a, b] },
          bckw(1) { |a| a },
          try { bcs(1, 2, &->(a) { a }) },
          try { bcs([1, 2], &->(a, b) { a }) },
          bcs(1, 2, &->(a, b) { [a, b] }),
          bcs(1, 2, &:+),
          bc0 { 7 },
          bc0 { |a| a },
        ]
        "##,
        PRELUDE,
    );
}

/// `break`, `next` and `return` in the block leave as they do under
/// `yield`.
#[test]
fn call_and_jumps() {
    run_test_with_prelude(
        r##"
        [
          j_break { |x| break x + 100 },
          j_next { |x| next x + 100; 0 },
          j_ret,
          j_break_nested { |x| break x if x == 2 },
          j_ensure { |x| break x },
          $j,
        ]
        "##,
        &prelude(
            r##"
        def j_break(&b)
          b.call(1)
          :not_reached
        end
        def j_next(&b) = [b.call(1), :after]
        def j_ret0(&b)
          b.call(1)
          :after
        end
        def j_ret
          j_ret0 { |x| return x + 100 }
          :not_reached
        end
        def j_break_nested(&b)
          [1, 2, 3].each { |x| b.call(x) }
          :not_reached
        end
        def j_ensure(&b)
          b.call(1)
        ensure
          $j = :ensured
        end
        "##,
        ),
    );
}

/// From a block of the method, one and two levels in, in loops the
/// compiler inlines.
#[test]
fn call_from_a_nested_block() {
    run_test_with_prelude(
        r##"
        s = 0
        [
          nested([1, 2, 3]) { |x| x * 2 },
          nested([1, 2, 3], &:succ),
          nested([1, 2, 3], &->(x) { -x }),
          nested2([1, 2]) { |x| x + 1 },
          try { nested([1]) },
          nested([1, 2, 3]) { |x| s += x },
          s,
          n_times(4) { |i| i * i },
          n_two([1, 2]) { |x, i| [x, i] },
          n_yield_and_call(3) { |x| x + 1 },
        ]
        "##,
        &prelude(
            r##"
        def n_times(n, &b)
          a = []
          n.times { |i| a << b.call(i) }
          a
        end
        def n_two(a, &b)
          r = []
          a.each_with_index { |x, i| r << b.call(x, i) }
          r
        end
        def n_yield_and_call(x, &b) = [yield(x), b.call(x), [x].map { |y| b.call(y) + yield(y) }]
        "##,
        ),
    );
}

/// An assigned parameter is called as what was assigned, and the receiver
/// is evaluated before the arguments.
#[test]
fn call_an_assigned_parameter() {
    run_test_with_prelude(
        r##"
        [
          a_default(1),
          a_default(1) { |x| x + 10 },
          a_wrap(1) { |x| x + 10 },
          try { a_nil(1) { |x| x } },
          a_in_args(1) { |x| [:orig, x.class] },
          a_in_block([1, 2]) { |x| x + 10 },
          a_obj(1) { |x| x },
          try { a_float { 1 } },
        ]
        "##,
        &prelude(
            r##"
        def a_default(x, &b)
          b = ->(y) { y * 100 } unless b
          b.call(x)
        end
        def a_wrap(x, &b)
          inner = b
          b = ->(y) { inner.call(y) * 2 }
          b.call(x)
        end
        def a_nil(x, &b)
          b = nil
          b.call(x)
        end
        def a_in_args(x, &b) = b.call(b = ->(y) { [:new, y] })
        def a_in_block(a, &b)
          a.map do |x|
            r = b.call(x)
            b = ->(y) { -y }
            r
          end
        end
        class ACallable
          def call(x) = [:callable, x]
        end
        def a_obj(x, &b)
          b = ACallable.new
          b.call(x)
        end
        def a_float(&b)
          b = 1.5
          [1].each { b.call }
        end
        "##,
        ),
    );
}

/// A Proc that has a `call` of its own is called as a Proc: the block is
/// yielded to only while no Proc stands for it.
#[test]
fn call_honours_a_proc_s_own_call() {
    run_test_with_prelude(
        r##"
        pr = proc { |x| x }
        def pr.call(x) = [:singleton, x]
        sub = SubProc.new { |x| x }
        [
          bc(1, &pr),
          bc(1, &sub),
          nested([1], &pr),
          own_singleton(1) { |x| x },
        ]
        "##,
        &prelude(
            r##"
        class SubProc < Proc
          def call(x) = [:subclass, x]
        end
        def own_singleton(x, &b)
          def b.call(x) = [:own, x]
          b.call(x)
        end
        "##,
        ),
    );
}

/// The Proc exists once the method frame outlives the call, and is what
/// gets called then.
#[test]
fn call_after_the_frame_escaped() {
    run_test_with_prelude(
        r##"
        [
          e_lambda { |x| x * 7 }.call,
          e_thread { |x| x + 1 },
          e_enum { |x| x * 2 },
          e_binding { |x| x + 5 },
          e_eval { |x| x + 6 },
          e_eval_truth { }, e_eval_truth,
          EIter.new.each.next,
          EIter.new.each { |x| x }.size,
        ]
        "##,
        &prelude(
            r##"
        def e_lambda(&b) = -> { b.call(3) }
        def e_thread(&b) = Thread.new { b.call(4) }.value
        def e_enum(&b) = [1, 2].each_slice(1).map { |(x)| b.call(x) }
        def e_binding(&b)
          bd = binding
          [b.call(1), bd.local_variable_get(:b).call(2)]
        end
        def e_eval(&b) = eval("b.call(1)")
        def e_eval_truth(&b) = eval("b ? :given : :none")
        class EIter
          def each(&b)
            return to_enum(:each) unless b
            [1, 2, 3].each { |x| b.call(x) }
          end
        end
        "##,
        ),
    );
}

/// The methods of the next tests, which change `Proc` for good and so run
/// once: compiled before the change, they must notice it.
const ONCE: &str = r##"
    def bc(x, &b) = b.call(x)
    def guarded(x, &b) = b ? b.call(x) : :none
    def nested(a, &b) = a.map { |x| b.call(x) }
    def round(i)
      pr = proc { |x| x * 2 }
      [
        bc(i) { |x| x + 1 },
        nested([i]) { |x| x + 1 },
        bc(i, &:succ),
        bc(i, &pr),
        guarded(i) { |x| x },
        guarded(i),
      ]
    end
"##;

/// `Proc#call` replaced, removed, refined or shadowed is found again: the
/// `yield` is only for the builtin.
#[test]
fn call_with_proc_call_redefined() {
    run_test_once(&format!(
        r##"{ONCE}
        r = []
        40.times {{ |i| r << round(i) }}
        class Proc
          alias_method :__bp_call, :call
          def call(*a) = [:redefined, *a]
        end
        40.times {{ |i| r << round(i) }}
        class Proc
          alias_method :call, :__bp_call
          remove_method :__bp_call
        end
        40.times {{ |i| r << round(i) }}
        r
        "##
    ));
}

#[test]
fn call_with_proc_call_prepended() {
    run_test_once(&format!(
        r##"{ONCE}
        module PCallShadow
          def call(*a) = [:prepended, super]
        end
        r = []
        40.times {{ |i| r << round(i) }}
        Proc.prepend(PCallShadow)
        40.times {{ |i| r << round(i) }}
        r
        "##
    ));
}

#[test]
fn call_with_a_module_given_call_after_it_was_prepended() {
    run_test_once(&format!(
        r##"{ONCE}
        module PCallLate; end
        Proc.prepend(PCallLate)
        r = []
        40.times {{ |i| r << round(i) }}
        PCallLate.module_eval {{ def call(*a) = [:late, super] }}
        40.times {{ |i| r << round(i) }}
        r
        "##
    ));
}

/// The other ways `Proc#call` stops being the public builtin.
#[test]
fn call_with_proc_call_made_private() {
    run_test_once(&format!(
        r##"{ONCE}
        def e
          yield
        rescue NoMethodError
          :no_method
        end
        r = []
        40.times {{ |i| r << round(i) }}
        class Proc; private :call; end
        r << e {{ bc(1) {{ |x| x + 1 }} }}
        r << e {{ nested([1]) {{ |x| x + 1 }} }}
        r << e {{ bc(1, &:succ) }}
        class Proc; public :call; end
        40.times {{ |i| r << round(i) }}
        r
        "##
    ));
}

#[test]
fn call_with_proc_call_aliased_and_defined() {
    run_test_once(&format!(
        r##"{ONCE}
        r = []
        40.times {{ |i| r << round(i) }}
        class Proc
          alias_method :__bp_call, :call
          alias_method :call, :lambda?
        end
        r << (bc(1) {{ |x| x }} rescue :error)
        Proc.define_method(:call) {{ |*a| [:defined, a] }}
        40.times {{ |i| r << round(i) }}
        r
        "##
    ));
}

/// A module that reaches `Proc`'s ancestry through another one.
#[test]
fn call_with_a_module_included_in_a_prepended_one() {
    run_test_once(&format!(
        r##"{ONCE}
        module PCallOuter; end
        module PCallInner
          def call(*a) = [:inner, super]
        end
        Proc.prepend(PCallOuter)
        r = []
        40.times {{ |i| r << round(i) }}
        PCallOuter.prepend(PCallInner)
        pr = proc {{ |x| x + 1 }}
        # (CRuby's `yield` does not see this one for a block literal.)
        r << pr.call(1) << bc(1, &pr)
        r
        "##
    ));
}

#[test]
fn call_with_proc_call_removed() {
    run_test_once(&format!(
        r##"{ONCE}
        r = []
        40.times {{ |i| r << round(i) }}
        class Proc
          alias_method :__bp_call, :call
          undef_method :call
        end
        r << (begin; bc(1) {{ |x| x + 1 }}; rescue NoMethodError; :no_method; end)
        r << (begin; nested([1]) {{ |x| x + 1 }}; rescue NoMethodError; :no_method; end)
        class Proc
          alias_method :call, :__bp_call
          remove_method :__bp_call
        end
        40.times {{ |i| r << round(i) }}
        r
        "##
    ));
}

#[test]
fn call_with_proc_call_refined() {
    run_test_with_prelude(
        r##"
        [rbc(1) { |x| x + 1 }, rnested([1]) { |x| x + 1 }, rbc(1, &:succ)]
        "##,
        r##"
        module PCallRefine
          refine Proc do
            def call(*a) = [:refined, super]
          end
        end
        using PCallRefine
        def rbc(x, &b) = b.call(x)
        def rnested(a, &b) = a.map { |x| b.call(x) }
        "##,
    );
}

/// The call with a block of its own is an ordinary call.
#[test]
fn call_with_a_block_argument() {
    run_test_with_prelude(
        r##"
        pr = proc { 3 }
        [
          wb { |x, &c| [x, c.call] },
          wba(pr) { |x, &c| [x, c.call] },
        ]
        "##,
        &prelude(
            r##"
        def wb(&b) = b.call(1) { 2 }
        def wba(pr, &b) = b.call(1, &pr)
        "##,
        ),
    );
}

/// What the compiler knows of the parameter's slot when it is assigned in
/// compiled code: a literal, a float kept in a register (this frame's, or
/// the enclosing method's seen from an inlined block), and a method
/// compiled for a call without a block.
#[test]
fn slot_states_the_compiler_knows() {
    run_test_with_prelude(
        r##"
        r = []
        40.times do |i|
          r << [
            sf_truth(i) { }, sf_call(i) { }, sf_own(i) { },
            sc_call { }, sc_inner { }, sc_wrap,
          ]
        end
        r.uniq
        "##,
        r##"
        def sf_truth(x, &b)
          b = x * 1.5
          r = nil
          [1].each { r = b ? :t : :f }
          r
        end
        def sf_call(x, &b)
          b = x * 1.5
          [1].map { b.call(1) rescue :no_method }
        end
        def sf_own(x, &b)
          b = x * 1.5
          [(b ? :t : :f), (b.call(1) rescue :no_method)]
        end
        def sc_call(&b)
          b = nil
          [(b.call(1) rescue :no_method), b&.call(1), (b ? 1 : 2)]
        end
        def sc_inner(&b)
          b = :sym
          [1].map { [(b ? 1 : 2), (b.call(1) rescue :no_method)] }
        end
        def sc_none(&b) = b ? b.call(1) : :none
        def sc_none2(&b) = (b.call(1) rescue :no_method)
        def sc_wrap = [sc_none, sc_none2, sc_none { |x| x + 1 }, sc_none2 { |x| x + 2 }]
        "##,
    );
}

/// Neither makes a Proc, where reading the parameter as a value does.
#[test]
fn no_proc_is_made() {
    run_test_with_prelude(
        r##"
        # (The Proc of a `&:sym` is made once and kept.)
        bc(0, &:succ)
        GC.disable
        c0 = procs
        c1 = procs
        40.times do |i|
          truth { }
          untruth { }
          bc(i) { |x| x }
          guarded(i) { |x| x }
          safe(i) { |x| x }
          nested([i]) { |x| x }
          bc(i, &:succ)
        end
        c2 = procs
        40.times { value { } }
        c3 = procs
        GC.enable
        # What a count itself costs is `c1 - c0`.
        [c2 - c1 - (c1 - c0), c3 - c2 - (c1 - c0)]
        "##,
        &prelude(
            r##"
        def procs = ObjectSpace.each_object(Proc).count
        def value(&b) = b
        "##,
        ),
    );
}

/// The frame of the caller is not captured: its locals stay where the
/// compiled loop keeps them, and a later `binding` sees them.
#[test]
fn the_caller_is_not_captured() {
    run_test_with_prelude(
        r##"
        a = [1, 2, 3]
        t = 0
        (1..3).map { |x| t += x }
        guarded(1) { |x| t += x }
        nested(a) { |x| t += x }
        i = 0
        while i < 300
          t += bc(i) { |x| x + a.size }
          i += 1
        end
        [t, i, binding.local_variable_get(:t)]
        "##,
        PRELUDE,
    );
}

/// The method inlined into a loop, called with and without a block and
/// with a block that changes between calls.
#[test]
fn call_in_a_compiled_loop() {
    run_test_with_prelude(
        r##"
        pr = proc { |x| x * 2 }
        s = []
        i = 0
        while i < 60
          s << bc(i) { |x| x + 1 }
          s << guarded(i)
          s << guarded(i) { |x| -x }
          s << bc(i, &(i.odd? ? pr : :succ))
          s << safe(i)
          s << nested([i]) { |x| x + i }
          i += 1
        end
        s
        "##,
        PRELUDE,
    );
}

/// Methods small enough to run without a frame of their own (#2701): the
/// call site's block then answers for the parameter at compile time.
const FRAMELESS: &str = r##"
    class FlBox; attr_accessor :v; end
    def fl_y(x, &b) = yield(x)
    def fl_t(x, &b) = b ? yield(x) : -1
    def fl_c(x, &b) = b.call(x)
    def fl_s(x, &b) = b&.call(x)
    def fl_tc(x, &b) = b ? yield(x) : b.call(x)
    def fl_c2(x, y, &b) = b.call(x, y)
    def fl_cc(x, &b) = b.(x) + b.call(x)
    def fl_u(x, &b) = (b ? 1 : 2) + x
    def fl_n(x, &b) = x
    def fl_loop(n, &b)
      i = 0; s = 0
      while i < n
        s += b.call(i)
        i += 1
      end
      s
    end
"##;

/// Every kind of block argument at the call site, the literal block and
/// no block (the frameless ones) among them.
#[test]
fn frameless_method_and_every_kind_of_block() {
    run_test_with_prelude(
        r##"
        pr = proc { |z| z - 1 }
        r = []
        100.times do |i|
          r << fl_y(i) { |z| z + 1 }
          r << fl_t(i) { |z| z + 2 }
          r << fl_t(i)
          r << fl_c(i) { |z| z + 3 }
          r << fl_s(i) { |z| z + 4 }
          r << fl_s(i)
          r << fl_tc(i) { |z| z + 5 }
          r << fl_c2(i, 2) { |z, w| z * w }
          r << fl_cc(i) { |z| z + 6 }
          r << fl_u(i) { }
          r << fl_u(i)
          r << fl_n(i) { }
          r << fl_c(i, &pr)
          r << fl_c(i, &:succ)
          r << fl_t(i, &pr)
          r << fl_t(i, &nil)
          r << fl_y(i, &:to_s)
          r << fl_loop(i % 5) { |z| z + 1 }
        end
        r
        "##,
        FRAMELESS,
    );
}

/// The block leaves the frameless method by `break`, `next` or an
/// exception.
#[test]
fn frameless_method_and_jumps() {
    run_test_with_prelude(
        r##"
        r = []
        100.times do |i|
          r << (fl_c(i) { |z| break 77 if z == 99; z })
          r << (fl_c(i) { |z| next 78 if z == 98; z })
          begin
            r << fl_c(i) { |z| raise "boom" if z == 97; z }
          rescue => e
            r << e.message
          end
          begin
            r << fl_c(i)
          rescue NoMethodError => e
            r << e.class
          end
        end
        r
        "##,
        FRAMELESS,
    );
}

/// The compiled body is left after a side effect (an overflow, a result
/// of another class): the interpreter takes the call over in a frame made
/// of the window, where the parameter must read as not assigned and the
/// block as the call site's.
#[test]
fn frameless_method_left_after_a_side_effect() {
    run_test_with_prelude(
        r##"
        o = FlBox.new
        big = 4611686018427387903
        r = []
        100.times do |i|
          x = i == 90 ? big : i
          r << fl_m1(o, x) { |z| z }
          r << fl_m1(o, x)
          r << o.v
          r << fl_m2(o, x) { |z| z }
          r << fl_m3(o, i) { |z| i == 95 ? z + 0.5 : z }
        end
        r
        "##,
        &format!(
            r##"{FRAMELESS}
            def fl_m1(o, x, &b)
              o.v = x
              y = x + 1
              b ? yield(y) : -5
            end
            def fl_m2(o, x, &b)
              o.v = x
              y = x * 2
              b.call(y)
            end
            def fl_m3(o, x, &b)
              o.v = x
              r = b.call(x)
              r + 1
            end
            "##
        ),
    );
}

/// A parameter the method assigns, itself or from a block, or that
/// `binding` reaches, is read from its slot: such a method keeps its
/// frame.
#[test]
fn assigned_parameter_keeps_the_frame() {
    run_test_with_prelude(
        r##"
        r = []
        100.times do |i|
          r << fl_a1(i) { |z| z + 7 }
          r << fl_a2(i) { |z| z + 8 }
          r << fl_a3(i) { |z| z + 9 }
          r << fl_a4(i) { |z| z + 10 }
          r << fl_a5(i) { |z| z + 11 }
          r << fl_a6(i) { |z| z + 12 }
        end
        r
        "##,
        r##"
        def fl_a1(x, &b)
          b = nil if x.odd?
          b ? yield(x) : -x
        end
        def fl_a2(x, &b)
          [1].each { b = nil if x % 3 == 0 }
          b ? yield(x) : -x
        end
        def fl_a3(x, &b)
          b = proc { |z| z * 100 } if x % 5 == 0
          b.call(x)
        end
        def fl_a4(x, &b)
          binding.local_variable_set(:b, nil) if x % 7 == 0
          b ? yield(x) : -x
        end
        def fl_a5(x, &b)
          b = 3 if x % 4 == 0
          b ? (b == 3 ? 3 : yield(x)) : 0
        end
        def fl_a6(x, &b)
          [1].each { [2].each { b = nil if x % 6 == 0 } }
          b ? yield(x) : -x
        end
        "##,
    );
}

/// `Proc#call` is redefined while a loop is running the folded `yield`:
/// the very next call must find the new method, and the ones after it
/// too (the exit recompiles).
#[test]
fn frameless_method_with_proc_call_redefined_under_it() {
    run_test_once(&format!(
        r##"{FRAMELESS}
        def fl_run(n)
          i = 0; s = 0; o = []
          while i < n
            s += fl_c(i) {{ |z| z + 1 }}
            s += fl_s(i) {{ |z| z + 2 }}
            s += fl_tc(i) {{ |z| z + 3 }}
            if i == n / 2 && $fl_change
              $fl_change.call
            end
            i += 1
          end
          s
        end
        r = [fl_run(500), fl_run(500)]
        $fl_change = -> {{
          $fl_change = nil
          class Proc
            alias_method :__fl_call, :call
            def call(*a) = __fl_call(*a) * 2
          end
        }}
        r << fl_run(500) << fl_run(500) << fl_run(2000)
        class Proc
          alias_method :call, :__fl_call
          remove_method :__fl_call
        end
        r << fl_run(500)
        r
        "##
    ));
}

/// Methods whose `blk.call(..)` has arguments that run code: the
/// lowering copies a local receiver ahead of such operands, and the
/// call is a `yield` all the same (#2971).
const COMPUTED: &str = r##"
    def c_op(x, &b) = b.call(x + 1)
    def c_call(x, &b) = b.call(x.itself, "#{x}")
    def c_idx(a, &b) = b.call(a[0])
    def c_splat(a, &b) = b.call(*a)
    def c_lead(a, &b) = b.call(a[0], *a)
    def c_paren(x, &b) = (b).call(x + 1)
    def c_safe(x, &b) = b&.call(x + 1)
    def c_dot(x, &b) = b.(x + 1)
    def c_kw(x, &b) = b.call(x + 1, k: x)
    def c_kwsplat(a, &b) = b.call(*a, **{ k: a.size })
    def c_nested(a, &b) = a.map { |x| b.call(x + 1) }
    def c_loop(n, &b)
      i = 0
      s = 0
      while i < n
        s += b.call(i + 1)
        i += 1
      end
      s
    end
    def try
      yield
    rescue StandardError => e
      [e.class, e.message.sub(/0x\h+/, "XX")]
    end
"##;

/// Every kind of block, called with computed arguments.
#[test]
fn computed_arguments_and_every_kind_of_block() {
    run_test_with_prelude(
        r##"
        pr = proc { |x, y| [x, y] }
        la = lambda { |x| x * 7 }
        out = []
        40.times do |i|
          out << [
            c_op(i) { |x| x * 2 },
            c_op(i, &:succ),
            c_op(i, &pr),
            c_op(i, &la),
            c_op(i, &i.method(:+)),
            try { c_op(i) },
            try { c_op(i, &nil) },
            c_call(i) { |x, y| [x, y] },
            c_idx([i, 2]) { |x| x },
            c_idx([[i, 2]]) { |x, y| [x, y] },
            c_splat([i, 2]) { |x, y| [x, y] },
            c_splat([[i, 2]]) { |x, y| [x, y] },
            c_splat([]) { |x, y| [x, y] },
            c_splat([i, 2], &pr),
            try { c_splat([i, 2], &la) },
            c_lead([i, 2]) { |x, *y| [x, y] },
            c_paren(i) { |x| x * 3 },
            c_safe(i) { |x| x * 4 },
            c_safe(i),
            c_dot(i) { |x| x * 5 },
            c_kw(i) { |x, k:| [x, k] },
            c_kw(i) { |x, **o| [x, o] },
            c_kwsplat([i, 2]) { |x, y, k: 0| [x, y, k] },
            c_nested([i, 2]) { |x| x * 6 },
            c_loop(5) { |x| x + i },
          ]
        end
        [out.uniq.size, out[0], out[39]]
        "##,
        COMPUTED,
    );
}

/// The receiver is decided before the arguments run, as written: an
/// argument that assigns the parameter, reads it as a value (which makes
/// the Proc), or reaches it through a `binding` does not change which
/// block is called.
#[test]
fn computed_arguments_that_touch_the_parameter() {
    run_test_with_prelude(
        r##"
        out = []
        40.times do |i|
          out << [
            a_assign(i) { |y| [:given, y.class] },
            a_nil(i) { |y| [:given, y] },
            a_arity(i) { |a, y| [a, y] },
            a_same(i) { |a, y| [a, y] },
            a_binding(i) { |a, y| [a, y] },
            a_bset(i) { |y| [:given, y] },
            a_yield(i) { |y| y.is_a?(Integer) ? y + 100 : y },
            a_twice(i) { |y| y * 2 },
            a_nested(i) { |y| y * 2 },
            a_rescue(i) { |y| y },
            a_given(i) { |a, y| [a, y] },
            a_assign(i, &:class),
            a_twice(i, &:succ),
          ]
        end
        [out.uniq.size, out[0], out[39]]
        "##,
        r##"
        def a_assign(x, &b) = b.call(b = proc { |y| [:other, y] })
        def a_nil(x, &b) = b.call((b = nil; x + 1))
        def a_arity(x, &b) = b.call(b.arity, x + 1)
        def a_same(x, &b) = b.call(b.equal?(b), x.to_s)
        def a_binding(x, &b) = b.call(binding.local_variable_get(:b).class, x + 1)
        def a_bset(x, &b) = b.call((binding.local_variable_set(:b, proc { :set }); x + 1))
        def a_yield(x, &b) = b.call(yield(x + 1))
        def a_twice(x, &b) = b.call(b.call(x + 1))
        def a_nested(x, &b) = [1, 2].map { |i| b.call((b = proc { |y| -y }; i + x)) }
        def a_rescue(x, &b) = b.call(begin; raise "e"; rescue; x + 1; end)
        def a_given(x, &b) = b.call(block_given?.to_s, x + 1)
        "##,
    );
}

/// `break`, `next` and `return` out of a block called with a computed
/// argument, and an error raised by the argument or by the block.
#[test]
fn computed_arguments_and_jumps() {
    run_test_with_prelude(
        r##"
        def ret = (c_tail(1) { |y| return [:ret, y] }; :no)
        [
          (0...40).map { |i| c_tail(i) { |y| break y } },
          (0...40).map { |i| c_tail(i) { |y| next y * 2 } }.last,
          (0...40).map { ret }.last,
          (0...40).map { |i| try { c_op(nil) { } } }.last,
          (0...40).map { |i| try { c_op(i) { |y| raise "in block #{y}" } } }.last,
          (0...40).map { |i| try { c_splat(i) { |y| y } } }.last,
        ]
        "##,
        &format!(
            "{COMPUTED}{}",
            r##"
        def c_tail(x, &b) = [b.call(x + 1), :after]
        "##
        ),
    );
}

/// No Proc is made by a call with computed arguments, and the caller's
/// frame stays where its compiled loop keeps it.
#[test]
fn computed_arguments_make_no_proc() {
    run_test_with_prelude(
        r##"
        GC.disable
        c0 = procs
        c1 = procs
        a = [1, 2]
        t = 0
        i = 0
        while i < 300
          t += c_op(i) { |x| x + a.size }
          t += c_idx(a) { |x| x }
          t += c_splat(a) { |x, y| x + y }
          t += c_dot(i) { |x| x }
          t += c_safe(i) { |x| x }
          t += c_loop(3) { |x| x }
          i += 1
        end
        c2 = procs
        GC.enable
        [c2 - c1 - (c1 - c0), t, i, binding.local_variable_get(:t)]
        "##,
        &format!(
            "{COMPUTED}{}",
            r##"
        def procs = ObjectSpace.each_object(Proc).count
        "##
        ),
    );
}

/// `blk.call(*xs)` in a method that runs without a frame: an Array is
/// spread in place, and an operand that is not one leaves through the
/// exit, often enough for the site to be compiled for it.
#[test]
fn splat_call_in_a_frameless_method() {
    run_test_with_prelude(
        r##"
        def run(vs, n)
          i = 0
          s = []
          while i < n
            v = vs[i % vs.size]
            s << c_splat(v) { |x, y| [x, y] }
            s << c_splat(v) { |x| x }
            i += 1
          end
          [s.size, s.uniq]
        end
        o = Object.new
        def o.to_a = [7, 8]
        [
          run([[1, 2], [3], [], [[4, 5]], [6, 7, 8]], 400),
          run([[1, 2], nil, 3, o, { a: 1 }, 1..2], 600),
          run([[1, 2]], 400),
        ]
        "##,
        COMPUTED,
    );
}

/// `Proc#call` redefined before the call: the computed arguments go to
/// the method.
#[test]
fn computed_arguments_with_proc_call_redefined() {
    run_test_once(&format!(
        r##"{COMPUTED}
        r = (0...40).map {{ |i| [c_op(i) {{ |x| x }}, c_splat([i, 2]) {{ |x, y| [x, y] }}] }}.last
        class Proc
          alias_method :__c_call, :call
          def call(*a) = [:redefined, __c_call(*a)]
        end
        r2 = (0...40).map {{ |i| [c_op(i) {{ |x| x }}, c_splat([i, 2]) {{ |x, y| [x, y] }}, c_nested([i]) {{ |x| x }}] }}.last
        class Proc
          alias_method :call, :__c_call
          remove_method :__c_call
        end
        [r, r2]
        "##
    ));
}

/// Redefines `Proc#call` when an argument is evaluated for the `$at`-th
/// time (#3003). Each definition of `r_*` runs it from another kind of
/// argument.
const REDEFINING: &str = r##"
    $n = 0
    def redefine
      Proc.class_eval do
        alias_method :__r_call, :call
        def call(*a, **k) = [:redefined, __r_call(*a, **k)]
      end
    end
    def at(x)
      redefine if ($n += 1) == $at
      x
    end
    class RSplat
      def initialize(x) = @x = x
      def to_a = [at(@x), 1]
    end
    class RPlus
      def +(o) = at(o)
    end
    class RStr
      def to_s = at("s")
    end
    def r_call(x, &b) = b.call(at(x))
    def r_safe(x, &b) = b&.call(at(x))
    def r_kw(x, &b) = b.call(x, k: at(x))
    def r_kwsplat(x, &b) = b.call(x, **{ k: at(x) })
    def r_splat(x, &b) = b.call(*x)
    def r_op(x, &b) = b.call(x + 1)
    def r_str(x, &b) = b.call("a#{x}")
    def r_nested(x, &b) = [x, 1].map { |z| b.call(at(z)) }
    def r_twice(x, &b) = b.call(b.call(at(x)))
    def r_assign(x, &b) = b.call((b = proc { :other }; at(x)))
    def r_read(x, &b) = b.call((b.arity; at(x)))
    def r_loop(n, &b)
      i = 0
      r = []
      while i < n
        r << b.call(at(i))
        i += 1
      end
      r
    end
    # In the first call, in warm code, and in a compiled loop: `n` calls,
    # `Proc#call` redefined in the middle and put back afterwards.
    def rounds
      [2, 60, 300].map do |n|
        $n = 0
        $at = n / 2
        r = yield(n)
        Proc.class_eval do
          alias_method :call, :__r_call
          remove_method :__r_call
        end
        [r.index { |x| x.is_a?(Array) && x[0] == :redefined }, r]
      end
    end
"##;

macro_rules! redefined_by_an_argument {
    ($($name:ident: $code:expr;)*) => {$(
        /// `Proc#call` redefined by an argument of the very
        /// `blk.call(..)` that is being evaluated is the method called.
        #[test]
        fn $name() {
            run_test_once(&format!("{REDEFINING}\nrounds {{ |n| {} }}", $code));
        }
    )*};
}

redefined_by_an_argument! {
    argument_redefines_proc_call: "(0...n).map { |i| r_call(i) { |y| y } }";
    argument_redefines_proc_call_safe_navigation: "(0...n).map { |i| r_safe(i) { |y| y } }";
    argument_redefines_proc_call_keyword: "(0...n).map { |i| r_kw(i) { |y, k:| [y, k] } }";
    argument_redefines_proc_call_double_splat: "(0...n).map { |i| r_kwsplat(i) { |y, k: 0| [y, k] } }";
    argument_redefines_proc_call_splat: "(0...n).map { |i| r_splat(RSplat.new(i)) { |y, z| [y, z] } }";
    argument_redefines_proc_call_operator: "o = RPlus.new; (0...n).map { |i| r_op(o) { |y| y } }";
    argument_redefines_proc_call_interpolation: "o = RStr.new; (0...n).map { |i| r_str(o) { |y| y } }";
    argument_redefines_proc_call_in_a_block: "(0...n).flat_map { |i| r_nested(i) { |y| y } }";
    argument_redefines_proc_call_nested_call: "(0...n).map { |i| r_twice(i) { |y| y } }";
    argument_redefines_proc_call_and_assigns: "(0...n).map { |i| r_assign(i) { |y| [:given, y] } }";
    argument_redefines_proc_call_and_reads: "(0...n).map { |i| r_read(i) { |y| [:given, y] } }";
    argument_redefines_proc_call_symbol: "(0...n).map { |i| r_call(i, &:succ) }";
    argument_redefines_proc_call_proc: "pr = proc { |y| y }; (0...n).map { |i| r_call(i, &pr) }";
    argument_redefines_proc_call_loop: "r_loop(n) { |y| y }";
    argument_redefines_proc_call_outer_local: "t = 0; r = (0...n).map { |i| r_call(i) { |y| t += y } }; r << t";
}

/// The same with a module prepended to `Proc` by the argument.
#[test]
fn argument_prepends_to_proc() {
    run_test_once(
        r##"
        module RShadow
          def call(*a) = [:prepended, super]
        end
        def shadow(x, now)
          Proc.prepend(RShadow) if now
          x
        end
        def r_p(x, now, &b) = b.call(shadow(x, now))
        (0...80).map { |i| r_p(i, i == 50) { |y| y } }
        "##,
    );
}
