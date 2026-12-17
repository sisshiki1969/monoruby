//! `send` / `__send__` from JIT-compiled code must answer what the
//! interpreter answers.
//!
//! The JIT inlines `send` (`Codegen::object_send_inline`) and resolves the
//! name itself, through a per-call-site symbol cache. Two things went
//! wrong there: a name it could not resolve raised instead of reaching
//! `method_missing`, and the cache — keyed by name alone — handed one
//! class's method to another class's receiver.

extern crate monoruby;
use monoruby::tests::*;

/// Every argument shape the inlined `send` accepts, from a loop hot enough
/// to be compiled: no arguments, several, a block, and the `send(*ary)`
/// splat form that takes its own branch through the resolution.
#[test]
fn send_to_a_missing_method_reaches_method_missing() {
    run_test(
        r##"
        class MM
          def method_missing(name, *args, &blk) = [:mm, name, args, blk ? blk.call : nil]
          def respond_to_missing?(*) = true
        end
        m = MM.new
        res = []
        i = 0
        while i < 60
          res << m.send(:whatever)
          res << m.__send__(:whatever, 1, 2)
          res << m.send(:whatever) { :from_block }
          res << m.send(*[:whatever, 3])
          # A splat of something that is not an Array: the value is the
          # name, with no arguments after it.
          res << m.send(*:whatever)
          res << m.send("whatever_str")
          i += 1
        end
        res.uniq
        "##,
    );
}

/// One `send` site, several receiver classes: each call must reach the
/// method of *its* receiver's class. The per-call-site symbol cache holds
/// `name -> FuncId`, which is one class's answer, so it is retired when
/// the receiver class changes; without that, `b.send(:m)` ran `A#m` with
/// `self` a `B`.
#[test]
fn a_polymorphic_send_site_keeps_receivers_apart() {
    run_test(
        r##"
        class A
          def one(x) = [:a_one, x]
          def two(x) = [:a_two, x]
        end
        class B
          def one(x) = [:b_one, x]
          def two(x) = [:b_two, x]
        end
        objs = [A.new, B.new]
        names = [:one, :two]
        res = []
        i = 0
        while i < 60
          objs.each { |o| names.each { |n| res << o.send(n, 0) } }
          i += 1
        end
        res.uniq
        "##,
    );
}

/// The same, where one class answers through `method_missing` and the
/// other has the method — the shape that first exposed both bugs.
#[test]
fn missing_sends_keep_their_receiver_and_name() {
    run_test(
        r##"
        class A
          def method_missing(name, *args) = [:a, name, args]
        end
        class B
          def method_missing(name, *args) = [:b, name, args]
          def real(x) = [:b_real, x]
        end
        objs = [A.new, B.new]
        names = [:one, :two, :real]
        res = []
        i = 0
        while i < 60
          objs.each do |o|
            names.each do |n|
              res << o.send(n, i % 2)
            end
          end
          i += 1
        end
        res.uniq
        "##,
    );
}

/// With no `method_missing` anywhere, the JIT-compiled `send` still raises
/// NoMethodError, and says what the interpreter says.
#[test]
fn send_without_method_missing_still_raises() {
    run_test(
        r##"
        o = Object.new
        raised = nil
        i = 0
        while i < 60
          begin
            o.send(:no_such_method_here)
          rescue NoMethodError => e
            raised = e.message
          end
          i += 1
        end
        raised
        "##,
    );
    // `send` reaches a private method, which is the whole point of it —
    // that must not be diverted into `method_missing`.
    run_test(
        r##"
        class P
          def method_missing(name, *args) = :missed
          private def hidden = :private_answer
        end
        p1 = P.new
        res = []
        i = 0
        while i < 60
          res << p1.send(:hidden)
          i += 1
        end
        res.uniq
        "##,
    );
}

/// One hot splat site changes method and arity. The method name must
/// never land in argument slot 0, including when the array is heap-backed.
#[test]
fn send_splat_copies_only_the_arguments_in_order() {
    run_test(
        r##"
        class SplatTarget
          def zero = :empty
          def pair(a, b) = [a, b]
          private def many(a, b, c, d, e, f) = [a, b, c, d, e, f]
          def optional(a, b = 23) = [a, b]
          def rest(a, *tail) = [a, tail]
        end
        obj = SplatTarget.new
        pair = [:pair, nil, false]
        calls = [[:zero], pair, [:many, 1, nil, :x, 'a', false, 6],
                 [:optional, :a], [:rest, 5, 6, 7], ["pair", 2, 3]]
        result = []
        i = 0
        while i < 120
          pair[1] = i
          result << obj.__send__(*calls[i % calls.length])
          i += 1
        end
        result.last(6)
        "##,
    );
}

/// A miss on the length guard needs the ordinary arity error, and an
/// empty array must be rejected before reading a stale element zero.
#[test]
fn send_splat_checks_length_before_copying() {
    run_test(
        r##"
        class SplatArity
          def pair(a, b) = [a, b]
        end
        obj = SplatArity.new
        empty = [:pair, 1, 2, 3, 4, 5, 6]
        empty.pop until empty.empty?
        calls = [[:pair, 1, 2], [:pair, 1], [:pair, 1, 2, 3], [], empty]
        result = []
        i = 0
        while i < 100
          begin
            result << obj.send(*calls[i % calls.length])
          rescue ArgumentError
            result << :arity
          end
          i += 1
        end
        result.last(5)
        "##,
    );
}

/// A local constant and two different specializations of the same
/// parameter must each dispatch under the right name. A later redefinition
/// invalidates the direct call, including one to a private method.
#[test]
fn send_with_a_propagated_name() {
    run_test(
        r#"
        class Propagated
          private def plus(x) = x + 1
          def minus(x) = x - 1
          def invoke(name, x) = __send__(name, x)
          def local(x)
            op = :plus
            send(op, x)
          end
          def run
            i = sum = 0
            while i < 120
              sum += local(i) + invoke(:plus, i) + invoke(:minus, i)
              i += 1
            end
            sum
          end
        end
        obj = Propagated.new
        before = obj.run
        class Propagated
          private def plus(x) = x + 42
        end
        [before, obj.run, obj.invoke("minus", 8)]
        "#,
    );
}

/// The same bytecode may also run without any constant argument.
#[test]
fn observed_send_name_is_not_a_proof() {
    run_test(
        r#"
        class VariableName
          def left = :l
          def right = :r
          def pick(which) = send(which)
        end
        x = VariableName.new
        names = [:left, :right, "right"]
        results = []
        120.times { |i| results << x.pick(i < 60 ? :left : names[i % 3]) }
        [results.first, results.last(6)]
        "#,
    );
}

/// Warm a single tuple, then change each component of the same array,
/// its length, its representation and the target method. The miss arm
/// must still bind and dispatch the current values.
#[test]
fn send_splat_guards_the_whole_tuple() {
    run_test(
        r#"
        class TupleCPU
          def read = 3
          def write = 5
          private def exec(op, a, b) = [send(op), a, b]
          def other(*args) = args
          def run(ary)
            last = nil
            i = 0
            while i < 80
              last = __send__(*ary)
              i += 1
            end
            last
          end
        end
        cpu = TupleCPU.new
        ary = [:exec, :read, :x, :y]
        res = [cpu.run(ary)]
        ary[1] = :write
        res << cpu.run(ary)
        ary[1] = :read
        ary[2] = :z
        res << cpu.run(ary)
        ary[2] = :x
        ary[3] = 42
        res << cpu.run(ary)
        ary[3] = :y
        ary[0] = :other
        res << cpu.run(ary)
        ary.concat([1, 2, 3, 4])
        res << cpu.run(ary)
        ary.pop(4)
        ary[0] = :exec
        res << cpu.run(ary)
        class TupleCPU
          def read = 7
        end
        res << cpu.run(ary)
        class TupleCPU
          def exec(a, b, c) = [c, b, a]
        end
        res << cpu.run(ary)
        res
        "#,
    );
}

#[test]
fn send_splat_symbol_parameter_survives_gc_and_fallback() {
    run_test(
        r#"
        class UnaryCPU
          def execute(name)
            GC.start if @collect
            send(name)
          end
          def on = 1
          def off = 2
          def collect! = (@collect = true)
          def run(ary) = send(*ary)
        end
        cpu = UnaryCPU.new
        ary = [:execute, :on]
        sum = 0
        150.times { sum += cpu.run(ary) }
        cpu.collect!
        [sum, cpu.run(ary), cpu.run([:execute, :off]), cpu.run(["execute", "on"])]
        "#,
    );
}

#[test]
fn send_splat_keeps_the_alias_for_callee() {
    run_test_once(
        r#"
        class AliasedSplat
          def value(s) = [__callee__, __method__, s]
          alias other value
          def run(a)
            i = 0
            names = []
            while i < 1200
              names << send(*a)
              i += 1
            end
            names.uniq
          end
        end
        AliasedSplat.new.run([:other, :x])
        "#,
    );
}
