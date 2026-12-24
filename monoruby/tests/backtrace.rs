//! Differential coverage for `Exception#backtrace` / `#backtrace_locations`
//! / `#set_backtrace`: the raise-time stack is captured in full (even when
//! the exception is raised and rescued within the same method), frame
//! labels use fully-qualified class names, and the returned array is
//! memoized. Compared against the reference CRuby.

use monoruby::tests::*;

#[test]
fn backtrace_includes_callers_when_rescued_in_same_method() {
    run_test_once(
        r#"
        def inner
          begin
            raise "x"
          rescue => e
            return e.backtrace.map { |l| l.sub(/\A.*:(\d+:in )/, '\1') }
          end
        end
        def outer; inner; end
        outer
        "#,
    );
}

#[test]
fn backtrace_propagated_full_chain() {
    run_test_once(
        r#"
        def a; raise "x"; end
        def b; a; end
        def c; b; end
        begin
          c
        rescue => e
          e.backtrace.map { |l| l.sub(/\A.*:(\d+:in )/, '\1') }
        end
        "#,
    );
}

#[test]
fn backtrace_uses_qualified_class_name() {
    run_test_once(
        r#"
        module NsX
          class Cx
            def self.boom; raise "x"; end
          end
        end
        begin
          NsX::Cx.boom
        rescue => e
          e.backtrace.first.sub(/\A.*:\d+:in /, '')
        end
        "#,
    );
}

#[test]
fn backtrace_array_is_memoized_and_mutable() {
    run_test_once(
        r#"
        begin
          raise "x"
        rescue => e
          e.backtrace.unshift("first")
          [e.backtrace[0], e.backtrace.equal?(e.backtrace), e.dup.backtrace.equal?(e.backtrace)]
        end
        "#,
    );
}

#[test]
fn set_backtrace_strings_leaves_locations_nil() {
    run_test_once(
        r#"
        err = RuntimeError.new
        before = [err.backtrace, err.backtrace_locations]
        err.set_backtrace(["a.rb:1:in 'x'"])
        [before, err.backtrace, err.backtrace_locations]
        "#,
    );
}

#[test]
fn backtrace_of_unraised_exception_is_nil() {
    run_tests(&[
        r#"Exception.new.backtrace"#,
        r#"Exception.new.backtrace_locations"#,
        r#"RuntimeError.new("x").backtrace"#,
    ]);
}

/// An argument that cannot be bound (a wrong arity, a missing or
/// unknown keyword) is raised from the callee's frame, which CRuby
/// reports at the line of its `def` / block rather than as `<internal>`
/// (#1870) — whichever way the callee was reached.
#[test]
fn argument_error_frame_is_the_callee_definition() {
    run_test_once(
        r#"
        def m(a)
        end
        def k(a:, b: 1)
        end
        def o(a, b = 1,
              c = 2)
        end
        class C
          def im(x) = x
          define_method(:dm) { |x| x }
        end
        def show
          yield
        rescue => e
          # Only the callee's own frame: the frames between it and the
          # caller differ for `send` / `Method#call` (#1894).
          loc = e.backtrace_locations[0]
          [e.message, e.backtrace[0].sub(/\A.*:(\d+:in )/, '\1'), loc.lineno, loc.label]
        end
        l = ->(a) {}
        pr = proc { |a:| }
        [
          show { m },
          show { m(1, 2) },
          show { k },
          show { k(a: 1, c: 2) },
          show { o },
          show { C.new.im },
          show { C.new.dm },
          show { send(:m) },
          show { method(:m).call },
          show { l.call },
          show { pr.call },
        ]
        "#,
    );
}

/// The same, once the caller is JIT-compiled: the direct call, and the
/// inlined `send` / `Method#call` fast paths that check a simple
/// callee's arity in the caller's code.
#[test]
fn argument_error_frame_is_the_callee_definition_jit() {
    // `run_test_once`: the loops warm the JIT themselves, and the
    // repeated copies `run_test` makes would move the line numbers.
    run_test_once(
        r#"
        def m(a)
        end
        class C
          def im(x) = x
        end
        def direct = m
        def snd(o, n) = o.send(n)
        def mcall(mm) = mm.call
        r = []
        mm = method(:m)
        c = C.new
        [
          -> { direct },
          -> { snd(self, :m) },
          -> { snd(c, :im) },
          -> { mcall(mm) },
          -> { c.im(1, 2) },
        ].each do |f|
          200.times do
            f.call
          rescue ArgumentError => e
            r << [e.message, e.backtrace[0].sub(/\A.*:(\d+:in )/, '\1')]
          end
        end
        r.tally
        "#,
    );
}

// A `const_missing` hook (or an autoload's `require`) runs as a call made
// by the constant reference: the frame that holds the reference is at the
// reference's line in `caller`, not at the line its method starts (#2335).
#[test]
fn const_missing_caller_is_at_the_reference() {
    run_test_once(
        r#"
        module CmM
          def self.const_missing(n) = caller(0, 2).map { |l| l.sub(/\A.*:(\d+:in )/, '\1') }
        end
        def cm_f
          y = 1
          CmM::W
        end
        r = []
        r << CmM::X
        x = 1
        r << [
          CmM::Y]
        r << cm_f
        # Compiled code: the method and the loop are hot.
        v = nil
        30.times { |i| v = cm_f }
        r << v
        30.times { |i|
          v = CmM::Q
        }
        r << v
        r
        "#,
    );
}

#[test]
fn const_missing_caller_is_at_the_reference_unqualified() {
    run_test_once(
        r#"
        class CmC
          def self.const_missing(n) = caller(0, 2).map { |l| l.sub(/\A.*:(\d+:in )/, '\1') }
          def self.g
            x = 1
            Nope
          end
        end
        [CmC.g, CmC::Nope2]
        "#,
    );
}

#[test]
fn autoload_require_caller_is_at_the_reference() {
    run_test_once(
        r#"
        path = "/tmp/monoruby_autoload_caller_#{$$}.rb"
        File.write(path, "$al_caller = caller(0, 3).map { |l| l.sub(/\\A.*:(\\d+:in )/, '\\1') }\nmodule AlCaller; end\n")
        autoload :AlCaller, path
        x = 1
        AlCaller
        File.delete(path)
        $al_caller
        "#,
    );
}

#[test]
fn builtin_ruby_frames_show_at_the_callers_line() {
    // The methods builtins/*.rb defines are C functions in CRuby, and
    // CRuby (3.4+) shows its own `<internal:...>` frames at the caller's
    // line too: `Integer#times`, `Array#each` / `#map`, `Kernel#Float`
    // and `Array#first` show where they were called, nested ones the
    // outermost caller's line, and a `__` helper (`__float`, `__first`)
    // has no frame. The same for `caller` / `caller_locations`.
    run_test_once(
        r##"
        def strip(locs) = locs.map { |l| [l.path == __FILE__, l.lineno, l.label] }
        def bt
          yield
        rescue => e
          [e.message, strip(e.backtrace_locations.first(4)),
           e.backtrace.first(3).map { |l| l.sub(/\A.*:(\d+:in )/, '\1') }]
        end
        def here = caller_locations(0, 4)
        res = []
        res << bt { 1.times { raise "a" } }
        res << bt { [1].map { [2].each { raise "b" } } }
        res << bt { Float("zz") }
        res << bt { [1, 2].first(-1) }
        res << bt { [1, 2].last("x") }
        res << strip([1].map { here }.first)
        res << [1].each { res << caller(0, 2).map { |l| l.sub(/\A.*:(\d+:in )/, '\1') } }
        res
        "##,
    );
}

/// The body of a string `class_eval` / `module_eval` / `instance_eval` is
/// labelled like the frame the eval was written in, as `Kernel#eval`'s
/// is, and does not count as a block level for blocks inside it; the
/// frame of `module_eval` / `module_exec` is labelled with that name, not
/// `class_eval` / `class_exec` (#2360).
#[test]
fn backtrace_labels_of_receiver_evals() {
    run_test_once(
        r##"
        def bt = yield.backtrace.first(2).map { |l| l.sub(/\A.*?:\d+:in /, "") }
        res = []
        res << bt { begin; eval("raise 'x'"); rescue => e; e; end }
        res << bt { begin; String.class_eval("raise 'x'"); rescue => e; e; end }
        res << bt { begin; String.module_eval("raise 'x'"); rescue => e; e; end }
        res << bt { begin; Object.new.instance_eval("raise 'x'"); rescue => e; e; end }
        res << bt { begin; binding.eval("raise 'x'"); rescue => e; e; end }
        def bt_m = String.class_eval("raise 'x'")
        res << bt { begin; bt_m; rescue => e; e; end }
        class BtFoo; def self.k = class_eval("raise 'x'"); end
        res << bt { begin; BtFoo.k; rescue => e; e; end }
        res << bt { begin; String.class_eval("[1].each { raise 'x' }"); rescue => e; e; end }
        def bt_m2 = String.class_eval("[1].each { [2].each { raise 'x' } }")
        res << bt { begin; bt_m2; rescue => e; e; end }
        def bt_m3 = Object.new.instance_eval("caller_locations(0, 1)[0].label")
        res << bt_m3
        res << bt { begin; String.module_exec { raise 'y' }; rescue => e; e; end }
        res << bt { begin; String.class_exec { raise 'y' }; rescue => e; e; end }
        res << (String.method(:module_eval) == String.method(:class_eval))
        res << (String.method(:module_exec) == String.method(:class_exec))
        res << [String.method(:module_eval).original_name, String.method(:module_exec).original_name]
        res
        "##,
    );
}

/// An argument error starts at the callee's frame when the arguments do
/// not fit its parameters. Everything else that goes wrong before the
/// callee is entered is the caller's: keywords passed to a `**nil` callee
/// (#3024), and a splatted object that does not convert.
#[test]
fn errors_of_a_call_that_reached_no_callee() {
    run_test_with_prelude(
        r##"
        CALLS.map do |call|
          begin
            call.call
          rescue ArgumentError, TypeError => e
            [e.message, e.backtrace.map { |l| l[/in .*/] }.take_while { |l| !l.include?("map") }]
          end
        end
        "##,
        r##"
        def arg(a, **nil) = a
        def rest(*a, **nil) = a
        def kw(*a, k: 1) = a
        def req(k:) = k
        def fwd(...) = arg(...)
        ruby2_keywords def r2k(*a) = rest(*a)
        def yielder(**o) = yield(1, **o)
        class ToHash; def to_hash = raise(ArgumentError, "to_hash"); end
        class NotHash; def to_hash = 3; end
        class ToA; def to_a = raise(ArgumentError, "to_a"); end
        class NotA; def to_a = 3; end
        class ToAry; def to_ary = raise(ArgumentError, "to_ary"); end
        CALLS = [
          -> { arg(1, k: 2) },
          -> { h = { k: 2 }; arg(1, **h) },
          -> { rest(*[1], k: 2) },
          -> { fwd(1, k: 2) },
          -> { r2k(1, k: 2) },
          -> { send(:arg, 1, k: 2) },
          -> { yielder(k: 2) { |a, **nil| a } },
          -> { ->(a, **nil) { a }.call(1, k: 2) },
          -> { kw(1, **ToHash.new) },
          -> { arg(1, **ToHash.new) },
          -> { kw(1, **NotHash.new) },
          -> { kw(1, **1) },
          -> { kw(*ToA.new) },
          -> { kw(*NotA.new) },
          -> { [ToAry.new].each { |a, b| a } },
          -> { arg },
          -> { arg(1, 2) },
          -> { req },
          -> { kw(z: 1) },
        ]
        "##,
    );
}
