extern crate monoruby;
use monoruby::tests::*;

// #2620: a method of monoruby's Ruby-written core (`builtins/*.rb`) is
// defined from its parameters and compiled by its first call
// (doc/lazy_compile.md). Each test runs in an interpreter of its own, so
// the calls below are first calls: every way a method can be entered has
// to get the body compiled.

/// Runs *code* in the real binary with *args* in front, and answers its
/// stdout and stderr.
fn spawn_with(args: &[&str], env: &[(&str, &str)], code: &str) -> (String, String) {
    let mut cmd = std::process::Command::new(env!("CARGO_BIN_EXE_monoruby"));
    cmd.arg("--disable=gems").args(args).arg("-e").arg(code);
    for (k, v) in env {
        cmd.env(k, v);
    }
    let out = cmd.output().unwrap();
    let err = String::from_utf8_lossy(&out.stderr).into_owned();
    assert!(out.status.success(), "{err}");
    (String::from_utf8_lossy(&out.stdout).into_owned(), err)
}

#[test]
fn first_call_from_a_call_site() {
    run_test_once("[1, 2, 3, 4, 5].each_slice(2).to_a");
    run_test_once("(1..5).each_cons(2).to_a");
    run_test_once("[5, 9, -3].map { |x| x.clamp(1, 6) }");
    run_test_once("[3, 1, 2].min_by { |x| -x }");
    run_test_once("%w[a bb ccc].partition { |s| s.size.odd? }");
    run_test_once("[1, 2, 3].each_with_object([]) { |x, a| a.unshift(x) }");
    run_test_once("{ a: 1, b: 2 }.each_with_index.map { |(k, v), i| [k, v * i] }");
}

#[test]
fn first_call_by_send_and_method_objects() {
    run_test_once("5.send(:clamp, 1, 3)");
    run_test_once("5.public_send(:clamp, 1, 3)");
    run_test_once("5.__send__(:clamp, 1, 3)");
    run_test_once("5.method(:clamp).call(1, 3)");
    run_test_once("5.method(:clamp).to_proc.call(1, 3)");
    run_test_once("5.method(:clamp).unbind.bind(7).call(1, 3)");
    run_test_once("Comparable.instance_method(:clamp).bind_call(5, 1, 3)");
    run_test_once("[[4, 5]].map(&:each_with_index).map(&:to_a)");
    run_test_once("[[3, 1, 2]].map(&:minmax)");
    run_test_once("[1, 2, 3].each_slice(2).method(:to_a).call");
}

#[test]
fn first_call_by_super_alias_and_define_method() {
    run_test_once(
        r#"
        class A < Array
          def each_slice(n) = super.to_a.reverse
          def each_cons(n)
            super
          end
        end
        a = A.new([1, 2, 3])
        [a.each_slice(2), a.each_cons(2).to_a]
        "#,
    );
    run_test_once(
        r#"
        class Array
          alias my_slice each_slice
          alias_method :my_cons, :each_cons
        end
        [[1, 2, 3].my_slice(2).to_a, [1, 2, 3].my_cons(2).to_a]
        "#,
    );
    run_test_once(
        r#"
        class C
          include Comparable
          attr_reader :v
          def initialize(v) = @v = v
          def <=>(o) = v <=> o.v
          define_method(:cl, Comparable.instance_method(:clamp))
        end
        [C.new(5).cl(C.new(1), C.new(3)).v, C.new(2).between?(C.new(1), C.new(3))]
        "#,
    );
}

#[test]
fn first_call_in_a_fiber_and_a_thread() {
    run_test_once("Fiber.new { [1, 2, 3].each_cons(2).to_a }.resume");
    run_test_once("Thread.new { 5.clamp(1, 3) }.value");
    run_test_once(
        r#"
        e = Enumerator.new { |y| [1, 2, 3, 4].each_slice(3) { |s| y << s } }
        [e.next, e.next]
        "#,
    );
}

#[test]
fn first_call_from_a_hot_method() {
    // The same, with the caller compiled along the way.
    run_test("[1, 2, 3, 4, 5].each_slice(2).to_a.size + 5.clamp(1, 3)");
    run_test(
        r#"
        def f(a, cold)
          x = [a, a + 1, a + 2]
          return x.each_cons(2).to_a if cold
          x[0] + x[2]
        end
        s = 0
        200.times { |i| s += f(i, false) }
        [s, f(1, true)]
        "#,
    );
}

#[test]
fn a_call_that_raises_before_the_method_is_entered() {
    // The arity is the header's; the body is compiled by a later call.
    run_test_once(
        r#"
        a = begin; [1].each_slice; rescue ArgumentError => e; e.message; end
        b = begin; [1].each_slice(1, 2, 3); rescue ArgumentError => e; e.message; end
        [a, b, [1, 2, 3].each_slice(2).to_a]
        "#,
    );
    run_test(
        r#"
        def g(x) = x.each_cons
        r = begin; g([1]); rescue ArgumentError => e; e.message; end
        [r, [1, 2, 3].each_cons(2).to_a]
        "#,
    );
}

#[test]
fn reflection_does_not_depend_on_the_body() {
    run_test_once(
        r#"
        ms = [Array.instance_method(:each_slice), Comparable.instance_method(:clamp),
              Enumerable.instance_method(:each_cons)]
        look = -> { ms.map { |m| [m.arity, m.parameters, m.name, m.owner, m.source_location] } }
        a = look.()
        [1, 2, 3].each_slice(2).to_a; 5.clamp(1, 3); (1..3).each_cons(2).to_a
        a == look.()
        "#,
    );
    run_test_once("[1].respond_to?(:each_slice) && Array.method_defined?(:each_slice)");
    run_test_once("Array.instance_method(:each_slice) == Array.instance_method(:each_slice)");
}

#[test]
fn no_unused_block_warning_for_a_body_not_compiled_yet() {
    // Whether a method uses its block is a fact of the body: the first
    // call must not be judged from the header.
    let (out, err) = spawn_with(
        &["-W"],
        &[],
        r#"[3, 1].min_by { |x| x }
           [1, 2].each_slice(1) { }
           (1..3).each_cons(2) { }
           [1, 2].each_with_object([]) { }
           print :done"#,
    );
    assert_eq!(out, "done");
    assert_eq!(err, "");
}

#[test]
fn first_call_while_traced() {
    // A body compiled in trace mode raises its `:call` like any other.
    let (out, _) = spawn_with(
        &[],
        &[],
        r#"ev = []
           tp = TracePoint.new(:call, :return) { |t| ev << [t.event, t.method_id] }
           r = tp.enable { [1, 2, 3].each_cons(2).to_a }
           print [r, ev.include?([:call, :each_cons]), ev.include?([:return, :each_cons]),
                  [1, 2, 3].each_cons(2).to_a].inspect"#,
    );
    assert_eq!(out, "[[[1, 2], [2, 3]], true, true, [[1, 2], [2, 3]]]");
}

#[test]
fn what_looks_at_a_body_compiles_it() {
    // An instruction sequence and a TracePoint target are asked about
    // the body — its blocks, its lines, its events: a method nothing has
    // called answers as one compiled at its `def` does.
    let code = r#"m = [1].method(:each_cons)
       is = TracePoint::InstructionSequence.of(m)
       ch = []; is.each_child { |c| ch << c.label }
       lines = {}; is.traceable_lines_rec(lines)
       ev = []
       tp = TracePoint.new(:call, :b_call, :line) { |t| ev << t.event }
       tp.enable(target: [1].method(:each_slice)) { [1, 2, 3].each_slice(2) { } }
       print [ch.uniq, lines.size > 3, is.type, is.label, ev.uniq.sort].inspect"#;
    let (lazy, _) = spawn_with(&[], &[], code);
    let (eager, _) = spawn_with(&[], &[("MONORUBY_LAZY_COMPILE", "off")], code);
    assert_eq!(
        lazy,
        r#"[["block in each_cons"], true, :method, "each_cons", [:b_call, :call, :line]]"#
    );
    assert_eq!(lazy, eager);
}

#[test]
fn eager_compile_gives_the_same_answers() {
    let code = r#"a = (1..40).to_a
       r = 60.times.map { |i| a.each_slice(7).map(&:sum).sum + a.min_by { -_1 } + i.clamp(3, 9) }
       print [r.sum, a.partition(&:odd?).map(&:size), a.each_cons(3).count].inspect"#;
    let (lazy, _) = spawn_with(&[], &[], code);
    let (eager, _) = spawn_with(&[], &[("MONORUBY_LAZY_COMPILE", "off")], code);
    assert_eq!(lazy, "[52101, [20, 20], 38]");
    assert_eq!(lazy, eager);
}
