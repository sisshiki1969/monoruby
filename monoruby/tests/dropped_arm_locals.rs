//! An arm of an `if` that a literal condition rules out is not compiled, but
//! the locals assigned in it are locals of the scope all the same: a block
//! or `binding` can name them (#3164). It used to be a RuntimeError when the
//! file was compiled, so nothing of the script ran.

extern crate monoruby;
use std::process::Command;

/// Run *script* as a program on both, with and without the JIT: the harness
/// evaluates its code inside a method, and the top level is a scope of its
/// own kind.
fn run_both(script: &str) {
    let run = |cmd: &mut Command| {
        let out = cmd.args(["-e", script]).output().unwrap();
        String::from_utf8_lossy(&out.stdout).into_owned()
    };
    let expected = run(Command::new(monoruby::tests::ruby_path()).arg("--disable=rubyopt"));
    assert!(!expected.is_empty());
    for jit in [&[][..], &["--no-jit"]] {
        let res = run(Command::new(env!("CARGO_BIN_EXE_monoruby"))
            .env_remove("RUBYOPT")
            .env_remove("RUBYLIB")
            .args(jit));
        assert_eq!(res, expected, "{jit:?}: {script}");
    }
}

#[test]
fn toplevel() {
    run_both(
        r##"
        if false; u = 1; end
        [1].each { p u }
        unless true; v, (w, *x) = 1; end
        [1].each { p v, w, x }
        true ? 1 : (y = 2)
        [1].each { y = (y || 0) + 1 }
        p y
        if true; 1; elsif (z = 2); 3; end
        p binding.local_variables, binding.local_variable_get(:z)
        "##,
    );
    run_both("BEGIN { if false; u = 1; end }; [1].each { p u }");
    // The slots are given out in the order of first appearance.
    run_both("a = 1; if false; b = 1; end; c = 1; p binding.local_variables; d = 1");
}

#[test]
fn class_bodies() {
    run_both(
        r##"
        class C
          if false; a = 1; end
          [1].each { p a }
          define_method(:a) { a }
        end
        p C.new.a
        module M
          unless true; a = 1; end
          p local_variables, [1].map { a }
        end
        class << self
          if nil; a = 1; end
          [1].each { a = 5 }
          p a
        end
        "##,
    );
}

#[test]
fn eval_and_binding() {
    run_both(
        r##"
        eval "if false; u = 1; end; [1].each { p u }"
        def m(s) = eval(s, binding)
        p m("if false; s = 1; t = 2; end; [1].map { [s.class, t] }")
        b = binding
        b.eval("z = 2")
        b.eval("if false; z = 3; y = 4; end; [1].each { p z, y }")
        p b.local_variable_defined?(:y), b.local_variable_get(:z)
        p instance_eval("if false; h = 1; end; [1].map { h }")
        p String.class_eval("if false; h = 1; end; [1].map { h }")
        "##,
    );
}

#[test]
fn methods_and_blocks() {
    run_both(
        r##"
        def m(a, u = (if false; w = 1; end; 2), &b)
          if false; b = 1; c = 2; end
          [1].map { [a, u, w, b.call, c] }
        end
        100.times { m(1) { 3 } }
        p m(1) { 3 }
        l = -> { if false; u = 1; end; -> { u }.() }
        p l.()
        def n(x)
          if false
            begin; rescue => e; end
            for i in [1] do end
            /(?<r>x)/ =~ "x"
            case 1; in Integer => q; end
            o ||= 1
          end
          j = x
          [1].map { [e, i, r, q, o, j] } << binding.local_variables
        end
        p n(3)
        "##,
    );
}
