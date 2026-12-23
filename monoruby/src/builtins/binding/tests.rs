use crate::tests::*;

#[test]
fn binding_dup_clone() {
    // Cloning a Binding RValue previously hit
    // `unreachable!("BINDING")` and aborted (ERB dups `binding`).
    run_test(
        r#"
            x = 41
            b = binding
            b2 = b.dup
            b3 = b.clone
            [b2.class.name, b2.eval("x"), b3.eval("x + 1"),
             b2.local_variable_get(:x)]
            "#,
    );
    run_test(
        r#"
            def m
              y = 7
              binding
            end
            b = m.dup
            [b.eval("y"), b.class == Binding]
            "#,
    );
}

#[test]
fn binding_dup_shares_storage_but_not_new_names() {
    // core/binding/dup_spec.rb "retains original binding variables but
    // the list is distinct": an eval-introduced local lives in the
    // frame it was born in and is reached through the outer chain, so
    // a dup'd Binding writes the SAME storage — while a name
    // introduced through one Binding does not become visible through
    // the other. Copying the locals into a fresh frame per eval (the
    // pre-#1067 scheme) got the second half right and the first half
    // wrong.
    run_test(
        r#"
            def m
              binding
            end
            bind1 = m
            eval "a = 1", bind1
            bind2 = bind1.dup
            eval("a = 2", bind2)
            leak = begin
              eval("b = 3", bind2)
              eval("b", bind1)
            rescue NameError
              :not_leaked
            end
            [eval("a", bind1), eval("a", bind2), eval("b", bind2), leak,
             bind1.local_variables.sort, bind2.local_variables.sort]
            "#,
    );
    // The same sharing through local_variable_set on an
    // eval-introduced (not method-frame) local.
    run_test(
        r#"
            def m
              binding
            end
            b1 = m
            b1.local_variable_set(:z, 10)
            b2 = b1.dup
            b2.local_variable_set(:z, 20)
            [b1.local_variable_get(:z), b2.local_variable_get(:z)]
            "#,
    );
    // Chained evals: later evals see earlier evals' locals through
    // the chain, and assignment updates in place. The binding comes
    // from a method, not toplevel — the harness wraps the snippet in
    // its own toplevel locals, which a toplevel binding would report.
    run_test(
        r#"
            def m
              binding
            end
            b = m
            eval("x = 1", b)
            eval("y = x + 1", b)
            eval("x = y * 2", b)
            [eval("[x, y]", b), b.local_variables.sort]
            "#,
    );
}

#[test]
fn binding_new() {
    run_test(
        r#"
        a = 1
        b = 2
        def f(x, &block)
          z = nil
          1.times do |x|
            a = 100
            b = 100
            z = binding
          end
          z
        end
        f(42){}.local_variables.sort
        "#,
    );
}

#[test]
fn binding_new2() {
    run_test(
        r#"
        a = 1
        b = 2
        def f(x, &block)
          z = nil
          1.times do
            z = 10
            1.times do
              a = 100
              b = 100
              z = binding
            end
            return z
          end
        end
        f(42){}.local_variables.sort
        "#,
    );
}

#[test]
fn binding_eval() {
    run_test(
        r#"
        def get_binding(str)
            binding
        end
        str = "hello"
        p = []
        p << eval("str + ' Fred'")                      #=> "hello Fred"
        p << eval("str + ' Fred'", get_binding("bye"))  #=> "bye Fred"
        p
        "#,
    );
}

#[test]
fn binding_eval2() {
    run_test_with_prelude(
        r#"
        $b = binding
        a = nil
        foo
        a.inspect
        "#,
        r#"
        def foo 
          eval("a = 1", $b)
        end
        "#,
    )
}

#[test]
fn binding_eval3() {
    run_test_with_prelude(
        r#"
        eval("$b = binding")
        a = nil
        foo
        a.inspect
        "#,
        r#"
        def foo
          eval("a = 1", $b)
        end
        "#,
    )
}

/// Code evaluated against a Binding runs under the cref of the frame
/// the Binding was made in, not the caller's (#2429, #2436): a `def` there
/// lands where the same `def` written at that point would.
#[test]
fn binding_eval_defines_in_the_bindings_cref() {
    // `instance_eval { binding }`: singleton methods of the receiver
    // (what Rack::Builder evaluates config.ru with).
    run_test_once(
        r#"
            o = Object.new
            b = o.instance_eval { binding }
            eval("def quux = 5", b)
            b.eval("def quux2 = 6")
            [o.singleton_methods.sort, Object.private_method_defined?(:quux), o.quux + o.quux2]
            "#,
    );
    // A class body's and a `class_eval` block's: that class.
    run_test_once(
        r#"
            class C; B = binding; end
            class E; end
            bb = E.class_eval { binding }
            eval("def cm = 1; K1 = 1", C::B)
            eval("def em = 1", bb)
            [C.instance_methods(false), C.const_defined?(:K1, false), E.instance_methods(false)]
            "#,
    );
    // TOPLEVEL_BINDING: a private method of Object, wherever it is
    // evaluated; a method body's: the method's cref.
    run_test_once(
        r#"
            def meth = binding
            class D
              eval("def topm = 1", TOPLEVEL_BINDING)
              eval("def fm = 1", meth)
            end
            [D.instance_methods(false), Object.private_method_defined?(:topm),
             Object.method_defined?(:topm), Object.method_defined?(:fm)]
            "#,
    );
    // A constant goes to the lexical scope, which `instance_eval`
    // does not change.
    run_test_once(
        r#"
            o = Object.new
            b = o.instance_eval { binding }
            eval("K2 = 2", b)
            [Object.const_defined?(:K2), o.singleton_class.const_defined?(:K2, false)]
            "#,
    );
    // `Proc#binding`: the cref the block was made under (#2436).
    run_test_once(
        r#"
            class E; end
            pr = E.class_eval { proc {} }
            eval("def prm = 1", pr.binding)
            class G; P = proc {}; end
            eval("def gm = 1", G::P.binding)
            o = Object.new
            q = o.instance_eval { proc {} }
            q.binding.eval("def om = 1")
            def m(&b) = b
            class G2; P = m { }; L = -> {}; end
            eval("def g2m = 1", G2::P.binding)
            eval("def g2l = 1", G2::L.binding)
            $tp = proc {}
            class D; eval("def dm = 1", $tp.binding); end
            class J; private; P = proc {}; end
            eval("def jm = 1", J::P.binding)
            [E.instance_methods(false), G.instance_methods(false), o.singleton_methods,
             G2.instance_methods(false).sort, D.instance_methods(false),
             Object.private_method_defined?(:dm), J.private_instance_methods(false)]
            "#,
    );
    // Made and evaluated over and over (the JIT compiles the loop).
    run_test(
        r#"
            o = Object.new
            b = o.instance_eval { binding }
            eval("def m1 = 7", b)
            o.m1 + (o.instance_eval { binding }).eval("self.m1")
            "#,
    );
}

#[test]
fn binding_eval4() {
    run_test_with_prelude(
        r#"
        res = []
        100.times do
          x = 1
          1.times do |b|
            $b = binding
          end
          x = 100
          bar
          res << x
        end
        res
        "#,
        r#"
        def bar
          eval("x += 1", $b)
        end
            "#,
    );
}

#[test]
fn binding_source_location() {
    // source_location returns [String, Integer]
    run_test(
        r#"
        b = binding
        sl = b.source_location
        [sl.is_a?(Array), sl.size == 2, sl[0].is_a?(String), sl[1].is_a?(Integer)]
        "#,
    );
    // source_location line matches the binding call line
    run_test(
        r#"
        line = __LINE__; b = binding
        b.source_location[1] == line
        "#,
    );
    // binding inside a block returns the block's line
    run_test(
        r#"
        b = nil
        line = nil
        1.times do
          line = __LINE__; b = binding
        end
        b.source_location[1] == line
        "#,
    );
}

#[test]
fn binding_eval_method_basic() {
    // `Binding#eval(expr)` returns the expression's value, like
    // `Kernel#eval(expr, self)` but with the binding-typecheck
    // already satisfied.
    run_test(
        r#"
            b = binding
            b.eval("1 + 1")
            "#,
    );
}

#[test]
fn binding_eval_method_captures_locals() {
    // Locals captured at the binding-creation site are visible.
    run_test(
        r#"
            def get_binding
              x = 100
              binding
            end
            get_binding.eval("x + 1")
            "#,
    );
}

#[test]
fn binding_eval_method_mutates_outer_local() {
    // Assignments inside the eval write through to the outer
    // local that the binding captured.
    run_test(
        r#"
            x = 1
            binding.eval("x = 42")
            x
            "#,
    );
}

#[test]
fn binding_eval_method_introduces_new_local() {
    // A `=` in the eval that targets a name not present in the
    // captured locals introduces it for subsequent evals on the
    // same binding (eval-only scope, doesn't leak to the
    // surrounding method).
    run_test(
        r#"
            b = binding
            b.eval("y = 7")
            b.eval("y * 2")
            "#,
    );
}

#[test]
fn binding_eval_method_uses_explicit_filename_and_lineno() {
    // The optional `fname` / `lineno` args drive the backtrace
    // location so external tooling can attribute the error to
    // the source string's origin. We compare only the
    // `file:line:` prefix because monoruby and CRuby format the
    // trailing label differently (`/main` vs `<main>`) — a
    // pre-existing labelling quirk unrelated to Binding#eval.
    run_test(
        r#"
            b = binding
            begin
              b.eval("missing_method", "myfile.rb", 42)
            rescue NameError => e
              e.backtrace.first[/\Amyfile\.rb:42:/]
            end
            "#,
    );
}

#[test]
fn binding_eval_method_arity_error() {
    // Calling without args matches CRuby's arity range message.
    run_test_error(
        r#"
            binding.eval
            "#,
    );
}

#[test]
fn binding_local_variable_defined() {
    run_test(
        r#"
            x = 1
            b = binding
            [
              b.local_variable_defined?(:x),
              b.local_variable_defined?(:y),
              b.local_variable_defined?("x"),
              b.local_variable_defined?("y"),
            ]
            "#,
    );
}

#[test]
fn binding_local_variable_defined_invalid_name() {
    // Names that can't be locals (`:$0`, `:@x`, `:Foo`, …) raise
    // NameError, matching CRuby's `Binding#local_variable_defined?`.
    run_test_error(
        r#"
            binding.local_variable_defined?(:$0)
            "#,
    );
    run_test_error(
        r#"
            binding.local_variable_defined?(:@x)
            "#,
    );
    run_test_error(
        r#"
            binding.local_variable_defined?(:Foo)
            "#,
    );
}

#[test]
fn binding_local_variable_defined_after_eval() {
    run_test(
        r#"
            b = binding
            b.eval("z = 1")
            b.local_variable_defined?(:z)
            "#,
    );
}

#[test]
fn binding_local_variable_get() {
    run_test(
        r#"
            x = 42
            binding.local_variable_get(:x)
            "#,
    );
    run_test(
        r#"
            x = 42
            binding.local_variable_get("x")
            "#,
    );
}

#[test]
fn binding_local_variable_get_missing() {
    // Asking for an unbound name raises NameError.
    run_test_error(
        r#"
            binding.local_variable_get(:no_such)
            "#,
    );
    // Reserved-prefix names are rejected as not-a-local.
    run_test_error(
        r#"
            binding.local_variable_get(:$0)
            "#,
    );
}

#[test]
fn binding_local_variable_set_existing() {
    // Writes through to the outer local the binding captured.
    run_test(
        r#"
            x = 1
            binding.local_variable_set(:x, 42)
            x
            "#,
    );
}

#[test]
fn binding_local_variable_set_introduces_new_local() {
    // Setting a name not already bound creates it in the binding's
    // eval scope (does not leak to the surrounding method).
    run_test(
        r#"
            b = binding
            b.local_variable_set(:foo, 7)
            [b.local_variable_get(:foo), b.eval("foo"), b.local_variables.include?(:foo)]
            "#,
    );
}

#[test]
fn binding_local_variable_set_string_name() {
    run_test(
        r#"
            b = binding
            b.local_variable_set("bar", 99)
            b.local_variable_get(:bar)
            "#,
    );
}

#[test]
fn binding_local_variable_set_invalid_name() {
    // `:$0` is not a local-variable name → NameError on set.
    run_test_error(
        r#"
            binding.local_variable_set(:$0, "x")
            "#,
    );
}

#[test]
fn binding_it_and_numbered_params_are_not_locals() {
    // The implicit `it` parameter is not a reportable/settable local:
    // `defined?` is false, `get` raises, and `set` leaves it untouched.
    run_test(r#"-> { a = it; binding.local_variable_defined?(:it) }.call("x")"#);
    run_test(r#"-> { a = it; binding.local_variable_set(:it, :b); [a, it] }.call(:a)"#);
    run_test(
        r#"-> { it; (binding.local_variable_get(:it) rescue [$!.class.name, $!.message.start_with?("local variable 'it' is not defined")]) }.call("x")"#,
    );
    // A real `it = ...` local is an ordinary variable.
    run_test(
        r#"it = 5; binding.local_variable_set(:it, 9); [binding.local_variable_get(:it), binding.local_variable_defined?(:it), it]"#,
    );
    // `_1`..`_9` are reserved numbered parameters — all three operations
    // raise, regardless of whether numbered parameters are used.
    run_test(r#"-> { _1; (binding.local_variable_get(:_1) rescue $!.message) }.call("x")"#);
    run_test(r#"-> { _1; (binding.local_variable_set(:_1, 1) rescue $!.message) }.call("x")"#);
    run_test(r#"-> { _1; (binding.local_variable_defined?(:_1) rescue $!.message) }.call("x")"#);
    run_test(r#"(binding.local_variable_defined?(:_9) rescue $!.message)"#);
    // `_0` and `_10` are ordinary (not numbered) names.
    run_test(r#"binding.local_variable_defined?(:_0)"#);
    run_test(r#"binding.local_variable_defined?(:_10)"#);
}

#[test]
fn binding_implicit_parameters() {
    // The implicit parameters belong to the scope the binding was
    // captured in — not a parent's, not a nested block's — and they
    // exist for the whole scope, however late the reference that
    // created them appears.
    run_test_once(
        r##"
            [
              binding.implicit_parameters,
              proc { it; binding.implicit_parameters }.call(:a),
              proc { _3; binding.implicit_parameters }.call(:a, :b, :c, :d),
              proc { r = binding.implicit_parameters; a = it; r }.call(:a),
              proc { foo = it; proc { binding.implicit_parameters }.call }.call(:a),
              proc { foo = -> { _1 }; binding.implicit_parameters }.call,
              proc { |x| binding.implicit_parameters }.call(:a),
            ]
            "##,
    );
}

#[test]
fn binding_implicit_parameter_defined() {
    run_test_once(
        r##"
            def try; yield; rescue => e; [e.class.to_s, e.message]; end
            [
              binding.implicit_parameter_defined?(:it),
              binding.implicit_parameter_defined?(:_1),
              proc { it; binding.implicit_parameter_defined?(:it) }.call(:a),
              proc { _3;
                [binding.implicit_parameter_defined?(:_1),
                 binding.implicit_parameter_defined?(:_3),
                 binding.implicit_parameter_defined?(:_4)]
              }.call(:a, :b, :c, :d),
              # a String or anything with #to_str names one too
              proc { _1; binding.implicit_parameter_defined?("_1") }.call(:a),
              # a parent's / a nested block's parameters are not this scope's
              proc { foo = _1; -> { binding.implicit_parameter_defined?(:_1) }.call }.call(:a),
              proc { foo = -> { it }; binding.implicit_parameter_defined?(:it) }.call,
              try { binding.implicit_parameter_defined?(:a) },
              try { binding.implicit_parameter_defined?(1) },
            ]
            "##,
    );
}

#[test]
fn binding_implicit_parameter_get() {
    run_test_once(
        r##"
            def try; yield; rescue => e; [e.class.to_s, e.message.split(" for ")[0]]; end
            [
              proc { _1; binding.implicit_parameter_get(:_1) }.call(:a),
              proc { r = binding.implicit_parameter_get(:_1); _1; r }.call(:a),
              proc { _3;
                [binding.implicit_parameter_get(:_1),
                 binding.implicit_parameter_get(:_2),
                 binding.implicit_parameter_get(:_3)]
              }.call(:a, :b, :c, :d),
              proc { it; binding.implicit_parameter_get("it") }.call(:a),
              try { proc { binding.implicit_parameter_get(:_1) }.call },
              # defined only in a parent scope: still not defined here
              try { proc { foo = _1; proc { binding.implicit_parameter_get(:_1) }.call }.call(:a) },
              try { binding.implicit_parameter_get(:a) },
              try { binding.implicit_parameter_get(1) },
            ]
            "##,
    );
}

#[test]
fn binding_name_argument_type_error() {
    // A non-Symbol / non-String name names the offending object.
    run_test_once(
        r##"
            def try; yield; rescue => e; [e.class.to_s, e.message]; end
            [
              try { binding.local_variable_defined?(1) },
              try { binding.local_variable_get(1) },
              try { binding.local_variable_set(1, 2) },
            ]
            "##,
    );
}

#[test]
fn binding_through_send_anchors_to_the_ruby_caller() {
    // `send(:binding)` reaches `Kernel#binding` through a builtin
    // frame. The Binding must still capture the Ruby method that
    // asked, not the builtin in between — otherwise it carries no
    // iseq and every method on it fails.
    run_test_once(
        r#"
            class BSend
              def direct; binding; end
              def via_send; send(:binding); end
              def with_local; a = 1; send(:binding); end
            end
            o = BSend.new
            b = o.via_send
            [b.eval("__method__").to_s,
             b.eval("self").class.to_s,
             b.receiver.class.to_s,
             b.local_variables,
             o.with_local.local_variables,
             o.with_local.local_variable_get(:a)]
            "#,
    );
}

#[test]
fn binding_reads_a_block_parameter_after_the_method_returned() {
    // #2889: `def m(&b) = binding` never touches `b`, so its slot is
    // empty and the block a proxy relative to `m`'s frame on the stack;
    // read through the Binding once `m` had returned, that was a
    // "[BUG] block handler owner frame is not on the current frame
    // chain". The Binding now makes the Proc when it captures the frame.
    run_test(
        r#"
            def plain(&b) = binding
            def fw(n, &b) = send(n, &b)
            def inner(&x) = binding
            def passes_on(&b) = inner(&b)
            def in_block(&b) = [1].map { binding }.first
            def counter
              a = 10
              bd = plain { a += 1 }
              bd.local_variable_get(:b).call
              bd.eval("yield")
              a
            end
            l = lambda { |v| v }
            bd = plain { 2 }
            [
              plain { 2 }.local_variable_get(:b).class,
              plain { 2 }.local_variable_get(:b).call,
              plain { 2 }.local_variable_get(:b).lambda?,
              plain { 2 }.eval("b").call,
              plain { 7 }.eval("yield"),
              plain { 1 }.eval("block_given?"),
              plain.eval("block_given?"),
              plain.local_variable_get(:b),
              plain(&:to_s).local_variable_get(:b).call(3),
              plain(&l).local_variable_get(:b).equal?(l),
              plain(&1.method(:+)).local_variable_get(:b).call(2),
              bd.local_variable_get(:b).equal?(bd.local_variable_get(:b)),
              fw(:binding) { 4 }.local_variable_get(:b).call,
              passes_on { 5 }.local_variable_get(:x).call,
              in_block { 6 }.local_variable_get(:b).call,
              counter,
            ]
            "#,
    );
}

#[test]
fn tracepoint_binding_reads_a_block_parameter_after_the_method_returned() {
    // The same for the Binding a TracePoint hands out (#2889).
    run_test_once(
        r#"
            def traced(&b) = 1
            got = nil
            tp = TracePoint.new(:return) { |t| got = t.binding if t.method_id == :traced }
            tp.enable { traced { 9 } }
            [got.local_variable_get(:b).call, got.eval("yield")]
            "#,
    );
}
