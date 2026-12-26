use crate::tests::*;

#[test]
fn proc_to_s() {
    run_tests(&[
        // The address differs per run, so check the stable invariants
        // (CRuby: `#<Proc:0xADDR FILE:LINE [(lambda)]>`, BINARY encoding;
        // `inspect` == `to_s`; `:sym.to_proc` shows `(&:sym)`).
        r#"proc { }.to_s.encoding.to_s"#,
        r##"[proc { }.to_s.start_with?("#<Proc:0x"),
               (-> () {}).to_s.include?(" (lambda)"),
               :foo.to_proc.to_s.include?("(&:foo)"),
               proc { }.inspect.start_with?("#<Proc:0x")]"##,
        // A subclass goes by its own name.
        r##"class ProcToS < Proc; end
            class CProcトゥエス < Proc; end
            [ProcToS, CProcトゥエス, Class.new(Proc)].map { |c|
              s = c.new { }.inspect
              [s.encoding.to_s, s[/\A#<(#<Class)?[^:]*/]] }"##,
    ]);
}

#[test]
fn proc_subclass_new() {
    // A Proc subclass without a custom initialize.
    run_test(r#"class PSubA < Proc; end; p = PSubA.new { 5 }; [p.is_a?(PSubA), p.call]"#);
    // A subclass whose #initialize takes positional args (CRuby binds
    // the block before #initialize, so it need not call super).
    run_test(
        r#"class PSubB < Proc; def initialize(a, b); @a = a; @b = b; end; attr_reader :a, :b; end
               o = PSubB.new(:x, 2) { 9 }; [o.class.name, o.a, o.b, o.call]"#,
    );
    // dup / clone run initialize_dup / initialize_clone (and the
    // result is an instance of the subclass).
    run_test(
        r#"class PSubC < Proc
                 def initialize_dup(o); super; @tag = :dup; end
                 def initialize_clone(o, **k); super; @tag = :clone; end
                 attr_reader :tag
               end
               o = PSubC.new { 1 }; [o.dup.class.name, o.dup.tag, o.clone.tag]"#,
    );
}

#[test]
fn proc_equal() {
    // same object, and a dup/clone of it, are equal.
    run_test(r#"def m; proc{|x| x}; end; p = m; [p == p, p == p.dup, p == p.clone]"#);
    run_test(r#"l = ->(x){ x }; [l == l, l == l.dup, l == l.clone]"#);
    // distinct procs/lambdas — even with the same body and frame — differ;
    // a proc never equals a lambda; a proc never equals a non-Proc.
    run_test(
        r#"a = proc{ :foo }; b = proc{ :foo }
               [a == b, (->(){:x}) == (->(){:x}), proc{:y} == ->(){:y}, a == [], a == nil]"#,
    );
    // two invocations capture different frames -> unequal.
    run_test(r#"def g; proc{ 1 }; end; g == g"#);
    // eql? mirrors ==; a dup hashes equal.
    run_test(r#"def m; proc{|x| x}; end; p = m; [p.dup.eql?(p), p.dup.hash == p.hash]"#);
    run_test(r#"proc{ 1 + 1 }.hash.is_a?(Integer)"#);
}

#[test]
fn proc_new() {
    run_test_no_result_check("Proc.new {}");
    run_test_error("Proc.new");
    run_tests(&[
        "
            a = 100
            p = Proc.new {|x, y|
                a += x / y
            }
            p.call(42, 7)
        ",
        "
        a = 100
        p = nil
        1.times {
          p = Proc.new {
            3.times {
              a+=1
            }
          }
        }
        p.call
        a
        ",
    ]);
}

#[test]
fn proc1() {
    run_test_with_prelude(
        r#"
        [p.call(3,4), p.yield(3,4), p[3,4], p.===(3,4)]
        "#,
        r#"
        p = Proc.new {|x,y| x * y} 
        "#,
    );
}

#[test]
fn proc2() {
    run_test(
        "
            a = 100
            p = nil
            q = nil
            3.times {
              p = Proc.new {
                3.times {
                  a+=1
                }
              }
              q = Proc.new {
                5.times {
                  a+=10
                }
              }
            }
            p.call
            q.call
            a
        ",
    );
}

#[test]
fn proc_param() {
    run_test(
        "
            a = []
            p = Proc.new {|x|
                a << x
            }
            5.times(&p)
            a
        ",
    );
}

#[test]
fn block_param() {
    run_test_with_prelude(
        r#"
            $ans = []
            [1, 2, 3].each(&Foo.new)
        "#,
        r#"
            class Foo
              def to_proc
                Proc.new {|v| $ans << v * v}
              end
            end
        "#,
    );
    run_test_error(
        r#"
        class Foo
            def to_proc
                :xxx
            end
        end

        [1,2,3].each(&Foo.new)
        "#,
    );
    run_test_error(
        r#"
        class Foo
        end

        [1,2,3].each(&Foo.new)
        "#,
    );
}

#[test]
fn duplicate_underscore_param() {
    // `_` can appear multiple times in block parameters (Ruby spec).
    // The name `_` resolves to the first occurrence.
    // Destructured block parameters with duplicate `_`.
    // `_` used alone multiple times.
    run_tests(&[
        r#"
        [[1,2,3,4]].map { |x, _, y, _| [x, _, y] }
        "#,
        r#"
        [[1,2,3,4]].sort_by { |(_, b, _, d)| d }
        "#,
        r#"
        res = []
        {a: 1, b: 2}.each { |_, _| res << _ }
        res
        "#,
    ]);
}

#[test]
fn proc() {
    run_test_with_prelude(
        r#"
        a = :a
        $b = proc { a = 1 }
        a = nil
        foo
        a.inspect
"#,
        r#"
        def foo
          $b.call
        end
        "#,
    )
}

#[test]
fn proc_binding() {
    run_tests(&[
        r#"
        x = 42
        p = Proc.new { x }
        b = p.binding
        b.is_a?(Binding)
        "#,
        r#"
        x = 42
        p = Proc.new { x }
        b = p.binding
        b.local_variables.include?(:x)
        "#,
        r#"
        x = 10
        p = proc { x + 1 }
        eval("x", p.binding)
        "#,
    ]);
}

#[test]
fn proc_2() {
    run_test_once(
        r#"
        a = 5
        p = proc {
          a = 10
        }
        a = 1
        p.call
        a
        "#,
    );

    run_test_once(
        r#"
        p = proc {
          a = 10
        }
        a = 1
        p.call
        a
        "#,
    );
}

#[test]
fn proc_source_location() {
    // source_location returns [String, Integer]
    // source_location line matches the proc creation line
    // lambda source_location line matches creation line
    // two procs on consecutive lines have consecutive line numbers
    // Proc#binding.source_location returns the same line as the proc
    run_tests(&[
        r#"
        p = proc {}
        sl = p.source_location
        [sl.is_a?(Array), sl.size == 2, sl[0].is_a?(String), sl[1].is_a?(Integer)]
        "#,
        r#"
        line = __LINE__; p = proc {}
        p.source_location[1] == line
        "#,
        r#"
        line = __LINE__; l = lambda {}
        l.source_location[1] == line
        "#,
        r#"
        p1 = proc {}
        p2 = proc {}
        p2.source_location[1] == p1.source_location[1] + 1
        "#,
        r#"
        p = proc {}
        b = p.binding
        p.source_location[1] == b.source_location[1]
        "#,
    ]);
}

#[test]
fn proc_yield_detached_context() {
    // yield in a Proc whose enclosing method has already returned
    // still reaches that method's block: the handler is
    // materialized into a Proc when the frame escapes to the heap
    // (`materialize_escaped_block_handlers`), matching CRuby.
    run_test_once(
        r#"
        def make_proc
          Proc.new { yield }
        end
        def get_proc_with_block
          make_proc { 99 }
        end
        get_proc_with_block.call
        "#,
    );
    // yield in Proc whose enclosing method was called without a block
    run_test_error(
        r#"
        def make_proc
          Proc.new { yield }
        end
        make_proc.call
        "#,
    );
}

#[test]
fn proc_yield_same_context() {
    // yield in Proc called within the same method context should work
    run_test(
        r#"
        def call_with_block
          p = Proc.new { yield }
          p.call
        end
        call_with_block { 42 }
        "#,
    );
}

// --- regression tests for PR #328 ---
//
// proc_call_block_constant_lookup:
// `->(&b) { b.call }.call { <const> }` used to panic with
// `unreachable!` in `FuncInfo::as_iseq()` because the proxy
// BlockHandler's depth was under-counted by 1 on Proc#call
// passthrough, leaving the block's outer lfp pointing at
// Proc#call (a Builtin). Now the constant lookup resolves
// normally.
//
// proc_call_block_raise_class_lookup:
// Block passed through `&blk` must preserve the outer lexical
// scope of where the block was defined, even when invoked via
// `Proc#call`. A `raise` inside the block looks up the
// exception class through that scope.
#[test]
fn proc_lambda_query_arity_parameters_curry_blocklookup() {
    run_tests(&[
        "Proc.new {}.lambda?",
        "lambda {}.lambda?",
        "->(x) { x }.lambda?",
        "Proc.new {}.arity",
        "Proc.new {|x| x}.arity",
        "Proc.new {|x, y| x}.arity",
        "lambda {}.arity",
        "lambda {|x| x}.arity",
        "->(x, y) { x }.arity",
        // lambda: required params are :req
        "->(x, y) {}.parameters",
        // lambda: optional params are :opt
        "->(x, y=1) {}.parameters",
        // lambda: rest params
        "->(x, *rest) {}.parameters",
        // lambda: block param
        "->(x, &blk) {}.parameters",
        // lambda: mixed
        "->(x, y=1, *rest, &blk) {}.parameters",
        // proc: all positional params are :opt
        "Proc.new {|x, y| }.parameters",
        // proc: rest
        "Proc.new {|x, *rest| }.parameters",
        // no params
        "lambda {}.parameters",
        "Proc.new {}.parameters",
        r#"
            p = proc {|*args| args}
            p.ruby2_keywords.equal?(p)
            "#,
        "proc {|a,b,c| a+b+c}.curry[1][2][3]",
        "proc {|a,b,c| a+b+c}.curry[1,2][3]",
        "proc {|a,b,c| a+b+c}.curry[1,2,3]",
        "->(a,b) { a + b }.curry[1][2]",
        "proc {|a,b,c| [a,b,c]}.curry(3)[1][2][3]",
        // curry metadata: lambda-ness is inherited, parameters are
        // anonymous rest, source_location is nil, arity is -1.
        "->(a,b,c){}.curry.lambda?",
        "proc {|a,b,c|}.curry.lambda?",
        "->(a,b,c){}.curry(3).lambda?",
        "->(a,b,c){}.curry.call(1).lambda?",
        "proc {|a,b,c|}.curry.call(1).lambda?",
        "->(a,b,c){}.curry.parameters",
        "->(a,b,c){}.curry.source_location",
        "->(a,b,c){}.curry.arity",
        r#"(->(a,b,c){}.curry.binding rescue $!.class)"#,
        // curry(arity) on a lambda validates the requested arity.
        r#"(->(a,b,c){}.curry(2) rescue $!.class)"#,
        r#"(->(a,b,c){}.curry(4) rescue $!.class)"#,
        // proc curry tolerates extra args; lambda curry rejects them.
        "proc {|a,b,c| (a||0)+(b||0)+(c||0)}.curry[1,2,3,4]",
        r#"(->(a,b,c){ a+b+c }.curry[1,2,3,4] rescue $!.class)"#,
        // `&-> {}` keeps the lambda-ness; `&proc {}` / a literal block
        // stays a non-lambda.
        "proc(&->{}).lambda?",
        "proc(&proc{}).lambda?",
        "Proc.new(&->(x){x}).lambda?",
        "def amp(&b); b; end; amp(&->{}).lambda?",
        "def amp2(&b); b; end; amp2 {}.lambda?",
        // implicit `it` reports an anonymous parameter; explicit keeps it.
        "eval('proc { it }').parameters",
        "eval('lambda { it }').parameters",
        "proc {|it| }.parameters",
        r#"->(&b) { b.call }.call { Integer }.equal?(Integer)"#,
        r#"
              step = ->(a, b, &blk) { a.step(b, &blk) }
              seen = []
              step.call(1, 3) { |i| seen << [i, Integer.name] }
              seen
            "#,
        r#"
              step = ->(a, b, &blk) { a.step(b, &blk) }
              begin
                step.call(1, 2) { raise ArgumentError, "hi" }
                :not_raised
              rescue ArgumentError => e
                e.message
              end
            "#,
    ]);
}

/// `return` semantics: a (non-lambda) Proc's `return` is a non-local
/// return to the method that created it (if still on the stack — else
/// LocalJumpError); a lambda's `return` exits the lambda itself.
#[test]
fn proc_return_semantics() {
    run_tests(&[
        // proc created & called in the same method: non-local return.
        "def m; proc { return 7 }.call; 99; end; m",
        // return from a block via `each`: non-local.
        "def m; [1].each { return 5 }; 99; end; m",
        // lambda return is local; the method continues.
        "def m; lambda { return 8 }.call; 99; end; m",
        "def m; ->(){ return 8 }.call; 99; end; m",
        // a `lambda { }` brace block promoted by Kernel#lambda still
        // returns locally.
        "f = lambda { return 8 }; [f.call, 99]",
        "g = ->(x){ return x*2; 999 }; g.call(5)",
        // detached proc whose creation site already returned.
        "def make; proc { return 3 }; end; (make.call rescue $!.class)",
        // long return flowing through an intervening Proc#call.
        "def inner; b = proc { return :good }; pr = ->x{ x.call }; pr.call(b); :bad; end; inner",
        // break in a lambda exits the lambda with the value.
        "->(){ break 11 }.call",
        "lambda { break 12 }.call",
    ]);
}

/// `&:sym` passed as a block should materialize a Proc only
/// on demand; capturing it back as `&blk` must work (used to
/// fail with `not yet implemented: block handler …`).
#[test]
fn proc_amp_symbol_reified_via_blk() {
    run_test(
        r#"
              def take_block(&blk); blk; end
              bl = take_block(&:to_s)
              [bl.class, bl.call(42)]
            "#,
    );
    run_test(
        r#"
              def apply(x, &b); b.call(x); end
              [apply(5, &:to_s), apply([1,2], &:length)]
            "#,
    );
}

/// `&obj` where `obj` is not a Proc is coerced via `#to_proc`; a
/// missing `#to_proc` or a non-Proc result raises TypeError (matching
/// CRuby), rather than the old "not yet implemented" RuntimeError.
#[test]
fn block_arg_to_proc_type_errors() {
    run_tests(&[
        // No `#to_proc`: "no implicit conversion of Object into Proc".
        r#"o = Object.new; def mk(&b); b; end
               begin; mk(&o); rescue TypeError => e; e.message; end"#,
        // `#to_proc` returning a non-Proc raises TypeError (the exact
        // message wording varies by CRuby version, so check the class).
        r#"class R; def to_proc; 42; end; end; def mk(&b); b; end
               begin; mk(&R.new); rescue => e; e.class; end"#,
        // A well-behaved `#to_proc` (Symbol / Method) still works.
        r#"def mk(&b); b; end; mk(&:to_s).call(42)"#,
    ]);
}

/// `&:sym` forwarded as `&b` through a middle Proc and
/// re-dispatched must behave the same as a direct `&:sym`
/// block arg.
#[test]
fn proc_amp_symbol_forwarded() {
    run_test(
        r#"
              def forward(&b); [1,2,3].map(&b); end
              forward(&:to_s)
            "#,
    );
}

#[test]
fn proc_call_forwards_trailing_kwargs() {
    // Trailing keyword args passed to Proc#call/[]/=== are
    // forwarded to the block; the block's own signature decides
    // whether they bind to kw params or fold into a *rest Hash.
    run_tests(&[
        r#"->(fmt, *args){ args }.call("x", foo: 123)"#,
        r#"->(*a){ a }.call(1, x: 2)"#,
        r#"proc {|*a| a }.call(1, y: 3)"#,
        r#"lambda {|*a| a }.call(2, z: 4)"#,
        r#"->(a, k:){ [a, k] }.call(1, k: 2)"#,
        r#"->(a, **kw){ [a, kw] }.call(1, x: 9)"#,
        r#"->(*a){ a }.(7, q: 8)"#,
        r#"(->(x){ x } === 4)"#,
        r#"->(*a){ a }.call(**{})"#,
        r#"->(a=0, *r){ [a, r] }.call(k: 1)"#,
    ]);
    run_test(r#"def fwd(&b); b.call(1, m: 2); end; fwd { |*a| a }"#);
}

#[test]
fn proc_parameters_lambda_kw() {
    run_tests(&[
        // lambda: true ⇒ required positionals tagged :req.
        r#"proc {|x| }.parameters(lambda: true)"#,
        r#"proc {|y, *x| }.parameters(lambda: true)"#,
        // lambda: false ⇒ a real lambda's required params become :opt.
        r#"->(x) { }.parameters(lambda: false)"#,
        // Truthy non-bool ⇒ :req.
        r#"proc {|x| }.parameters(lambda: 123).first.first"#,
        // No keyword ⇒ proc's own lambda-ness (block ⇒ :opt).
        r#"proc {|x| }.parameters"#,
        r#"->(x) { }.parameters"#,
        // nil keyword ⇒ ignored, use the proc's own lambda-ness.
        r#"proc {|x| }.parameters(lambda: nil).first.first"#,
        r#"->(x) { }.parameters(lambda: nil).first.first"#,
    ]);
}

#[test]
fn sprintf_named_unnamed_mix_is_error() {
    run_test_error(r#""%d %<foo>d" % [1, {foo: 2}]"#);
    run_test_error(r#""%d %{foo}" % [1, {foo: 2}]"#);
    run_test_error(r#""%{a} %d" % {a: 1}"#);
    run_tests(&[
        r#""%<a>s %<b>s" % {a: 1, b: 2}"#,
        r#""%{a} %{b}" % {a: 1, b: 2}"#,
        r#""%s %s" % [1, 2]"#,
        r#""%<a>d" % {a: 5}"#,
    ]);
}
