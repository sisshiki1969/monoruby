use crate::tests::*;

#[test]
fn method_inspect_signature_shapes() {
    // A method with bytecode renders its parameters by name; one
    // without is CRuby's C function, whose definition records an
    // argument *count*, so it renders `argc` anonymous required
    // parameters or a lone rest for the variadic `argc == -1`. A
    // `(...)` method is remembered as forwarding rather than shown
    // as the rest/kwrest/block it lowers to (#1494).
    run_test_once(
        r#"
              def fa(x, y = 1, *r, z, k:, k2: 2, **kw, &b); end
              def fb(...); end
              def fc; end
              class Fd; attr_accessor :x; end
              [
                method(:fa).inspect.sub(%r{ [^ ]*:\d+>$}, ">"),
                method(:fb).inspect.sub(%r{ [^ ]*:\d+>$}, ">"),
                method(:fc).inspect.sub(%r{ [^ ]*:\d+>$}, ">"),
                1.method(:to_s).inspect,
                "".method(:sub).inspect,
                Integer.instance_method(:+).inspect,
                Fd.instance_method(:x).inspect.sub(%r{ [^ ]*:\d+>$}, ">"),
                Fd.instance_method(:x=).inspect.sub(%r{ [^ ]*:\d+>$}, ">"),
              ]
            "#,
    );
}

#[test]
fn call1() {
    run_test_with_prelude(
        r##"
        m = Foo.new.method(:foo) # => #<Method: Foo#foo>
        [
            m[1],       # => 1
            m.call(2),  # => 2
            (m === 3),  # => 3
        ]
        "##,
        r##"
        class Foo
            def foo(arg)
                arg
            end
        end
            "##,
    );
}

#[test]
fn call2() {
    run_test_with_prelude(
        r##"
        m = Foo.new.method(:foo)
        m.call(42) do |x|
            x ** 2
        end
            "##,
        r##"
        class Foo
          def foo(arg)
            yield arg
          end
        end
        "##,
    );
}

#[test]
fn call3() {
    run_test_with_prelude(
        r##"
        $res = []
        class C
        	def f
        		100
        	end
        end
        c = C.new
        m = c.method(:f)
        $res <<  m.call
        class C
        	def f
        		42
        	end
        end
        $res << m.call
        $res << c.method(:f).call
        $res
            "##,
        r##"
        "##,
    );
}

#[test]
fn to_proc() {
    run_test_with_prelude(
        r##"
            m = Foo.new.method(:foo) # => #<Method: Foo#foo>
            pr = m.to_proc # => #<Proc:0x007f874d026008 (lambda)>
            pr.call(1, 2) # => "foo"
            "##,
        r##"
            class Foo
              def foo(x, y)
                "foo" + x.to_s + y.to_s
              end
            end
        "##,
    );
}

#[test]
fn bind() {
    run_test_with_prelude(
        r##"
            # UnboundMethod `m' を生成
            m = Foo.instance_method(:foo) # => #<UnboundMethod: Foo#foo>
            # Foo のインスタンスをレシーバとする Method オブジェクトを生成
            m = m.bind(Foo.new)               # => #<Method: Foo#foo>
            # Method オブジェクトを呼び出す
            m.call(1, 2)                     # => "foo12"
            "##,
        r##"
            class Foo
              def foo(x, y)
                "foo" + x.to_s + y.to_s
              end
            end
        "##,
    );
}

#[test]
fn source_location() {
    run_test(
        r##"
        def foo; end
        m = method(:foo)
        loc = m.source_location
        [loc[0].is_a?(String), loc[1].is_a?(Integer)]
        "##,
    );
    run_test(
        r##"
        def bar(x); x * 2; end
        m = method(:bar)
        loc = m.source_location
        [loc[0].is_a?(String), loc[1].is_a?(Integer)]
        "##,
    );
    // built-in methods (Rust-defined) return nil
    run_test(
        r##"
        m = method(:gets)
        m.source_location
        "##,
    );
}

#[test]
fn attr_methods_carry_their_definition_site() {
    // CRuby records the `attr_*` call site on the method it
    // defines, so `#source_location` and `#inspect`'s trailing
    // `file:line` both answer it (#1517). The assertions are
    // relative to a `def` in the same snippet so they say nothing
    // about where the test source lives.
    run_test(
        r##"
            class F
              attr_accessor :x
              attr_reader :y
              attr_writer :z
              def m; end
            end
            rows = [:x, :x=, :y, :z=, :m].map do |n|
              um = F.instance_method(n)
              loc = um.source_location
              [loc[0] == F.instance_method(:m).source_location[0],
               loc[1] - F.instance_method(:m).source_location[1],
               um.inspect.end_with?(" #{loc[0]}:#{loc[1]}>")]
            end
            rows
            "##,
    );
    // The site is the `attr_*` call's own line, wherever it is
    // written — inside a helper method, a `class_eval` block, or a
    // `class_eval` string with its own file and line.
    run_test(
        r##"
            def make(k) = k.class_eval { attr_accessor :viahelper }
            A = Class.new
            make(A)
            B = Class.new
            B.class_eval "attr_accessor :fromstr", "given.rb", 7
            C = Class.new { attr_accessor :inblock }
            [A.instance_method(:viahelper).source_location[0] ==
               method(:make).source_location[0],
             A.instance_method(:viahelper).source_location[1] -
               method(:make).source_location[1],
             B.instance_method(:fromstr).source_location,
             C.instance_method(:inblock).source_location ==
               C.instance_method(:inblock=).source_location]
            "##,
    );
    // Struct and Data members are *not* given one: CRuby answers
    // nil for those, attribute-shaped though they are.
    run_test(
        r##"
            S = Struct.new(:a)
            D = Data.define(:b)
            [S.instance_method(:a).source_location,
             S.instance_method(:a=).source_location,
             D.instance_method(:b).source_location]
            "##,
    );
}

#[test]
fn inspect_location_is_the_source_location() {
    // CRuby's `method_inspect` appends `rb_iseq_path` — the same
    // string `#source_location` returns — so the two can never
    // disagree, and a method with no location shows none (#1517).
    run_test(
        r##"
            class G
              def m; end
              define_method(:dm) { }
            end
            [:m, :dm].map do |n|
              um = G.instance_method(n)
              loc = um.source_location
              um.inspect.end_with?(" #{loc[0]}:#{loc[1]}>")
            end + [Integer.instance_method(:+).source_location,
                   Integer.instance_method(:+).inspect]
            "##,
    );
}

#[test]
fn usource_location() {
    run_test(
        r##"
        class Foo
          def baz; end
        end
        um = Foo.instance_method(:baz)
        loc = um.source_location
        [loc[0].is_a?(String), loc[1].is_a?(Integer)]
        "##,
    );
    // built-in methods return nil
    run_test(
        r##"
        um = Integer.instance_method(:to_s)
        um.source_location
        "##,
    );
}

#[test]
fn library_and_gem_source_location() {
    // A method of the standard library, and of a file under a
    // `.monoruby` directory (monoruby's gem home is
    // `~/.monoruby/gems/<api>`), reports the path it was loaded from,
    // as CRuby's do.
    run_test_once(
        r##"
            require "prettyprint"
            require "tmpdir"
            um = PrettyPrint.instance_method(:text)
            loc = um.source_location
            r = [loc[0].end_with?("/prettyprint.rb"), File.exist?(loc[0]),
                 loc[1].is_a?(Integer), um.inspect.end_with?(" #{loc[0]}:#{loc[1]}>")]
            Dir.mktmpdir do |dir|
              home = File.join(dir, ".monoruby", "gems")
              Dir.mkdir(File.join(dir, ".monoruby"))
              Dir.mkdir(home)
              path = File.join(home, "srcloc_gem.rb")
              File.write(path, "module SrclocGem\n  def self.bar; end\nend\n")
              require path
              r << (SrclocGem.method(:bar).source_location == [path, 2])
            end
            r
            "##,
    );
}

#[test]
fn bind2() {
    run_test_with_prelude(
        r##"
            # UnboundMethod `m' を生成
            m = Foo.instance_method(:foo) # => #<UnboundMethod: Foo#foo>
            # Foo のインスタンスをレシーバとする Method オブジェクトを生成
            m = m.bind(Bar.new)               # => #<Method: Bar(Foo)#foo>
            m.call(1, 2)                     # => "foo12"
            "##,
        r##"
            module Foo
              def foo(x, y)
                "foo" + x.to_s + y.to_s
              end
            end
            class Bar
              include Foo
            end
        "##,
    );
}

#[test]
fn method_inspect_format() {
    // Strip the trailing " file:line" (monoruby uses a short path,
    // CRuby an absolute one) and compare the structural prefix.
    run_test_with_prelude(
        r##"
            [
              MS::MySub.new.method(:bar),
              MS::A.new.method(:baz),
              MS::M.new.method(:zero),
              MS::M.new.method(:one_req),
              MS::M.new.method(:one_req_named),
              MS::M.new.method(:zero_with_block),
              MS::M.new.method(:one_opt),
              MS::M.new.method(:one_opt_named),
              MS::M.new.method(:zero_with_splat),
              MS::M.new.method(:zero_with_double_splat),
              MS::M.new.method(:mixed),
              MS::MySuper.instance_method(:bar),
              MS::A.instance_method(:baz),
              String.method(:include),
            ].map { |m| [m.inspect, m.to_s].map { |s| s.split(' ').first } }
            "##,
        r##"
            module MS
              module MyMod; def bar; :bar; end; end
              class MySuper; include MyMod; end
              class MySub < MySuper; end
              class A; def baz(a, b); end; end
              class M
                def zero; end
                def one_req(a); end
                def one_req_named(a:); end
                def zero_with_block(&blk); end
                def one_opt(a=nil); end
                def one_opt_named(a: nil); end
                def zero_with_splat(*a); end
                def zero_with_double_splat(**a); end
                def mixed(a, b=nil, *c, &blk); end
              end
            end
            "##,
    );
}

#[test]
fn method_inspect_singleton() {
    run_test_with_prelude(
        r##"
            obj = Foo.new
            obj.singleton_class
            a = obj.method(:bar).inspect.split(' ').first
            obj2 = Foo.new
            def obj2.bar; end
            b = obj2.method(:bar).inspect.sub(/0x\h+/, '0xX').split(' ').first
            [a, b]
            "##,
        r##"
            module Mod; def bar; end; end
            class Foo; include Mod; end
            "##,
    );
}

#[test]
fn name() {
    run_test(r##"method(:puts).name"##);
    run_test_with_prelude(
        r##"
            Foo.new.method(:bar).name
            "##,
        r##"
            class Foo
              def bar; end
            end
            "##,
    );
}

#[test]
fn receiver() {
    run_test_with_prelude(
        r##"
            f = Foo.new
            f.method(:bar).receiver == f
            "##,
        r##"
            class Foo
              def bar; end
            end
            "##,
    );
}

#[test]
fn owner() {
    run_test_with_prelude(
        r##"
            Foo.new.method(:bar).owner
            "##,
        r##"
            class Foo
              def bar; end
            end
            "##,
    );
}

#[test]
fn unbind() {
    run_test_with_prelude(
        r##"
            m = Foo.new.method(:bar)
            um = m.unbind
            um.is_a?(UnboundMethod)
            "##,
        r##"
            class Foo
              def bar; end
            end
            "##,
    );
}

#[test]
fn uname() {
    run_test_with_prelude(
        r##"
            Foo.instance_method(:bar).name
            "##,
        r##"
            class Foo
              def bar; end
            end
            "##,
    );
}

#[test]
fn method_parameters() {
    run_test_with_prelude(
        r##"
            Foo.new.method(:bar).parameters
            "##,
        r##"
            class Foo
              def bar(x, y=1, *rest, &blk); end
            end
            "##,
    );
    run_test_with_prelude(
        r##"
            Foo.instance_method(:baz).parameters
            "##,
        r##"
            class Foo
              def baz(a, b); end
            end
            "##,
    );
}

#[test]
fn uowner() {
    run_test_with_prelude(
        r##"
            Foo.instance_method(:bar).owner
            "##,
        r##"
            class Foo
              def bar; end
            end
            "##,
    );
}

#[test]
fn method_eq_alias() {
    // Aliased methods share the same FuncId, so Method#== returns true.
    run_test_with_prelude(
        r##"
            f = Foo.new
            [f.method(:bar) == f.method(:baz),
             f.method(:bar).eql?(f.method(:baz)),
             f.method(:bar) == f.method(:other)]
            "##,
        r##"
            class Foo
              def bar; 1; end
              alias_method :baz, :bar
              def other; 2; end
            end
            "##,
    );
}

#[test]
fn method_eq_different_receiver() {
    // Same method name on two instances → different receiver → not equal.
    run_test_with_prelude(
        r##"
            f1 = Foo.new
            f2 = Foo.new
            [f1.method(:bar) == f1.method(:bar),
             f1.method(:bar) == f2.method(:bar)]
            "##,
        r##"
            class Foo
              def bar; end
            end
            "##,
    );
}

#[test]
fn method_eq_non_method() {
    // Comparing with a non-Method returns false, not an error.
    run_test_with_prelude(
        r##"
            Foo.new.method(:bar) == 42
            "##,
        r##"
            class Foo
              def bar; end
            end
            "##,
    );
}

#[test]
fn umethod_eq_alias() {
    // UnboundMethod#== compares FuncId + owner.
    run_test_with_prelude(
        r##"
            [Foo.instance_method(:bar) == Foo.instance_method(:baz),
             Foo.instance_method(:bar).eql?(Foo.instance_method(:baz)),
             Foo.instance_method(:bar) == Foo.instance_method(:other)]
            "##,
        r##"
            class Foo
              def bar; 1; end
              alias_method :baz, :bar
              def other; 2; end
            end
            "##,
    );
}

#[test]
fn method_hash_consistent_with_eq() {
    // Methods that compare equal must hash equal.
    run_test_with_prelude(
        r##"
            a = Foo.new.method(:bar)
            b = a # same Method object
            [a == b, a.hash == b.hash]
            "##,
        r##"
            class Foo
              def bar; 42; end
            end
            "##,
    );
}

#[test]
fn umethod_hash_consistent_with_eq() {
    run_test_with_prelude(
        r##"
            a = Foo.instance_method(:bar)
            b = Foo.instance_method(:baz)
            c = Foo.instance_method(:other)
            [a == b, a.hash == b.hash, a == c]
            "##,
        r##"
            class Foo
              def bar; 1; end
              alias_method :baz, :bar
              def other; 2; end
            end
            "##,
    );
}

#[test]
fn method_original_name() {
    // `original_name` is currently equivalent to `name` (alias-aware
    // tracking is a follow-up); here we just assert the method is
    // callable and returns the function's stored name as a Symbol.
    run_test(
        r##"
            class Foo
              def bar; 1; end
            end
            m = Foo.new.method(:bar)
            [m.original_name, m.original_name.is_a?(Symbol)]
            "##,
    );
}

#[test]
fn native_method_parameters_and_arity() {
    // A native builtin reports as a C-implemented method does in
    // CRuby: `[[:req]] * n` / `n` for a fixed arity, `[[:rest]]` /
    // `-1` for anything variable — never the native's optional or
    // keyword slots (#1381). The `Symbol#to_proc` body keeps its
    // `(recv, *args)` shape, and a `Method#to_proc` proc reports its
    // method.
    run_tests(&[
        r##"[method(:send), method(:public_send), method(:__send__), method(:instance_exec), proc {}.method(:call), "".method(:sub), "".method(:gsub), "".method(:index), [].method(:push), [].method(:insert), {}.method(:fetch), "".method(:encode), 1.method(:round), $stdout.method(:puts), $stdout.method(:printf), 1.method(:to_s), Struct.method(:new), String.instance_method(:sub), 1.method(:+), [].method(:fill), Integer.instance_method(:times)].map { |m| [m.parameters, m.arity] }"##,
        r##"[:a.to_proc.parameters, :a.to_proc.arity, 1.method(:+).to_proc.parameters, 1.method(:+).to_proc.arity, "".method(:sub).to_proc.parameters, "".method(:sub).to_proc.arity, "".method(:sub).to_proc.lambda?]"##,
        r##"[1.method(:+).curry.arity, 1.method(:+).curry[2], "".method(:end_with?).curry(2)["x"]["ab"]]"##,
    ]);
}

#[test]
fn method_arity_keyword_args() {
    // Keyword arguments participate in Method#arity exactly as
    // CRuby: a required keyword folds into one mandatory argument,
    // a purely-optional keyword set folds into one optional
    // argument (negative form). Compared against system CRuby.
    run_test(
        r##"
            def a; end
            def b(x); end
            def c(x:); end
            def d(x:, y:); end
            def e(x, y:); end
            def f(x, y:, &l); end
            def g(x, y, z:, w: 1, **k, &l); end
            def h(x: 1, y: 2); end
            def i(x: 1, y: 2, **k); end
            def j(x=1, y: 2); end
            def k(x=1, *y, z:, w: 2, **r, &l); end
            def l(p, q=1, *r, s:, t: 2, **u, &v); end
            %i[a b c d e f g h i j k l].map { |n| method(n).arity }
            "##,
    );
}

#[test]
fn method_parameters_keyword_kinds() {
    // Required keywords report :keyreq, optional ones :key, and a
    // named **kwrest carries its name. (Keyword display ordering
    // for source-interleaved req/opt keywords still differs from
    // CRuby and is intentionally not asserted here.)
    run_test(
        r##"
            def m(a, b = 1, c:, d: 2, **rest, &blk); end
            method(:m).parameters
            "##,
    );
    run_test(
        r##"
            def only_req_kw(a:, b:); end
            method(:only_req_kw).parameters
            "##,
    );
    run_test(
        r##"
            def kwrest_named(**opts); end
            method(:kwrest_named).parameters
            "##,
    );
}

#[test]
fn method_parameters_anonymous_and_nokey() {
    // Anonymous *, **, & report :*, :**, :&; `**nil` -> [[:nokey]];
    // `...` -> [[:rest,:*],[:keyrest,:**],[:block,:&]]. Native
    // rest stays [[:rest]] (no synthetic name).
    run_test_with_prelude(
        r##"
            o = Object.new
            def o.ab(&); end
            [
              C.new.method(:un_splat).parameters,
              C.new.method(:un_kwrest).parameters,
              C.new.method(:nokey).parameters,
              C.new.method(:fwd).parameters,
              C.instance_method(:fwd).parameters,
              C.new.method(:under).parameters,
              C.new.method(:named).parameters,
              o.method(:ab).parameters,
              "foo".method(:delete!).parameters,
              "foo".method(:+).parameters,
            ]
            "##,
        r##"
            class C
              def un_splat(*); end
              def un_kwrest(**); end
              def nokey(**nil); end
              def fwd(...); end
              def under(_, _, _ = 1, *_, _:, _: 2, **_, &_); end
              def named(a, *rest, k:, **kw, &blk); end
            end
            "##,
    );
}

#[test]
fn umethod_arity_keyword_args() {
    run_test_with_prelude(
        r##"
            [Foo.instance_method(:a).arity,
             Foo.instance_method(:b).arity,
             Foo.instance_method(:c).arity,
             Foo.instance_method(:d).arity]
            "##,
        r##"
            class Foo
              def a(x:); end
              def b(x: 1); end
              def c(x, y:, **k); end
              def d(x = 1, *y, z:, **r); end
            end
            "##,
    );
}

#[test]
fn respond_to_missing_method() {
    run_test_with_prelude(
        r##"
            obj = Foo.new
            m = obj.method(:dynamic)
            [
              m.call(1, 2),
              m[3],
              (m === 4),
              m.arity,
              m.parameters,
              m.name,
              m.receiver == obj,
              m.owner,
              m.source_location,
              m.call { |x| x * 10 },
            ]
            "##,
        r##"
            class Foo
              def respond_to_missing?(name, include_all)
                name == :dynamic
              end
              def method_missing(name, *args, &blk)
                if blk
                  blk.call(7)
                else
                  [name, args]
                end
              end
            end
            "##,
    );
}

#[test]
fn respond_to_missing_eq() {
    run_test_with_prelude(
        r##"
            a = Foo.new
            b = Foo.new
            [
              a.method(:x) == a.method(:x),
              a.method(:x).eql?(a.method(:x)),
              a.method(:x) == a.method(:y),
              a.method(:x) == b.method(:x),
              a.method(:x) == 5,
            ]
            "##,
        r##"
            class Foo
              def respond_to_missing?(name, ia); true; end
              def method_missing(name, *a); name; end
            end
            "##,
    );
}

#[test]
fn respond_to_missing_false_raises() {
    run_test_error(
        r##"
            class Foo
              def respond_to_missing?(name, ia); false; end
            end
            Foo.new.method(:nope)
            "##,
    );
    run_test_error(
        r##"
            class Bar; end
            Bar.new.method(:nope)
            "##,
    );
}

#[test]
fn respond_to_missing_unbind() {
    run_test_with_prelude(
        r##"
            um = Foo.new.method(:dyn).unbind
            [
              um.is_a?(UnboundMethod),
              um.arity,
              um.name,
              um.parameters,
              um.source_location,
              um == Foo.new.method(:dyn).unbind,
              um == Foo.new.method(:other).unbind,
            ]
            "##,
        r##"
            class Foo
              def respond_to_missing?(name, ia); true; end
              def method_missing(name, *a); name; end
            end
            "##,
    );
}

#[test]
fn respond_to_missing_respond_to() {
    run_test_with_prelude(
        r##"
            obj = Foo.new
            [obj.respond_to?(:dynamic), obj.respond_to?(:other)]
            "##,
        r##"
            class Foo
              def respond_to_missing?(name, ia)
                name == :dynamic
              end
            end
            "##,
    );
}

#[test]
fn method_call_forwards_keywords() {
    // Method#call / #[] / #=== and UnboundMethod#bind_call forward
    // caller keywords AS keywords (not a trailing positional Hash),
    // while a literal Hash stays positional.
    run_test_with_prelude(
        r#"
            f = Foo.new
            [
              f.method(:kw).call(a: 1),
              f.method(:kw)[a: 2, b: 3],
              f.method(:kwrest).call(x: 9),
              f.method(:mix).call(5, k: 3),
              f.method(:plain).call({h: 1}),
              Foo.instance_method(:kwrest).bind_call(f, a: 1),
              f.method(:kwrest).call(**{}),
            ]
            "#,
        r#"
            class Foo
              def kw(a:, b: 2) = [a, b]
              def kwrest(**kw) = kw
              def mix(x, k: 9) = [x, k]
              def plain(h) = h
            end
            "#,
    );
}

#[test]
fn umethod_bind_call_basic() {
    run_test(
        r##"
            class Foo
              def hello(x); "hi #{x}"; end
            end
            m = Foo.instance_method(:hello)
            m.bind_call(Foo.new, "world")
            "##,
    );
    // Forwarding a block.
    run_test(
        r##"
            class Foo
              def with_block; yield 7; end
            end
            Foo.instance_method(:with_block).bind_call(Foo.new) { |n| n * 2 }
            "##,
    );
    // bind_call with no receiver argument is an ArgumentError.
    run_test_error(
        r##"
            class Foo
              def x; end
            end
            Foo.instance_method(:x).bind_call
            "##,
    );
}

#[test]
fn umethod_bind_call_receivers() {
    // Which receivers a method may be bound to: an instance of the
    // owner or of a subclass (the superclass chain, walked without
    // building the ancestor list), anything for a module's method,
    // a class object for a singleton method of an ancestor.
    run_test_once(
        r##"
            module BcMix; def mixed(a = 0) = [:mixed, self.class, a]; end
            module BcPre; def base(*a, **k, &b) = [:pre, super]; end
            class BcBase
              def base(*a, **k, &b) = [:base, self.class, a, k, b&.call]
              def self.klass_m(x) = [:klass_m, self, x]
            end
            class BcSub < BcBase; end
            class BcLeaf < BcSub; include BcMix; end
            class BcOther; end
            class BcPrepended < BcBase; prepend BcPre; end
            m = BcBase.instance_method(:base)
            err = ->(&b) { begin; b.call; rescue => e; [e.class, e.message]; end }
            r = []
            r << m.bind_call(BcBase.new) << m.bind_call(BcSub.new, 1) << m.bind_call(BcLeaf.new, 1, 2, k: 3) { :blk }
            r << m.bind_call(BcPrepended.new, 4)
            r << BcPrepended.instance_method(:base).bind_call(BcPrepended.new, 5)
            r << err.() { BcPrepended.instance_method(:base).bind_call(BcBase.new) }
            r << err.() { m.bind_call(BcOther.new) } << err.() { m.bind_call(nil) } << err.() { m.bind_call(BcBase) }
            r << err.() { BcSub.instance_method(:base).bind_call(BcOther.new) }
            r << err.() { BcLeaf.instance_method(:mixed).bind_call(BcBase.new, 9) }
            r << BcMix.instance_method(:mixed).bind_call(BcOther.new, 7) << BcMix.instance_method(:mixed).bind_call(3)
            r << Kernel.instance_method(:frozen?).bind_call(BasicObject.new)
            r << Object.instance_method(:to_s).bind_call(BcLeaf.new).sub(/0x\h+/, "XX")
            r << Kernel.instance_method(:to_s).bind_call(BasicObject.new).sub(/0x\h+/, "XX")
            r << err.() { m.bind(BcOther.new) } << m.bind(BcLeaf.new).call(8)
            anon = Class.new { def anon_m = 1 }
            r << err.() { anon.instance_method(:anon_m).bind_call(1) }.then { |c, msg| [c, msg.sub(/0x\h+/, "XX")] }
            km = BcBase.method(:klass_m).unbind
            r << km.bind_call(BcBase, 1) << km.bind_call(BcSub, 2) << km.bind_call(BcLeaf, 3)
            r << err.() { km.bind(BcOther) } << km.bind(BcSub).call(9)
            r << err.() { km.bind_call(BcOther, 4) } << err.() { km.bind_call(BcBase.new, 5) } << err.() { km.bind_call(Class, 6) }
            o = BcBase.new
            def o.single = :single
            sm = o.method(:single).unbind
            r << sm.bind_call(o) << err.() { sm.bind_call(BcBase.new) }
            r << Integer.instance_method(:+).bind_call(1, 2) << err.() { Integer.instance_method(:+).bind_call(1.5, 2) }
            r << Comparable.instance_method(:clamp).bind_call(5, 1, 3)
            r << err.() { m.bind_call } << err.() { m.bind_call(k: 1) }
            r
            "##,
    );
    // The same receivers from a warmed-up loop: the argument slice
    // handed on is the call's own rest Array each time.
    run_test(
        r##"
            class BcLoop; def add(a, b = 10, *r, k: 0) = a + b + r.sum + k; end
            class BcLoopSub < BcLoop; end
            m = BcLoop.instance_method(:add)
            o = BcLoopSub.new
            [m.bind_call(o, 1), m.bind_call(o, 1, 2), m.bind_call(o, 1, 2, 3, 4), m.bind_call(o, 1, k: 5), m.bind_call(o, *[1, 2, 3], k: 6)]
            "##,
    );
}

#[test]
fn method_compose() {
    run_test_with_prelude(
        r##"
            c = C.new
            up = proc { |s| s.upcase }
            dbl = D.new
            [
              (c.method(:succ) << up).call('Ruby'),
              (c.method(:succ) >> up).call('Ruby'),
              (c.method(:inc) << dbl).call(3),
              (c.method(:inc) >> dbl).call(3),
              (c.method(:pow_2) << proc { |x| x + x }).lambda?,
              (c.method(:pow_2) >> proc { |x| x + x }).lambda?,
              (c.method(:inc) << proc { |n, m| n * m }).call(2, 3),
            ]
            "##,
        r##"
            class C
              def succ(s); s.succ; end
              def pow_2(x); x * x; end
              def inc(x); x + 1; end
            end
            class D
              def call(n); n * 2; end
            end
            "##,
    );
    run_test_error(
        r##"
            class C; def succ(s); s.succ; end; end
            C.new.method(:succ) << Object.new
            "##,
    );
}

#[test]
fn method_curry() {
    run_test(
        r##"
            class C; def foo(a, b, cc); [a, b, cc]; end; end
            cu = C.new.method(:foo).curry
            [cu.is_a?(Proc), cu.call(1).call(2, 3)]
            "##,
    );
    run_test_error(
        r##"
            class C; def zero; end; end
            C.new.method(:zero).curry(1)
            "##,
    );
    run_test_error(
        r##"
            class C; def one(a); end; end
            C.new.method(:one).curry(0)
            "##,
    );
}

#[test]
fn method_super_method() {
    run_test_with_prelude(
        r##"
            obj = C.new
            obj.extend OverrideAgain
            m = obj.method(:overridden)
            [
              m.super_method.owner.to_s,
              m.super_method.receiver.equal?(obj),
              m.super_method.name,
              m.super_method.super_method.owner.to_s,
              m.super_method.super_method.super_method.owner.to_s,
              Object.new.method(:method).super_method,
              C.instance_method(:overridden).super_method.owner.to_s,
            ]
            "##,
        r##"
            module B; def overridden; "B"; end; end
            module BetweenBAndC; include B; def overridden; "x" + super; end; end
            class C; include BetweenBAndC; def overridden; "C" + super; end; end
            module OverrideAgain; def overridden; "O" + super; end; end
            "##,
    );
}

#[test]
fn method_to_proc_surface() {
    // arity / parameters reflect the *method*, not the shared body.
    run_test_with_prelude(
        r##"
            m = C.new.method(:f)
            g = C.new.method(:g)
            [
              m.to_proc.arity,
              g.to_proc.arity,
              m.to_proc.parameters,
              m.to_proc.lambda?,
              m.to_proc.call(10, 20),
            ]
            "##,
        r##"
            class C
              def f(a, b); a + b; end
              def g(*rest); rest; end
            end
            "##,
    );
    // source_location of a Method#to_proc proc is the method's,
    // shaped [String, Integer] on the def line.
    run_test_with_prelude(
        r##"
            sl = C.new.method(:f).to_proc.source_location
            ms = C.instance_method(:f).source_location
            [sl.is_a?(Array), sl.size == 2, sl[0].is_a?(String),
             sl[1].is_a?(Integer), sl[1] == ms[1]]
            "##,
        r##"
            class C
              def f(a, b); a + b; end
            end
            "##,
    );
    // binding's receiver is the *method's* receiver.
    run_test_with_prelude(
        r##"
            obj = C.new
            pr = obj.method(:f).to_proc
            pr.binding.receiver.equal?(obj)
            "##,
        r##"
            class C
              def f; self; end
            end
            "##,
    );
    // A block passed to the to_proc proc is forwarded to the method.
    run_test_with_prelude(
        r##"
            C.new.method(:each_twice).to_proc.call(3) { |n| n }
            "##,
        r##"
            class C
              def each_twice(n); r = []; 2.times { r << (yield n) }; r; end
            end
            "##,
    );
    // lambda-from-method semantics: instance_exec does NOT rebind
    // the receiver seen by the method body.
    run_test_with_prelude(
        r##"
            pr = A.new.method(:who).to_proc
            "a string".instance_exec(&pr)
            "##,
        r##"
            class A
              def who; self.class.name; end
            end
            "##,
    );
}

#[test]
fn method_to_proc_method_missing() {
    // A method_missing-backed Method#to_proc: arity is -1 and
    // calling it dispatches through (a possibly redefined)
    // method_missing.
    run_test_with_prelude(
        r##"
            d = D.new
            pr = d.method(:anything).to_proc
            [pr.arity, pr.call(1, 2)]
            "##,
        r##"
            class D
              def respond_to_missing?(name, priv = false); true; end
              def method_missing(name, *args); [name, args]; end
            end
            "##,
    );
}

#[test]
fn method_name_and_original_name() {
    // Plain lookup: name == original_name == the looked-up name.
    run_test_with_prelude(
        r##"
            m = C.new.method(:f)
            [m.name, m.original_name]
            "##,
        r##"
            class C; def f; 1; end; end
            "##,
    );
    // alias: name is the alias, original_name is the definition.
    run_test_once(
        r##"
            class C; def f; 1; end; alias g f; end
            m = C.new.method(:g)
            [m.name, m.original_name]
            "##,
    );
    // define_method from an UnboundMethod propagates the original
    // definition name behind the new installed name.
    run_test_once(
        r##"
            class C
              define_method(:my_is_a?, Kernel.instance_method(:is_a?))
            end
            m = C.new.method(:my_is_a?)
            [m.name, m.original_name, m.call(C)]
            "##,
    );
    // define_method from a bound Method likewise (owner-compatible
    // target: Sub < Base).
    run_test_once(
        r##"
            class Base; def real(x); x * 3; end; end
            class Sub < Base; define_method(:wrapped, Base.new.method(:real)); end
            m = Sub.new.method(:wrapped)
            [m.name, m.original_name, m.call(4)]
            "##,
    );
    // define_method from an owner-unrelated bound Method is a
    // TypeError (matching CRuby's bind-argument check).
    run_test_error(
        r##"
            class Src; def real(x); x * 3; end; end
            class Dst; define_method(:wrapped, Src.new.method(:real)); end
            "##,
    );
    // singleton_method name tracking.
    run_test_once(
        r##"
            obj = Object.new
            def obj.solo; 42; end
            m = obj.singleton_method(:solo)
            [m.name, m.original_name, m.call]
            "##,
    );
    // (public_)instance_method name / original_name through alias.
    run_test_once(
        r##"
            class C; def f; 1; end; alias g f; end
            um  = C.instance_method(:g)
            pum = C.public_instance_method(:g)
            [um.name, um.original_name, pum.name, pum.original_name]
            "##,
    );
}

#[test]
fn define_method_from_proc_source_location() {
    // resolve_iseq sees through the proc-based define_method
    // wrapper so source_location is the block's [String, Integer].
    run_test_once(
        r##"
            class C; define_method(:dm) { |x| x + 1 }; end
            sl = C.instance_method(:dm).source_location
            ps = C.new.method(:dm).to_proc.source_location
            [sl.is_a?(Array), sl.size == 2, sl[0].is_a?(String),
             sl[1].is_a?(Integer), ps[1] == sl[1],
             C.new.method(:dm).call(9)]
            "##,
    );
}

#[test]
fn module_method_bound_super_fallback() {
    // A module's UnboundMethod bound (via bind_call / bind) to an
    // object whose class does not include the module: `super`
    // resolves against the receiver's own class hierarchy.
    run_test_once(
        r##"
            module Mod
              def foo_super; "Mod-" + super; end
            end
            class Parent
              def foo_super; "Parent"; end
            end
            um = Mod.instance_method(:foo_super)
            a = um.bind_call(Parent.new)
            b = um.bind(Parent.new).call
            [a, b]
            "##,
    );
}

#[test]
fn super_method_past_prepended_and_included_modules() {
    // `super_method` goes on from where the method sits among the ancestors
    // of the class it was taken from (#2515).
    run_test_with_prelude(
        r##"
        m = D.instance_method(:foo)
        bm = D.new.method(:foo)
        [
          A.instance_method(:foo).super_method&.owner,
          B.singleton_class.instance_method(:foo).super_method&.owner,
          B.method(:foo).super_method&.owner,
          [m.super_method&.owner, m.super_method&.super_method&.owner,
           m.super_method&.super_method&.super_method&.owner],
          [bm.super_method&.owner, bm.super_method&.super_method&.owner,
           bm.super_method&.super_method&.super_method&.owner],
          bm.unbind.super_method.super_method&.owner,
          D.public_instance_method(:foo).super_method.super_method.super_method&.owner,
          P.instance_method(:foo).super_method,
          A.instance_method(:foo).super_method.super_method,
        ].map(&:to_s)
        "##,
        r##"
        module P; def foo = super; end
        class A; def foo = :a; end
        A.prepend(P)
        class B; def self.foo = :b; end
        B.singleton_class.prepend(P)
        module Q; def foo = super; end
        class D < A; include Q; def foo = super; end
        "##,
    );
}

#[test]
fn super_method_inspect_names_the_owner_alone() {
    // The class of a Method `super_method` answers is its owner, not the
    // receiver's class: `A#m`, where `method` answers `B(A)#m` (#2609).
    run_test_with_prelude(
        r##"
        o = D.new
        def o.m; end
        ext = G.new
        ext.extend(M)
        [
          B.new.method(:m).super_method,
          C.new.method(:m).super_method,
          C.new.method(:m),
          D.new.method(:m).super_method,
          o.method(:m).super_method,
          o.method(:m).super_method.super_method,
          B.method(:s).super_method,
          C.method(:s).super_method,
          E.new.method(:m).super_method,
          F.new.method(:m).super_method,
          ext.method(:m).super_method,
          B.new.method(:m).super_method.unbind,
          B.new.method(:m).super_method.unbind.bind(B.new),
          B.new.method(:m).super_method.dup,
          B.new.method(:m).super_method.clone,
          B.instance_method(:m).super_method,
        ].map { |m| [m.inspect, m.to_s].map { |s| s.split(' ')[0, 2] } }
        "##,
        r##"
        class A; def m; end; def self.s; end; end
        class B < A; def m; end; def self.s; end; end
        class C < B; end
        module M; def m; end; end
        class D; include M; def m; end; end
        module P; def m; end; end
        class E; prepend P; def m; end; end
        class F < E; end
        class G; def m; end; end
        "##,
    );
}

#[test]
fn super_method_eq_compares_the_class() {
    // `Method#==` compares the class too (CRuby's `METHOD::klass`), which
    // is the owner for `super_method`'s answer and the receiver's class
    // for `bind`'s.
    run_test_with_prelude(
        r##"
        b = B.new
        e = E.new
        sm = b.method(:m).super_method
        [
          sm == b.method(:m).super_method,
          sm.eql?(b.method(:m).super_method),
          sm == A.instance_method(:m).bind(b),
          sm.hash == A.instance_method(:m).bind(b).hash,
          sm.unbind == A.instance_method(:m),
          sm.unbind.bind(b) == sm,
          sm == sm.dup,
          sm == sm.clone,
          { sm => 1 }[b.method(:m).super_method],
          e.method(:m).super_method == E.instance_method(:m).super_method.bind(e),
          sm.owner, sm.receiver.equal?(b), sm.name,
        ]
        "##,
        r##"
        class A; def m; end; end
        class B < A; def m; end; end
        module P; def m; end; end
        class E; prepend P; def m; end; end
        "##,
    );
}

#[test]
fn super_method_of_an_alias_goes_by_the_original_name() {
    // `super` in the body of an alias calls the original name's method,
    // and that is the name of what `super_method` answers.
    run_test_with_prelude(
        r##"
        [
          B.instance_method(:k).super_method,
          B.new.method(:k).super_method,
          C.new.method(:k).super_method,
        ].map { |m| [m.inspect.split(' ')[0, 2], m.name, m.original_name, m.owner] } +
        [B.new.method(:k).super_method.call(1), B.new.k(1)]
        "##,
        r##"
        class A; def m(x) = [:A, x]; def k(x) = :Ak; end
        class B < A; def m(x) = [:B, x, super(x + 1)]; alias_method :k, :m; end
        class C < B; end
        "##,
    );
}

// #2890: anonymous `*`, `**` and `&` in `Method#inspect`, written as
// CRuby's `method_inspect` writes what `parameters` reports.
#[test]
fn inspect_anonymous_parameters() {
    run_test_with_prelude(
        r##"
        ms = A.instance_methods(false).sort_by { _1.to_s[/\d+/].to_i }
        ms.map { |n| A.instance_method(n).inspect[/\(.*\)/] } <<
          proc { |*, **, &b| }.parameters << A.new.method(:a9).inspect[/\(.*\)/]
        "##,
        r##"
        class A
          def a1(*) = 1
          def a2(**) = 1
          def a3(*, **) = 1
          def a4(*, **, &) = 1
          def a5(x, *, **, &) = 1
          def a6(*, &) = 1
          def a7(&) = 1
          def a8(*, k: 1, **) = 1
          def a9(...) = 1
          def a10(x, ...) = 1
          def a11(**, &blk) = 1
          def a12(a, **, &blk) = 1
          def a13(a, b = 1, *c, d, e:, f: 2, **g, &h) = 1
          def a14(**nil) = 1
          def a16(*r, **) = 1
          def a17(*, **kw) = 1
          def a18(x, y = 1, ...) = 1
          def a19(*, **nil, &) = 1
          def a21(*, k:) = 1
          def a22(k:, **) = 1
          def a23(a, *, b) = 1
          def a24(*, **, &b) = 1
          def a25(*a, **b, &) = 1
          define_method(:a27) { |*, **, &b| }
          define_method(:a28) { |x, (y, z), *| }
        end
        "##,
    );
}

/// #3078: the classes are shown by their `inspect` (`rb_inspect`), so in
/// the result encoding, and an ASCII text is BINARY.
#[test]
fn method_inspect_class_name_encoding() {
    run_test_once(
        r##"
        $VERBOSE = nil
        def enc(s) = [s.b.gsub(/0x\h{8,}/n, "0x").gsub(/ [^ ]*:\d+>/n, ">").inspect, s.encoding.to_s]
        class U3078É; def q; end; def é; end; end
        class U3078Ins; def self.inspect = "INS"; def self.to_s = "TOS"; def q; end; end
        class U3078Sub < U3078Ins; def self.inspect = "SUB"; end
        names = [U3078É, U3078Ins]
        names << Object.const_set("Ａ3078".encode("EUC-JP"), Class.new { def q; end })
        names << Class.new { def q; end }.set_temporary_name("é<".encode("ISO-8859-1"))
        ["US-ASCII", "UTF-8", "EUC-JP"].flat_map do |ext|
          Encoding.default_external = ext
          r = names.flat_map do |c|
            o = c.new
            def o.s; end
            sub = Class.new(c).set_temporary_name("s<>")
            [c.instance_method(:q), c.new.method(:q), sub.new.method(:q), o.method(:s)].map do |m|
              enc(m.inspect)
            rescue => e
              e.class.to_s
            end
          end
          r << enc(U3078Sub.new.method(:q).inspect) << enc(U3078É.instance_method(:é).inspect)
        end
        "##,
    );
}
