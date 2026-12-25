use crate::tests::*;

#[test]
fn bare_visibility_no_cref_no_panic() {
    // Bare `private`/`public` at the top level — where the
    // lexical-class frame carries no Cref — previously aborted the
    // process at `set_context_visibility().unwrap()`. It must now
    // toggle the top-level default visibility (CRuby: top level
    // starts `private`).
    run_test(
        r#"
            def pa; end
            public
            def pb; end
            private
            def pc; end
            [Object.public_instance_methods(false).include?(:pb),
             Object.private_instance_methods(false).include?(:pa),
             Object.private_instance_methods(false).include?(:pc)]
            "#,
    );
    // bare modifier at top level returns nil and does not abort
    run_test(r#"def t; end; (private).inspect"#);
    run_test(r#"def t; end; (public).inspect"#);
}

#[test]
fn def_forces_private_lifecycle_hooks() {
    // `initialize`, `initialize_copy/dup/clone`, and
    // `respond_to_missing?` are always private when defined via `def`.
    run_test(
        r#"
            class DefLifecycle
              def initialize; end
              def initialize_copy(o); end
              def respond_to_missing?(n, i); end
            end
            DefLifecycle.private_instance_methods(false).sort
            "#,
    );
}

#[test]
fn def_on_frozen_raises_frozen_error() {
    // Defining a method on a frozen class / module / object raises
    // FrozenError; nil/true/false still accept singleton methods.
    run_test(
        r#"
            klass = Class.new; klass.freeze
            r1 = begin; klass.class_eval { def a; end }; :no; rescue FrozenError; :frozen; end
            o = Object.new; o.freeze
            r2 = begin; def o.b; end; :no; rescue FrozenError; :frozen; end
            def nil.gg; 1; end   # allowed despite nil being frozen
            [r1, r2, nil.gg]
            "#,
    );
}

#[test]
fn nested_def_targets_owning_class() {
    // A nested `def` inside a method body defines on the enclosing
    // method's class and is public, whether that class comes from the
    // `class` keyword or a dynamic `Class.new`/`class_exec` block.
    run_test(
        r#"
            class NestOuter
              def build; def built; 42; end; end
            end
            NestOuter.new.build
            a = NestOuter.new.built                       # public, callable
            cls = Class.new { def build2; def built2; 7; end; end }
            cls.new.build2
            b = cls.new.built2
            c = begin; Object.new.built2; :no; rescue NoMethodError; :nme; end
            [a, b, c]
            "#,
    );
}

#[test]
fn wrong_number_of_args_with_rest_uses_plus() {
    // A method with an explicit `*rest` reports the required count with
    // a `+` suffix; a private method called with an explicit receiver
    // reports "private method … called".
    run_test(
        r#"
            def rq(a, b, *c); end
            m1 = begin; rq(1); rescue ArgumentError => e; e.message; end
            class PrivRcv; private; def secret; end; end
            m2 = begin; PrivRcv.new.secret; rescue NoMethodError => e; e.message.include?("private"); end
            [m1, m2]
            "#,
    );
}

#[test]
fn toplevel_private_public() {
    // Top-level `private`/`public`/`protected` target Object, and
    // Object's own private instance methods surface in
    // `Object.private_methods(true)` (CRuby semantics).
    run_test(
        r#"
            def mp1; 1; end
            def mp2; 2; end
            def mp3; 3; end
            private :mp1
            private :mp2, :mp3
            r = []
            r << Object.private_instance_methods(false).include?(:mp1)
            r << Object.private_methods(true).include?(:mp1)
            r << Object.private_methods(true).include?(:mp2)
            r << Object.private_methods(true).include?(:mp3)
            public :mp1
            r << Object.private_methods(true).include?(:mp1)
            # array argument form + return value
            r << (private([:mp2, :mp3]))
            r << (private :mp1)
            # Kernel's instance-method list must NOT bleed in Object's
            r << Kernel.public_instance_methods(true).include?(:mp1)
            r
            "#,
    );
    run_test_error(r#"private :no_such_toplevel_method_xyz"#);
}

#[test]
fn toplevel_protected_and_direct() {
    // obj.protected_methods(true) includes Object's own protected
    // instance methods (the whole ancestry); the `(false)` direct
    // variants; and Kernel's instance view must not bleed Object's.
    run_test(
        r#"
            class Object
              def tp1; 1; end
              protected :tp1
              def tp2; 2; end
            end
            Object.send(:private, :tp2)
            r = []
            r << Object.protected_instance_methods(false).include?(:tp1)
            r << Object.protected_methods(true).include?(:tp1)
            r << Object.new.protected_methods(true).include?(:tp1)
            r << Object.private_methods(false).include?(:tp2)
            r << Object.protected_methods(false).include?(:tp1)
            r << Kernel.protected_instance_methods(true).include?(:tp1)
            r
            "#,
    );
}

#[test]
fn test_teq() {
    run_tests(&[
        "Integer === 4",
        "Integer === 4.5",
        "Integer === 'Ruby'",
        "Float === 4.5",
        "Float === 'Ruby'",
    ]);
    run_test(
        r#"
        class C
        end
        C === C.new"#,
    );
    run_test(
        r#"
        class S
        end
        class C < S
        end
        S === C.new"#,
    );
}

#[test]
fn compare() {
    run_test(
        r#"
        module Foo
        end
        class Bar
          include Foo
        end
        class Baz < Bar
        end
        class Qux
        end
        res = []
        res << (Bar < Foo)     # => true
        res << (Baz < Bar)     # => true
        res << (Baz < Foo)     # => true
        res << (Baz < Qux)     # => nil
        res << (Baz > Qux)     # => nil
        res
        "#,
    );
    run_test_error(
        r##"
        module Foo; end
        Foo < Object.new
        "##,
    )
}

#[test]
fn compare_le_ge() {
    run_test(
        r#"
        module Foo; end
        class Bar; include Foo; end
        class Baz < Bar; end
        class Qux; end
        res = []
        # <=
        res << (Bar <= Foo)   # true (includes)
        res << (Baz <= Bar)   # true (subclass)
        res << (Baz <= Foo)   # true (transitive include)
        res << (Foo <= Foo)   # true (equal)
        res << (Bar <= Bar)   # true (equal)
        res << (Foo <= Bar)   # false (ancestor)
        res << (Bar <= Baz)   # false (ancestor)
        res << (Bar <= Qux)   # nil (unrelated)
        # >=
        res << (Foo >= Bar)   # true (included by)
        res << (Bar >= Baz)   # true (superclass)
        res << (Foo >= Baz)   # true (transitive)
        res << (Foo >= Foo)   # true (equal)
        res << (Bar >= Foo)   # false (descendant)
        res << (Baz >= Bar)   # false (descendant)
        res << (Bar >= Qux)   # nil (unrelated)
        res
        "#,
    );
    run_test_error(
        r##"
        module Foo; end
        Foo <= Object.new
        "##,
    );
    run_test_error(
        r##"
        module Foo; end
        Foo >= Object.new
        "##,
    );
}

#[test]
fn singleton_class_q() {
    run_test(
        r#"
        class A; end
        [A.singleton_class.singleton_class?, A.singleton_class?,
         Class.singleton_class?, Object.singleton_class?]
        "#,
    );
}

#[test]
fn attr_reader() {
    run_test(
        r#"
        c = class A
          def f(x,y)
            @v = x
            @w = y
          end
          attr_reader :v, "w"
        end
        a = A.new
        a.f(7,11)
        [a.v, a.w, c]
        "#,
    );
}

#[test]
fn attr_writer() {
    run_test(
        r#"
        c = class A
          def f(x,y)
            @v = x
            @w = y
          end
          attr_writer :v, "w"
          attr_reader :v, "w"
        end
        a = A.new
        a.v = 7
        a.w = 11
        [a.v, a.w, c]
        "#,
    );
}

#[test]
fn attr_result_survives_gc_in_method_added_hook() {
    // The Symbol-array result of attr_reader/attr_writer/attr_accessor
    // is a bare heap object owned by the native frame while the
    // method_added hook runs Ruby per attribute; without temp-rooting,
    // a collection reached inside the hook sweeps it mid-loop and the
    // next push aborts on the freed cell (issue #985's darwin
    // SIGABRT). `GC.start` requests a collection and the loop's
    // safepoint runs it *inside the hook* — this deterministically
    // aborted (ARRAY != INVALID in Array::push, non-unwinding panic)
    // before the fix, on x86-64 too.
    run_test(
        r#"
            class C
              def self.method_added(name)
                GC.start
                10.times { |i| i }  # pass a safepoint so the GC runs here
              end
              $r = attr_accessor :a, :b, :c
              $w = attr_writer :d, :e
              $rd = attr_reader :f, :g
            end
            [$r, $w, $rd]
            "#,
    );
}

#[test]
fn attr_accessor() {
    run_test(
        r#"
        c = class A
          def f(x,y)
            @v = x
            @w = y
          end
          attr_accessor :v, "w"
        end
        a = A.new
        a.v = 7
        a.w = 11
        [a.v, a.w, c]
        "#,
    );
}

#[test]
fn attr_accessor_assign_op() {
    run_test(
        r#"
        class A
          attr_accessor :v
        end
        a = A.new
        a.v = 7
        a.v *= 3
        a.v
        "#,
    );
}

#[test]
fn define_method() {
    run_test_with_prelude(
        r#"
            C.new.foo(17)
        "#,
        r#"
            class C
              def bar
                "bar"
              end
              p = Proc.new { |a| a * 100 }
              define_method "foo", p
            end
            "#,
    );
    run_test_with_prelude(
        r#"
            3.baz(4)
        "#,
        r#"
            class Integer
              define_method "baz" do |other|
                self * other
              end
            end
            "#,
    );
    run_test(
        r##"
        class C
          a = 42
          define_method :foo do |x|
            a += x
          end
        end
        c = C.new
        g = 0
        100.times { |x|
            g += c.foo(x)
        }
        g
        "##,
    );
    run_test_with_prelude(
        r#"
            C.new.foo
        "#,
        r#"
            class C
              def bar
                42
              end
              define_method :foo, instance_method(:bar)
            end
            "#,
    );
}

#[test]
fn define_method_return() {
    // `return` inside a `define_method` block acts like a lambda-style
    // method return: it exits the method created by `define_method`,
    // not the block's lexical enclosing scope.
    run_test(
        r#"
            k = Class.new { define_method(:m) { return 42 } }
            k.new.m
            "#,
    );
    // Multiple return values via `return a, b` — wraps as an Array.
    run_test(
        r#"
            k = Class.new { define_method(:m) { |a, b| return a, b } }
            k.new.m(10, 20)
            "#,
    );
    // `return` from a nested block still targets the proc-method frame.
    run_test(
        r#"
            k = Class.new { define_method(:m) { [1, 2, 3].each { |x| return x if x == 2 }; :no_return } }
            k.new.m
            "#,
    );
}

#[test]
fn define_method_in_eval() {
    // `def` inside string class_eval inherits the receiver's lexical
    // context so that constants defined in C are visible.
    run_test_once(
        r#"
            class C
              X = 99
            end
            C.class_eval "def get_x; X; end"
            C.new.get_x
            "#,
    );
}

#[test]
fn module_new() {
    // Module.new returns an anonymous module with nil name
    run_test(
        r#"
            m = Module.new
            m.name
            "#,
    );
    // Module.new creates a proper Module
    run_test(
        r#"
            Module.new.is_a?(Module)
            "#,
    );
}

#[test]
fn module_new_with_block() {
    run_test(
        r#"
            m = Module.new do |mod|
              mod.define_method(:hello) { "world" }
            end
            Class.new { include m }.new.hello
            "#,
    );
}

#[test]
fn module_new_subclass() {
    run_test_once(
        r#"
            class MyMod < Module
              def initialize(name)
                @name = name
                super()
              end
              def my_name; @name; end
            end
            m = MyMod.new("test")
            [m.is_a?(MyMod), m.is_a?(Module), m.my_name]
            "#,
    );
}

#[test]
fn public_instance_method() {
    run_test_with_prelude(
        r##"
            Foo.public_instance_method(:bar).name
            "##,
        r##"
            class Foo
              def bar; end
            end
            "##,
    );
}

#[test]
fn set_temporary_name() {
    // set_temporary_name returns self
    run_test(
        r#"
            m = Module.new
            m.set_temporary_name("foo").equal?(m)
            "#,
    );
    // set_temporary_name changes name
    run_test(
        r#"
            m = Module.new
            m.set_temporary_name("my_temp")
            m.name
            "#,
    );
    // set_temporary_name with nil resets name
    run_test(
        r#"
            m = Module.new
            m.set_temporary_name("temp")
            m.set_temporary_name(nil)
            m.name
            "#,
    );
    // set_temporary_name works on Class.new
    run_test(
        r#"
            c = Class.new
            c.set_temporary_name("my_cls")
            c.name
            "#,
    );
}

#[test]
fn module_eval() {
    run_test_with_prelude(
        r#"
        a = 1
        C.class_eval %Q{
          def m                   # メソッドを動的に定義できる。
            return :m, #{a}, self.class
          end
        }
        C.new.m
        "#,
        r#"
        class C
        end
        "#,
    );
    run_test_with_prelude(
        r#"
        a = 1
        C.class_eval do |m|
            def f
                self.class
            end
        end
        C.new.f
        "#,
        r#"
        class C
        end
        "#,
    );
    // constant lookup in class_eval with string
    run_test_with_prelude(
        r#"C.class_eval("X")"#,
        r#"
        class C
          X = 99
        end
        "#,
    );
}

#[test]
fn module_function() {
    run_test_with_prelude(
        "[M.c]",
        r#"
            module M
              def a; 1; end
              def b; 2; end
              module_function
              def c; 3; end
            end
            "#,
    );
    run_test_with_prelude(
        "[M.a, M.b]",
        r#"
            module M
              def a; 1; end
              def b; 2; end
              def c; 3; end
              module_function :a, "b"
            end
            "#,
    );
    run_test(
        r#"
            module M
              def a; 1; end
              def b; 2; end
              module_function :a, "b"
            end
            "#,
    );
    run_test_error(
        r#"
            module M
              module_function 100
            end
            "#,
    );
}

#[test]
fn include() {
    run_test(
        r#"
            module M
            end
            class C1
              include M
            end
            class C2 < C1
              include M   # この include は無視される
            end

            C2.ancestors.inspect  # => [C2, C1, M, Object, Kernel]
            "#,
    );
    run_test(
        r#"
            module M
            end
            class C1
            end
            class C2 < C1
              include M
            end
            class C1
              include M
            end

            C2.ancestors.inspect
            "#,
    );
    run_test_with_prelude(
        "C.new.f",
        r#"
            module M1
              def f; "M1"; end
            end
            module M2
              def f; "M2"; end
            end
            class C
              include M1, M2 
            end
            "#,
    );
    run_test_with_prelude(
        r#"
            $res = []
            C.new.f
            $res
            "#,
        r#"
        module M1
          def f
            $res << "M1"
          end
        end

        module M2
          def f
            $res << "M2"
            super
          end
        end

        class C
          include M1
          include M2
          def f
            $res << "C"
            super
          end
        end
        "#,
    );
    run_test_with_prelude(
        r#"
            $res = []
            C.new.f
            $res
            "#,
        r#"
        module M1
          def f
            $res << "M1"
          end
        end

        module M2
          def f
            $res << "M2"
            super
          end
        end

        class C
          include M2,M1
          def f
            $res << "C"
            super
          end
        end
        "#,
    );
    run_test_with_prelude(
        r#"
            C.new.f
            "#,
        r#"
            module M
              def f
                "M"
              end
            end

            module M1
              include M
            end

            module M2
              include M1
            end

            class C
              include M2
            end
        "#,
    );
    run_test_error(
        r#"
            module M
            end
            module M2
              include M
            end
            module M
              include M2
            end
            "#,
    );
    run_test_error(
        r#"
            class M; end
            class C
              include M 
            end
            "#,
    );
    run_test_error(
        r#"
            class C
              include
            end
            "#,
    );
}

#[test]
fn prepend() {
    run_test_with_prelude(
        r##"
        Recorder::RECORDS
        "##,
        r##"
        class Recorder
          RECORDS = []
        end

        module X
          def self.prepend_features(mod)
            Recorder::RECORDS << mod
          end
        end

        class A
          prepend X
        end

        class B
          include X
        end

        class C
          prepend X
        end
        "##,
    );
    run_test_with_prelude(
        r##"
            $res = []
            a = A.new
            a.foo
            # (1x) (2x)(ここの super で A#foo を呼びだす) (1a) (3x) の順に実行される
            # >> X1
            # >> A
            # >> X2
            $res
            "##,
        r##"
            # super と prepend の組み合わせの例
            module X
              def foo
                $res << "X1" # (1x)
                super # (2x)
                $res << "X2" # (3x)
              end
            end

            class A
              prepend X

              def foo
                $res << "A" #(1a)
              end
            end
        "##,
    );
    run_test_error(
        r#"
            module M
            end
            module M2
              prepend M
            end
            module M
              prepend M2
            end
            "#,
    );
}

#[test]
fn constants() {
    run_test_with_prelude(
        r#"
            [C.constants.sort!, C.constants(false).sort!]
            "#,
        r#"
            class S
              S1 = 100
            end
            class C < S
              C1 = 1
              C2 = 2
            end
        "#,
    );
}

#[test]
fn ancestors() {
    run_test_with_prelude(
        r#"
            (C.ancestors - S.ancestors).map(&:to_s)
            "#,
        r#"
            module M
            end
            class S
            end
            class C < S
              include M
            end
        "#,
    );
}

#[test]
fn instance_methods() {
    run_test_with_prelude(
        r#"
            [(C.instance_methods - S.instance_methods).sort!, C.instance_methods(false).sort!]
            "#,
        r#"
            class S
              def s; end
            end
            class C < S
              def c1; end
              def c2; end
            end
        "#,
    );
    run_test_with_prelude(
        r##"
            [
              Foo.instance_methods(false).sort,
              Foo.instance_methods(true).sort - Object.instance_methods(true),
              Foo.private_instance_methods(false).sort,
              Foo.private_instance_methods(true).sort - Object.private_instance_methods(true)
            ]
        "##,
        r##"
        class Foo
          private;   def private_foo()   end
          protected; def protected_foo() end
          public;    def public_foo()    end
        end
        "##,
    );
}

#[test]
fn instance_method() {
    run_test_with_prelude(
        r#"
            $res = []
            interpreter = Interpreter.new
            interpreter.interpret('dave')
            $res
            "#,
        r#"
            class Interpreter
              def do_a() $res << "there, "; end
              def do_d() $res << "Hello ";  end
              def do_e() $res << "!\n";     end
              def do_v() $res << "Dave";    end
              Dispatcher = {
                "a" => instance_method(:do_a),
                "d" => instance_method(:do_d),
                "e" => instance_method(:do_e),
                "v" => instance_method(:do_v)
              }
              def interpret(string)
                string.each_char {|b| Dispatcher[b].bind(self).call }
              end
            end
        "#,
    );
}

#[test]
fn undef_method() {
    run_test_once(
        r#"
            class S
              def f; end
            end
            class C < S
            end
            C.undef_method(:f)
            [
                C.instance_methods - Object.instance_methods,
                S.instance_methods - Object.instance_methods
            ]
            "#,
    );
    run_test_error(
        r##"
            class S
              def f; end
            end
            class C < S
            end
            C.undef_method(:f)
            C.new.f
        "##,
    );
}

#[test]
fn remove_method() {
    run_test(
        r#"
            class S
              def f; end
            end
            class C < S
            end
            S.remove_method(:f)
            "#,
    );
    run_test_error(
        r#"
            class S
              def f; end
            end
            class C < S
            end
            C.remove_method(:f)
            "#,
    );
    run_test(
        r#"
            class S
              def f; end
            end
            class C < S
            end
            S.remove_method(:f)
            S.instance_methods - Object.instance_methods
            "#,
    );
}

#[test]
fn const_defined() {
    run_test_with_prelude(
        r#"
            [C.const_defined?(:C1), C.const_defined?(:C3), C.const_defined?(:S1), C.const_defined?(:S1, true), C.const_defined?(:S1, false)]
            "#,
        r#"
            class S
              S1 = 100
            end
            class C < S
              C1 = 1
              C2 = 2
            end
        "#,
    );
}

#[test]
fn const_get() {
    run_test_with_prelude(
        r#"
            C.const_get(:S1)
            "#,
        r#"
            class S
              S1 = 100
            end
            class C < S
              C1 = 1
              C2 = 2
            end
        "#,
    );
    run_test_error(
        r#"
            class S
              S1 = 100
            end
            class C < S
              C1 = 1
              C2 = 2
            end
            C.const_get(:S1, false)
            "#,
    );
}

#[test]
fn const_set() {
    // `run_test_once` (not a warmup loop): each `const_set` re-defines
    // `Foo::FOO`/`Foo::BAR`, so re-running would emit "already
    // initialized constant" warnings on every iteration.
    run_test_once(
        r#"
            module Foo; end
            res = []
            res << Foo.const_set(:FOO, 123)
            res << Foo::FOO
            res << Foo.const_set('BAR', 'abc')
            res << Foo::BAR
            res << Foo.const_set('BAR', '123')
            res
            "#,
    );
}

#[test]
fn const_remove() {
    run_test_once(
        r#"
            Bar = 100
            class Foo
              autoload :Bar, "./c"
              def self.remove
                remove_const(:Bar)
              end
              def self.define
                const_set(:Bar, 2)
              end
              def self.get
                Bar
              end
            end
            res = []
            res << Foo.get
            res << Foo.remove
            res << Foo.get
            res << Foo.define
            res << Foo.get
            res
            "#,
    );
}

#[test]
fn private() {
    run_test_with_prelude(
        r#"
            C.new.g
            "#,
        r#"
            class C
              private def f; 5; end
              def g; f; end
            end
        "#,
    );
    run_test_error(
        r#"
            class C
              private def f; 5; end
              def g; f; end
            end
            C.new.f
        "#,
    );
}

#[test]
fn private_class_method() {
    run_test_error(
        r#"
            module Foo
                def self.foo; end
            end
            Foo.private_class_method(:foo)
            Foo.foo
            "#,
    )
}

#[test]
fn public() {
    run_test_with_prelude(
        r#"
            D.new.f
            "#,
        r#"
            class C
              private def f; 5; end
            end

            class D < C
              public :f
            end
        "#,
    );
    run_test_with_prelude(
        r#"
            $res = []
            class C
                $res << public(:f)
                $res << public("f")
                $res << public
                $res << public(["f"])
                $res << public(:f, :g, :h)
            end
            $res
            "#,
        r#"
            class C
              def f; end
              def g; end
              def h; end
            end
        "#,
    );
    run_test_error(r#"class C; public(1); end"#);
    run_test_error(r#"class C; public(:k); end"#);
    run_test_error(r#"class C; public(1,2); end"#);
    run_test_error(r#"class C; public([1,2]); end"#);
}

#[test]
fn alias_method() {
    run_test(
        r#"
            class String
              alias_method :foo, :upcase
            end
            "abdG&0[]nim".foo
            "#,
    );
}

#[test]
fn method_defined() {
    run_test(
        r##"
        module A
          def method1; end
          private def private_method1; end
          protected def protected_method1; end
        end
        class B
          def method2; end
          private def private_method2; end
          protected def protected_method2; end
        end
        class C < B
          include A
          def method3; end
        end
        x = []
        x << A.method_defined?(:method1)                         #=> true
        x << A.public_method_defined?(:method1)                  #=> true
        x << A.private_method_defined?(:method1)                 #=> false
        x << A.protected_method_defined?(:method1)               #=> false
        x << C.method_defined?("method1")                        #=> true
        x << C.public_method_defined?("method1")                 #=> true
        x << C.private_method_defined?("method1")                #=> false
        x << C.protected_method_defined?("method1")              #=> false
        x << C.method_defined?("method2")                        #=> true
        x << C.method_defined?("method2", true)                  #=> true
        x << C.method_defined?("method2", false)                 #=> false
        x << C.method_defined?("method3")                        #=> true
        x << C.method_defined?("protected_method1")              #=> true
        x << C.method_defined?("method4")                        #=> false
        x << C.method_defined?("private_method2")                #=> false
        x << C.private_method_defined?("private_method2")        #=> true
        x << C.public_method_defined?("private_method2")         #=> false
        x << C.protected_method_defined?("private_method2")      #=> false
        x << C.private_method_defined?("private_method2", true)  #=> true
        x << C.private_method_defined?("private_method2", false) #=> false
        x << B.private_method_defined?("private_method2", true)  #=> true
        x << B.private_method_defined?("private_method2", false) #=> true
        x
        "##,
    )
}

#[test]
fn included_callback() {
    run_test(
        r##"
        $res = []
        module M
          def self.included(base)
            $res << "included:#{base}"
          end
        end
        class C
          include M
        end
        $res
        "##,
    );
}

#[test]
fn extended_callback() {
    run_test(
        r##"
        $res = []
        module Foo
          def self.extended(base)
            $res << "extended:#{base}"
          end
        end
        module Bar
          extend Foo
        end
        $res
        "##,
    );
    run_test(
        r##"
        $res = []
        module M
          def self.extended(base)
            $res << "extended:#{base}"
          end
        end
        class C
          extend M
        end
        $res
        "##,
    );
}

#[test]
fn prepended_callback() {
    run_test(
        r##"
        $res = []
        module M
          def self.prepended(base)
            $res << "prepended:#{base}"
          end
        end
        class C
          prepend M
        end
        $res
        "##,
    );
}

#[test]
fn prepend_chain_order() {
    // Multiple prepends layer in CRuby's expected order: the
    // *most recently prepended* iclass sits closest to the class.
    // ruby/spec `core/module/prepend_spec.rb` "prepends multiple
    // modules in the right order".
    run_test(
        r##"
            m1 = Module.new { def chain; super << :m1; end }
            m2 = Module.new { def chain; super << :m2; end; prepend(m1) }
            c  = Class.new  { def chain; [:c]; end; prepend(m2) }
            c.new.chain
            "##,
    );
}

#[test]
fn prepend_propagates_to_subclass_chain() {
    // A class that already includes a module observes a later
    // prepend on that module — `b.include(a); a.prepend(m)` must
    // splice `m` into `b`'s chain. ruby/spec
    // `core/module/prepend_spec.rb` "adds the module in the
    // subclass chains" + "modifies the ancestor chain".
    run_test(
        r##"
            m = Module.new { def chain; super << :m; end }
            a = Module.new
            b = Class.new   { def chain; [:b]; end }
            b.include(a)
            a.prepend(m)
            [b.ancestors.take(4).map { |x| x.equal?(m) ? :m : x.equal?(a) ? :a : x.equal?(b) ? :b : x.name },
             b.new.chain]
            "##,
    );
}

#[test]
fn prepend_dup_class() {
    // Duping a class that has prepended modules must keep the
    // prepended module reachable via the dup, and the dup must
    // still be a Class (so `c.dup.new` works). ruby/spec
    // `core/module/prepend_spec.rb` "keeps the module in the chain
    // when dupping the class".
    run_test(
        r##"
            m = Module.new { def hello; :from_m; end }
            c = Class.new { prepend m }
            d = c.dup
            [d.is_a?(Class), d.new.kind_of?(m), d.new.hello]
            "##,
    );
}

#[test]
fn prepend_define_method_super() {
    // `define_method` inside a class with a prepended module:
    // `super` from the proc body must resolve through the
    // surrounding class's super, not the enclosing toplevel
    // block. ruby/spec `core/module/prepend_spec.rb` "does not
    // interfere with a define_method super in the original class".
    run_test(
        r##"
            base = Class.new { def foo(ary); ary << 1; end }
            child = Class.new(base) {
              define_method(:foo) { |ary| ary << 2; super(ary) }
            }
            mod = Module.new { def foo(ary); ary << 3; super(ary); end }
            child.prepend(mod)
            ary = []
            child.new.foo(ary)
            ary
            "##,
    );
}

#[test]
fn include_reaches_existing_includers() {
    // A module included into one that is already mixed in reaches
    // every includer (CRuby 3.0+): classes, modules, and a module's
    // own singleton class after `extend self`.
    run_test_once(
        r#"
            m1 = Module.new
            m2 = Module.new { def m2; :m2; end }
            m3 = Module.new { def m3; :m3; end }
            m4 = Module.new { def m4; :m4; end }
            c = Class.new
            c.include(m1); m1.include(m2); m2.include(m3); m3.include(m4)
            r = [c.new.m2, c.new.m3, c.new.m4, c.ancestors.size]
            a = Module.new { extend self }
            b = Module.new { def foo; :foo; end }
            a.include b
            r << a.foo
            n1 = Module.new; n2 = Module.new; n3 = Module.new { include n2 }
            n2.include n1
            r << (n3.ancestors == [n3, n2, n1])
            # Already an ancestor of the includer: no second copy.
            d = Class.new { include n1; include n3 }
            n2.include n1
            r << d.ancestors.count(n1)
            r
            "#,
    );
}

#[test]
fn const_added_reports_the_definition_line() {
    run_test_once(
        r#"
            lines = []
            mod = Module.new do
              define_singleton_method(:const_added) do |name|
                lines << [name, caller_locations(1, 1)[0].lineno]
              end
            end
            mod.module_eval("TEST = 1\n\nmodule Sub\nend\n\nclass SubC\nend\n", "x.rb", 10)
            mod.const_set(:SET, 1)
            lines.map(&:first) + lines.take(3).map(&:last)
            "#,
    );
}

#[test]
fn append_features_callback() {
    run_test(
        r##"
        $res = []
        module M
          def self.append_features(base)
            $res << "append_features:#{base}"
            super
          end
        end
        class C
          include M
        end
        $res
        "##,
    );
}

#[test]
fn extend_object_callback() {
    run_test(
        r##"
        $res = []
        module M
          def self.extend_object(obj)
            $res << "extend_object:#{obj}"
            super
          end
          def hello
            "hello"
          end
        end
        class C
          extend M
        end
        $res << C.hello
        $res
        "##,
    );
}

#[test]
fn method_added_hook() {
    run_test(
        r##"
            $res = []
            class C
              def self.method_added(name)
                $res << name
              end
              def foo; end
              def bar; end
            end
            $res
            "##,
    );
}

#[test]
fn singleton_method_added_hook() {
    run_test(
        r##"
            $res = []
            class C
              def self.singleton_method_added(name)
                $res << name
              end
              def self.foo; end
              def self.bar; end
            end
            $res
            "##,
    );
}

#[test]
fn method_removed_hook() {
    run_test(
        r##"
            $res = []
            class C
              def self.method_removed(name)
                $res << name
              end
              def foo; end
              def bar; end
              remove_method :foo
            end
            $res
            "##,
    );
}

#[test]
fn method_undefined_hook() {
    run_test(
        r##"
            $res = []
            class C
              def self.method_undefined(name)
                $res << name
              end
              def foo; end
              undef_method :foo
            end
            $res
            "##,
    );
}

#[test]
fn singleton_method_removed_hook() {
    run_test(
        r##"
            $res = []
            class C
              def self.singleton_method_removed(name)
                $res << name
              end
              def self.foo; end
              def self.bar; end
              class << self
                remove_method :foo
              end
            end
            $res
            "##,
    );
}

#[test]
fn singleton_method_undefined_hook() {
    run_test(
        r##"
            $res = []
            class C
              def self.singleton_method_undefined(name)
                $res << name
              end
              def self.foo; end
              def self.bar; end
              class << self
                undef_method :foo, :bar
              end
            end
            $res
            "##,
    );
}

#[test]
fn singleton_method_removed_on_object() {
    run_test(
        r##"
            $res = []
            obj = Object.new
            def obj.singleton_method_removed(name)
              $res << name
            end
            def obj.foo; end
            def obj.bar; end
            class << obj
              remove_method :foo, :bar
            end
            $res
            "##,
    );
}

#[test]
fn singleton_method_undefined_on_object() {
    run_test(
        r##"
            $res = []
            obj = Object.new
            def obj.singleton_method_undefined(name)
              $res << name
            end
            def obj.foo; end
            def obj.bar; end
            class << obj
              undef_method :foo, :bar
            end
            $res
            "##,
    );
}

#[test]
fn const_added_hook() {
    run_test_with_prelude(
        r##"
            $res
            "##,
        r##"
            $res = []
            class C
              def self.const_added(name)
                $res << name
              end
              FOO = 1
              BAR = 2
            end
            "##,
    );
}

#[test]
fn const_added_const_set() {
    run_test_with_prelude(
        r##"
            $res
            "##,
        r##"
            $res = []
            class C
              def self.const_added(name)
                $res << name
              end
            end
            C.const_set(:FOO, 1)
            "##,
    );
}

#[test]
fn define_method_hook() {
    run_test(
        r##"
            $res = []
            class C
              def self.method_added(name)
                $res << name
              end
              define_method(:foo) { 42 }
            end
            $res
            "##,
    );
}

#[test]
fn module_function_hook() {
    run_test_once(
        r##"
            $res = []
            module M
              def self.method_added(name)
                $res << [:method_added, name]
              end
              def self.singleton_method_added(name)
                $res << [:singleton_method_added, name]
              end
              def foo; end
              module_function :foo
            end
            $res
            "##,
    );
}

#[test]
fn module_function_on_inherited_method() {
    // #2351: an inherited method that is already private gets no
    // entry in the module; one that was public gets one, and with
    // it `method_added` before `singleton_method_added`.
    run_test_once(
        r##"
            $res = []
            module A; def f; end; module_function :f; end
            module B; include A; module_function :f; end
            module C; def g; end; private :g; end
            class D; include C; private :g; end
            module E; def h; end; end
            module F
              include E
              def self.method_added(name) = $res << [:method_added, name]
              def self.singleton_method_added(name) = $res << [:singleton_method_added, name]
              module_function :h
            end
            $res << B.private_instance_methods(false) << B.singleton_methods(false)
            $res << D.private_instance_methods(false)
            $res << F.private_instance_methods(false) << F.instance_method(:h).owner
            $res << F.h
            "##,
    );
}

#[test]
fn scope_const_with_do_block() {
    run_test_with_prelude(
        r##"
        baz Foo::BAR do end
        "##,
        r##"
        module Foo
          BAR = 42
        end
        def baz(x)
          [x, block_given?]
        end
        "##,
    );
    run_test_with_prelude(
        r##"
        baz Foo::BAR do 10 end
        "##,
        r##"
        module Foo
          BAR = 42
        end
        def baz(x)
          x + yield
        end
        "##,
    );
    run_test_with_prelude(
        r##"
        f A::B::C do end
        "##,
        r##"
        module A
          module B
            C = 99
          end
        end
        def f(x)
          [x, block_given?]
        end
        "##,
    );
    run_test(
        r##"
        module Foo
          def self.bar; yield; end
        end
        Foo::bar { 55 }
        "##,
    );
    run_test(
        r##"
        module Foo
          def self.Bar; yield; end
        end
        Foo::Bar { 77 }
        "##,
    );
}

#[test]
fn module_new2() {
    run_test(
        r##"
        m = Module.new
        m.class
        "##,
    );
    run_test(
        r##"
        m = Module.new
        m.is_a?(Module)
        "##,
    );
    run_test(
        r##"
        $res = []
        m = Module.new do |mod|
          $res << mod.class
          def self.foo; 42; end
        end
        $res << m.foo
        $res
        "##,
    );
    run_test(
        r##"
        m = Module.new
        m.module_eval do
          def hello; "hello"; end
        end
        c = Class.new
        c.include(m)
        c.new.hello
        "##,
    );
    run_test(
        r##"
        m = Module.new
        res = []
        res << m.is_a?(Module)
        res << m.class
        n = Module.new
        res << (m == n)
        res
        "##,
    );
    run_test(
        r##"
        m = Module.new do
          def foo; 42; end
        end
        Class.new { include m }.new.foo
        "##,
    );
    run_test(
        r##"
        m1 = Module.new do
          def foo; "m1"; end
        end
        m2 = Module.new do
          include m1
          def foo; super + "+m2"; end
        end
        Class.new { include m2 }.new.foo
        "##,
    );
}

#[test]
fn module_to_s() {
    run_tests(&["Integer.to_s", "String.to_s", "Module.to_s", "Class.to_s"]);
    run_test(
        r##"
        module Foo; end
        Foo.to_s
        "##,
    );
    run_test(
        r##"
        class Bar; end
        Bar.to_s
        "##,
    );
}

/// A singleton class appends a class or module attached to it
/// through `rb_inspect`, so the attached one's own `#inspect` is
/// what it shows — `rb_obj_as_string`'d when it answers no String,
/// its exception propagating — and anything else attached through
/// `rb_any_to_s`, whatever its `#inspect` says (#1518).
#[test]
fn singleton_class_to_s_inspects_what_it_is_attached_to() {
    run_test_once(
        r##"
        t = ->(&b) { begin; s = b.call; [s.sub(/0x\h+/, "X"), s.encoding.to_s]; rescue => e; [e.class, e.message]; end }
        res = []
        c = Class.new; def c.inspect = "Cあ"
        res << t.() { c.singleton_class.inspect }
        res << t.() { c.singleton_class.to_s }
        res << t.() { c.singleton_class.singleton_class.inspect }
        c = Module.new; def c.inspect = 42
        res << t.() { c.singleton_class.inspect }
        c = Class.new; def c.inspect = :sym
        res << t.() { c.singleton_class.inspect }
        c = Class.new; def c.inspect = nil
        res << t.() { c.singleton_class.inspect }
        c = Class.new; def c.inspect = "plain".encode("UTF-16LE")
        res << t.() { c.singleton_class.inspect }
        c = Class.new; def c.inspect = "Eé".encode("ISO-8859-1")
        res << t.() { c.singleton_class.inspect }
        c = Class.new; def c.inspect = "\xff".dup.force_encoding("UTF-8")
        res << t.() { c.singleton_class.inspect.bytes }
        c = Class.new; def c.inspect = "é".encode("CESU-8")
        res << t.() { c.singleton_class.inspect }
        c = Class.new; def c.inspect = raise("boom")
        res << t.() { c.singleton_class.inspect }
        o = Object.new; def o.inspect = "never"
        res << t.() { o.singleton_class.inspect }
        res << t.() { Comparable.singleton_class.inspect }
        res << t.() { Class.new.singleton_class.inspect }
        res
        "##,
    );
}

#[test]
fn public_instance_methods() {
    run_test(
        r#"
            class A
              def foo; end
              def bar; end
              private
              def baz; end
            end
            A.public_instance_methods(false).sort
            "#,
    );
    run_test(
        r#"
            class B
              def x; end
            end
            class C < B
              def y; end
            end
            C.public_instance_methods(false).sort
            "#,
    );
    run_test(
        r#"
            class D
              def m1; end
            end
            class E < D
              def m2; end
            end
            (E.public_instance_methods(true) & [:m1, :m2]).sort
            "#,
    );
}

#[test]
fn class_variable_get_set() {
    run_test(
        r#"
            class Foo
              @@x = 42
              def self.get_x; class_variable_get(:@@x); end
            end
            Foo.get_x
            "#,
    );
    run_test(
        r#"
            class Bar
              class_variable_set(:@@val, "hello")
              class_variable_get(:@@val)
            end
            "#,
    );
    run_test(
        r#"
            class A
              @@shared = 10
            end
            class B < A
              def self.read; class_variable_get(:@@shared); end
            end
            B.read
            "#,
    );
    run_test(
        r#"
            class C
              class_variable_set(:@@a, 1)
              class_variable_set(:@@a, 2)
              class_variable_get(:@@a)
            end
            "#,
    );
    run_test_error(
        r#"
            class D; end
            D.class_variable_get(:@@missing)
            "#,
    );
}

#[test]
fn class_variable_set_updates_ancestor() {
    // `class_variable_set` on a subclass updates the class variable
    // defined on an ancestor rather than shadowing a fresh copy — a
    // shadow would make a later `class_variable_get` raise "class
    // variable … is overtaken". The variable stays undefined on the
    // superclass above the definer.
    run_test(
        r#"
            a = Class.new
            b = Class.new(a)
            c = Class.new(b)
            b.class_variable_set(:@@cv, :value)
            c.class_variable_set(:@@cv, :next)
            [
              b.class_variable_get(:@@cv),
              c.class_variable_get(:@@cv),
              (a.class_variable_get(:@@cv) rescue :nameerror),
            ]
            "#,
    );
    // A fresh receiver with no ancestor definition defines it on itself.
    run_test(
        r#"
            c = Class.new
            c.class_variable_set(:@@x, 1)
            c.class_variable_set(:@@x, 2)
            c.class_variable_get(:@@x)
            "#,
    );
}

#[test]
fn public_class_method() {
    run_test(
        r#"
            module Foo
                def self.bar; 42; end
                private_class_method :bar
                public_class_method :bar
            end
            Foo.bar
            "#,
    );
}

// ----- attr_*/attr/alias_method/const_*/class_variable_* coercion paths -----

#[test]
fn attr_accessor_coerces_via_to_str() {
    // A non-Symbol/non-String name with a `#to_str` returning a String is
    // installed as the accessor name. Reading and writing both work.
    run_test(
        r#"
            o = Object.new
            def o.to_str; "value"; end
            c = Class.new { attr_accessor o }
            i = c.new
            i.value = 42
            [i.value, i.respond_to?(:value), i.respond_to?(:value=)]
            "#,
    );
}

#[test]
fn attr_to_str_returning_non_string_raises() {
    // `#to_str` returning a non-String value -> TypeError, matching CRuby.
    run_test_error(
        r#"
            o = Object.new
            def o.to_str; 123; end
            Class.new { attr_reader o }
            "#,
    );
}

#[test]
fn attr_no_to_str_raises() {
    // No `#to_str` at all -> TypeError.
    run_test_error(
        r#"
            Class.new { attr_writer Object.new }
            "#,
    );
}

#[test]
fn alias_method_frozen_raises() {
    // `mod.freeze; mod.alias_method(...)` raises FrozenError before
    // installing the alias.
    run_test(
        r#"
            c = Class.new do
              def foo; :foo; end
            end
            c.freeze
            begin
              c.send(:alias_method, :bar, :foo)
              :no_error
            rescue FrozenError
              :ok
            end
            "#,
    );
}

#[test]
fn alias_undef_keyword_on_immediate_raises() {
    // The `alias` / `undef` keywords inside `instance_eval` target the
    // receiver's singleton class. An immediate (Integer / Symbol) cannot
    // own a singleton class, so it must raise `TypeError` — matching
    // `def` and CRuby.
    run_test(r#"begin; 1.instance_eval { alias :foo :to_s }; :no; rescue TypeError; :te; end"#);
    run_test(r#"begin; :sym.instance_eval { alias :foo :to_s }; :no; rescue TypeError; :te; end"#);
    run_test(r#"begin; 1.instance_eval { undef to_s }; :no; rescue TypeError; :te; end"#);
    // A String instance *can* own a singleton class, so `alias` there
    // succeeds and defines the alias only on that object.
    run_test(
        r#"
            s = "abc"
            s.instance_eval { alias my_len length }
            [s.my_len, "other".respond_to?(:my_len)]
            "#,
    );
    // The `alias` keyword in a `class_eval` block and a class body still
    // targets the class itself.
    run_test(
        r#"
            c = Class.new { def orig; 5; end }
            c.class_eval { alias al orig }
            c.new.al
            "#,
    );
}

#[test]
fn alias_method_keeps_special_methods_private() {
    // Aliasing TO a special method name (`initialize`, `initialize_copy`,
    // `initialize_clone`, `initialize_dup`, `respond_to_missing?`) forces
    // the alias to be private regardless of the source method's
    // visibility — the spec exercises this for `alias_method`.
    run_test(
        r#"
            c = Class.new do
              def public_one; :one; end
            end
            c.send(:alias_method, :initialize, :public_one)
            c.send(:alias_method, :initialize_copy, :public_one)
            c.send(:alias_method, :initialize_clone, :public_one)
            c.send(:alias_method, :initialize_dup, :public_one)
            c.send(:alias_method, :respond_to_missing?, :public_one)
            [
              c.private_instance_methods(false).include?(:initialize),
              c.private_instance_methods(false).include?(:initialize_copy),
              c.private_instance_methods(false).include?(:initialize_clone),
              c.private_instance_methods(false).include?(:initialize_dup),
              c.private_instance_methods(false).include?(:respond_to_missing?),
            ]
            "#,
    );
}

#[test]
fn alias_method_coerces_via_to_str() {
    run_test(
        r#"
            o = Object.new
            def o.to_str; "alias_target"; end
            n = Object.new
            def n.to_str; "alias_new"; end
            c = Class.new do
              def alias_target; :hit; end
            end
            c.send(:alias_method, n, o)
            c.new.alias_new
            "#,
    );
}

#[test]
fn const_set_validates_name() {
    // Names not starting with an uppercase ASCII letter raise NameError,
    // matching CRuby. Tests cover lowercase, leading `_`, leading `@`,
    // and bare `!`.
    run_test_error(r#"Class.new.const_set("name", 1)"#);
    run_test_error(r#"Class.new.const_set("_X", 1)"#);
    run_test_error(r#"Class.new.const_set("@Name", 1)"#);
    run_test_error(r#"Class.new.const_set("!Name", 1)"#);
}

#[test]
fn const_set_frozen_raises() {
    run_test(
        r#"
            m = Module.new
            m.freeze
            begin
              m.const_set(:Foo, 1)
              :no_error
            rescue FrozenError
              :ok
            end
            "#,
    );
}

#[test]
fn const_defined_validates_name() {
    run_test_error(r#"Module.new.const_defined?("lower")"#);
    run_test_error(r#"Module.new.const_defined?("_X")"#);
}

#[test]
fn const_defined_scoped_path() {
    // String path "A::B::C" walks scopes; leading "::" rebinds to
    // toplevel.
    run_test_with_prelude(
        r#"
            [
              M.const_defined?("N::CONST"),
              Object.const_defined?("M::N::CONST"),
              M.const_defined?("::M"),
            ]
            "#,
        r#"
            module M; class N; CONST = 1; end; end
            "#,
    );
}

#[test]
fn const_defined_symbol_with_scope_separator_raises() {
    // A `::`-containing Symbol is NameError (Symbols are bare names).
    run_test_error(
        r#"
            class A; CONST = 1; end
            A.const_defined?(:"A::CONST")
            "#,
    );
}

#[test]
fn const_get_scoped_path_resolves() {
    let prelude = r#"
            module M; class N; CONST = 99; end; end
            "#;
    run_test_with_prelude(r#"M.const_get("N::CONST")"#, prelude);
    run_test_with_prelude(r#"Object.const_get("M::N::CONST")"#, prelude);
    run_test_with_prelude(r#"M.const_get("::M::N::CONST")"#, prelude);
}

#[test]
fn class_variable_set_validates_name() {
    // Class variable names must start with `@@`. Anything else raises
    // NameError.
    run_test_error(r#"Class.new.class_variable_set(:plain, 1)"#);
    run_test_error(r#"Class.new.class_variable_set(:@only_one_at, 1)"#);
    run_test_error(r#"Class.new.class_variable_set(:@@, 1)"#);
}

#[test]
fn class_variable_set_frozen_raises() {
    run_test(
        r#"
            c = Class.new
            c.freeze
            begin
              c.class_variable_set(:@@x, 1)
              :no_error
            rescue FrozenError
              :ok
            end
            "#,
    );
}

#[test]
fn module_function_returns_input_arg() {
    // `module_function(:foo)` returns `:foo`; `module_function(:a, :b)`
    // returns `[:a, :b]`. Single-arg returns the original Symbol/String
    // unchanged (CRuby preserves the caller-supplied form).
    run_test(
        r#"
            m = Module.new do
              def a; end
              def b; end
            end
            r1 = m.send(:module_function, :a)
            r2 = m.send(:module_function, :a, :b)
            [r1, r2]
            "#,
    );
}

#[test]
fn module_function_makes_instance_methods_private() {
    // After `module_function :foo`, `:foo` is callable as a module
    // function (`M.foo`) AND its instance-method side is private (so
    // including `M` exposes `:foo` only via `send`).
    run_test(
        r#"
            m = Module.new do
              def hi; "hello"; end
              module_function :hi
            end
            o = Object.new
            o.extend(m)
            [
              m.respond_to?(:hi),
              m.private_instance_methods.include?(:hi),
              o.respond_to?(:hi),
              o.send(:hi),
            ]
            "#,
    );
}

// ----- NameError#name -----

#[test]
fn name_error_name_attribute() {
    // `NameError.new(msg, name)` records `name` as the exception's
    // `#name` attribute, so `rescue NameError => e; e.name` returns
    // the missing-name Symbol that the raiser supplied.
    run_test(
        r#"
            e = NameError.new("test message", :missing_constant)
            [e.name, e.message]
            "#,
    );
    // Default `Module#const_missing` (and `Module#const_get`'s
    // fallback through it) sets `e.name` to the missing constant
    // symbol. Round-trips through `rescue` correctly even though
    // monoruby's `raise ex_obj` rebuilds the MonorubyErr.
    run_test(
        r#"
            class CGetMissingNameErr; end
            begin
              CGetMissingNameErr.const_get(:NOPE)
            rescue NameError => e
              e.name
            end
            "#,
    );
    // `Module#instance_method` on a missing method also sets `name`.
    run_test(
        r#"
            begin
              Object.instance_method(:utterly_undefined_method_name)
            rescue NameError => e
              e.name
            end
            "#,
    );
}

#[test]
fn name_error_name_default_nil() {
    // No-arg / default `NameError.new` leaves `#name` as `nil`.
    run_test(
        r#"
            [
              NameError.new.name,
              NameError.new("just a message").name,
            ]
            "#,
    );
}

// ----- Module#nesting -----

#[test]
fn module_nesting_lexical_chain() {
    // Lexically nested `module`/`class` definitions push entries on
    // `Module.nesting`, in inside-out order.
    run_test(
        r#"
            module ModNestOuter
              module ModNestMiddle
                class ModNestInner
                  $nesting = Module.nesting
                end
              end
            end
            $nesting
            "#,
    );
}

#[test]
fn module_nesting_top_level_empty() {
    // At the top level, `Module.nesting` is empty.
    run_test(r#"Module.nesting"#);
}

// ----- Module#attr -----

#[test]
fn module_attr_legacy_reader_only() {
    // `attr :foo` (single Symbol) creates a reader, no writer.
    run_test(
        r#"
            c = Class.new { attr :foo }
            i = c.new
            i.instance_variable_set(:@foo, 42)
            [
              i.respond_to?(:foo),
              i.respond_to?(:foo=),
              i.foo,
            ]
            "#,
    );
}

#[test]
fn module_attr_legacy_with_true_creates_writer() {
    // `attr :foo, true` creates BOTH reader and writer (the Ruby
    // 1.x compatibility form).
    run_test(
        r#"
            c = Class.new { attr :foo, true }
            i = c.new
            i.foo = 7
            [i.respond_to?(:foo), i.respond_to?(:foo=), i.foo]
            "#,
    );
}

#[test]
fn module_attr_returns_symbol_array() {
    run_test(
        r#"
            c = Class.new { attr :a, :b }
            c.instance_methods(false).sort
            "#,
    );
}

#[test]
fn module_attr_invalid_name_raises() {
    // A non-Symbol/non-String/non-#to_str arg raises TypeError.
    run_test_error(r#"Class.new { attr 123 }"#);
    run_test_error(r#"Class.new { attr Object.new }"#);
}

// ----- Module#autoload? -----

#[test]
fn module_autoload_query_returns_path_or_nil() {
    // `autoload?` returns the registered path while the constant is
    // pending, `nil` once it's loaded (or never registered).
    run_test(
        r#"
            m = Module.new do
              autoload :Foo, "/no/such/path"
            end
            [m.autoload?(:Foo), m.autoload?(:Bar)]
            "#,
    );
}

#[test]
fn module_autoload_query_string_name() {
    // `autoload?` accepts a String name as well as a Symbol.
    run_test(
        r#"
            m = Module.new { autoload :X, "/p" }
            [m.autoload?("X"), m.autoload?("Y")]
            "#,
    );
}

#[test]
fn module_autoload_on_frozen_module_raises_frozen_error() {
    // `Module#autoload` must raise `FrozenError` *before* recording
    // any state when the receiver is frozen. The constant must NOT
    // appear in `Module#constants` afterwards.
    run_test(
        r#"
            m = Module.new
            m.freeze
            ok = false
            begin
              m.autoload :Foo, "/dev/null"
            rescue FrozenError
              ok = true
            end
            [ok, m.constants.include?(:Foo)]
            "#,
    );
}

#[test]
fn module_autoload_on_currently_loading_file_is_noop() {
    // Registering `autoload :Foo, __FILE__` from inside the file
    // currently being executed by `require` is a no-op (the file
    // is treated as already loaded). `autoload?` returns nil.
    run_test_once(
        r#"
            body = "module SelfRegister; end\nSelfRegister.autoload(:Foo, __FILE__)\n$autoload_self_register_result = SelfRegister.autoload?(:Foo)\n"
            File.write('/tmp/monoruby_autoload_self_register.rb', body)
            require '/tmp/monoruby_autoload_self_register.rb'
            $autoload_self_register_result
            "#,
    );
}

#[test]
fn module_autoload_state_consumed_after_direct_require() {
    // When the file registered for an autoload is loaded directly
    // via `require`, the autoload entry is "consumed": its name
    // remains in `Module#constants(false)` but `const_defined?`
    // returns `false` and `autoload?` returns `nil`.
    run_test_once(
        r##"
            File.write('/tmp/monoruby_autoload_no_const.rb', "# defines nothing")
            module ConsumedHost
              autoload :NoSuchConst, '/tmp/monoruby_autoload_no_const.rb'
            end
            require '/tmp/monoruby_autoload_no_const.rb'
            [
              ConsumedHost.constants(false).include?(:NoSuchConst),
              ConsumedHost.const_defined?(:NoSuchConst),
              ConsumedHost.autoload?(:NoSuchConst),
            ]
            "##,
    );
}

#[test]
fn module_loaded_features_replace_resyncs_require() {
    // Mutating `$LOADED_FEATURES` from Ruby (here via `replace`)
    // propagates to the require-tracking layer, so a subsequent
    // `require` of the same file actually re-executes the body.
    run_test_once(
        r#"
            File.write('/tmp/monoruby_resync.rb', "$resync_counter = ($resync_counter || 0) + 1")
            $resync_counter = 0
            require '/tmp/monoruby_resync.rb'
            first = $resync_counter
            $LOADED_FEATURES.replace($LOADED_FEATURES - ['/tmp/monoruby_resync.rb'])
            require '/tmp/monoruby_resync.rb'
            [first, $resync_counter]
            "#,
    );
}

// ----- Module#class_exec -----

#[test]
fn class_exec_defines_methods_on_receiver() {
    // The block runs with `self` set to the receiver class, so
    // `def`s inside become instance methods of the receiver.
    run_test(
        r#"
            c = Class.new
            c.class_exec do
              def hello
                "hello"
              end
            end
            c.new.hello
            "#,
    );
}

#[test]
fn class_exec_passes_args_to_block() {
    // Positional args to `class_exec` are forwarded to the block.
    run_test(
        r#"
            c = Class.new
            captured = nil
            c.class_exec(1, 2, 3) { |*args| captured = args }
            captured
            "#,
    );
}

#[test]
fn class_exec_self_is_receiver() {
    // Inside the block, `self` is the receiver — `self.name`,
    // `define_method`, etc. all act on the class.
    run_test(
        r#"
            c = Class.new
            c.class_exec do
              define_method(:answer) { 42 }
            end
            c.new.answer
            "#,
    );
}

// ----- Module#const_source_location -----

#[test]
fn const_source_location_records_file_and_line() {
    // Basic shape: returns `[file, line]` for an ordinary
    // user-defined constant.
    run_test_with_prelude(
        r#"
            loc = CSrcLocBasic.const_source_location(:MY_CONST)
            [loc.is_a?(Array), loc.size, loc[1].is_a?(Integer)]
            "#,
        r#"
            class CSrcLocBasic
              MY_CONST = 1
            end
            "#,
    );
}

#[test]
fn const_source_location_unknown_returns_nil() {
    // CRuby returns `nil` for an undefined constant (no NameError).
    run_test(
        r#"
            class CSrcLocMissing; end
            CSrcLocMissing.const_source_location(:NOPE)
            "#,
    );
}

#[test]
fn const_source_location_builtin_returns_empty_array() {
    // For a constant defined in C/Rust (e.g. `Object::String`),
    // CRuby returns `[]` to signal "exists but has no Ruby
    // source". Only an undefined constant returns `nil`.
    run_test(r#"Object.const_source_location(:String)"#);
}

#[test]
fn const_source_location_via_const_set() {
    // `Module#const_set` records the call-site so
    // `const_source_location` later returns `[__FILE__, line]` of
    // the `const_set` call.
    run_test(
        r#"
            mod = Module.new
            mod.const_set(:MyConst, 1)
            loc = mod.const_source_location(:MyConst)
            [loc.is_a?(Array), loc.size == 2, loc[1].is_a?(Integer)]
            "#,
    );
}

#[test]
fn const_source_location_scoped_path() {
    // `"A::B"` and `"::A::B"` qualified paths resolve and report
    // the inner constant's recorded location. Rejects malformed
    // paths with NameError.
    run_test_with_prelude(
        r#"
            loc = CSrcLocScopeOuter.const_source_location("Inner::INNER_CONST")
            [loc.is_a?(Array), loc.size == 2]
            "#,
        r#"
            class CSrcLocScopeOuter
              class Inner
                INNER_CONST = 42
              end
            end
            "#,
    );
}

#[test]
fn const_source_location_invalid_name_raises() {
    run_test_error(r#"Module.new.const_source_location("lower")"#);
    run_test_error(r#"Module.new.const_source_location(:"A::B")"#);
    run_test_error(r#"Module.new.const_source_location(123)"#);
}

// ----- Module#protected_instance_methods -----

#[test]
fn protected_instance_methods_lists_only_protected() {
    run_test(
        r#"
            c = Class.new do
              def pub; end
              protected
              def pro1; end
              def pro2; end
              private
              def pri; end
            end
            c.protected_instance_methods(false).sort
            "#,
    );
}

#[test]
fn protected_instance_methods_inherits_by_default() {
    // The inherit flag defaults to `true`. With `false`, only the
    // immediate class is queried.
    run_test(
        r#"
            parent = Class.new do
              protected; def parent_pro; end
            end
            child = Class.new(parent) do
              protected; def child_pro; end
            end
            [
              child.protected_instance_methods.include?(:parent_pro),
              child.protected_instance_methods(false).include?(:parent_pro),
              child.protected_instance_methods(false).include?(:child_pro),
            ]
            "#,
    );
}

// ----- Module#class_variable_defined? -----

#[test]
fn class_variable_defined_basic() {
    // Use `class_variable_set` to seed the var so the test body
    // doesn't need a `class … @@x = 1 … end` form (CRuby rejects
    // bare `@@x =` inside a `Class.new do … end` block as toplevel
    // class-var access).
    run_test(
        r#"
            c = Class.new
            c.class_variable_set(:@@x, 1)
            [
              c.class_variable_defined?(:@@x),
              c.class_variable_defined?(:@@y),
              c.class_variable_defined?("@@x"),
            ]
            "#,
    );
}

#[test]
fn class_variable_defined_invalid_name_raises() {
    // Names not starting with `@@` raise NameError.
    run_test_error(r#"Class.new.class_variable_defined?(:foo)"#);
    run_test_error(r#"Class.new.class_variable_defined?(:@only_one_at)"#);
}

// ----- Module#remove_class_variable -----

#[test]
fn remove_class_variable_returns_old_value() {
    // Returns the value that was bound, then the var is gone.
    run_test(
        r#"
            c = Class.new
            c.class_variable_set(:@@x, 99)
            [
              c.remove_class_variable(:@@x),
              c.class_variable_defined?(:@@x),
            ]
            "#,
    );
}

#[test]
fn remove_class_variable_missing_raises() {
    // Removing a non-existent class variable raises NameError.
    run_test_error(
        r#"
            Class.new.remove_class_variable(:@@nope)
            "#,
    );
}

// ----- Module#class_variables -----

#[test]
fn class_variables_basic() {
    run_test(
        r#"
            c = Class.new
            c.class_variable_set(:@@a, 1)
            c.class_variable_set(:@@b, 2)
            c.class_variables.sort
            "#,
    );
}

#[test]
fn class_variables_includes_inherited_by_default() {
    // The default inherit flag `true` walks the superclass chain.
    run_test(
        r#"
            parent = Class.new
            parent.class_variable_set(:@@inherited, 1)
            child = Class.new(parent)
            child.class_variable_set(:@@own, 2)
            [
              child.class_variables.sort,
              child.class_variables(false).sort,
            ]
            "#,
    );
}

// ----- Module#included_modules -----

#[test]
fn included_modules_basic() {
    // The receiver itself is *not* listed; included modules are.
    run_test(
        r#"
            m1 = Module.new
            m2 = Module.new
            c = Class.new do
              include m1
              include m2
            end
            inc = c.included_modules
            [inc.include?(m1), inc.include?(m2), inc.include?(c)]
            "#,
    );
}

#[test]
fn included_modules_empty_for_fresh_module() {
    // `Module.new.included_modules == []` — a Module with nothing
    // mixed in has no included modules (it isn't its own).
    run_test(r#"Module.new.included_modules"#);
}

// ----- Module#public_constant -----

#[test]
fn public_constant_unhides_private_constant() {
    // `private_constant` followed by `public_constant` restores
    // qualified access (`C::FOO`). Use `const_set` instead of a bare
    // `FOO = 1` literal so the constant lands on the new class
    // itself rather than the enclosing lexical scope.
    run_test(
        r#"
            c = Class.new
            c.const_set(:FOO, 1)
            c.send(:private_constant, :FOO)
            c.send(:public_constant, :FOO)
            c::FOO
            "#,
    );
}

#[test]
fn public_constant_unknown_constant_raises() {
    // Calling on an undefined name raises NameError.
    run_test_error(
        r#"
            Class.new.send(:public_constant, :NOPE)
            "#,
    );
}

// ----- refinements -----

#[test]
fn refine_builds_a_refinement() {
    // `refine` returns a Refinement that knows its target, and the
    // refined class itself is untouched.
    run_test(
        r#"
            m = Module.new do
              refine String do
                def shout; upcase; end
              end
            end
            r = m.refinements[0]
            [r.class.to_s,
             r.target.to_s,
             r.instance_methods(false),
             m.refinements.size,
             String.instance_methods(false).include?(:shout)]
            "#,
    );
}

#[test]
fn refine_is_idempotent_per_refined_class() {
    // Two `refine` blocks for the same class extend one refinement.
    run_test(
        r#"
            m = Module.new do
              refine(String) { def a; end }
              refine(String) { def b; end }
              refine(Array)  { def c; end }
            end
            [m.refinements.size,
             m.refinements.map { |r| r.target.to_s }.sort,
             m.refinements.find { |r| r.target == String }.instance_methods(false).sort]
            "#,
    );
}

#[test]
fn refinement_is_not_a_mixin() {
    // A Refinement is a Module, but it cannot be included, prepended
    // or extended with, and it defines none of the hooks that would
    // let it be.
    run_test(
        r#"
            r = Module.new { refine(String) { } }.refinements[0]
            out = []
            out << Refinement.private_instance_methods(true).include?(:append_features)
            out << Refinement.private_instance_methods(true).include?(:prepend_features)
            out << Refinement.private_instance_methods(true).include?(:extend_object)
            [[:include, -> { Class.new.include(r) }],
             [:extend,  -> { Object.new.extend(r) }],
             [:r_include, -> { r.include(Module.new) }],
             [:r_prepend, -> { r.prepend(Module.new) }]].each do |name, blk|
              begin
                blk.call
                out << [name, :no_raise]
              rescue TypeError
                out << [name, :TypeError]
              end
            end
            out
            "#,
    );
}

#[test]
fn used_refinements_follows_the_scope() {
    // `Module.used_refinements` / `used_modules` report the *caller's*
    // scope, so they are empty outside the `using`. Single-shot: the
    // block runs `using` on a fresh module, which the per-iseq cell
    // would accumulate across `run_test`'s 25 repeats (see
    // `ISeqInfo::refinements`).
    run_test_once(
        r#"
            m = Module.new { refine(String) { def z; end } }
            inner = nil
            Module.new do
              using m
              inner = [Module.used_refinements.size, Module.used_modules.size]
            end
            [inner, Module.used_refinements, Module.used_modules]
            "#,
    );
}

#[test]
fn using_activates_from_that_point_in_the_scope() {
    // Activation is a runtime event at a lexical position: the same
    // call resolves differently before and after it.
    run_test_once(
        r#"
            module UsingA
              refine(String) { def tag; "A"; end }
            end
            out = []
            out << ("x".tag rescue "-")
            using UsingA
            out << ("x".tag rescue "-")
            out
            "#,
    );
}

#[test]
fn a_def_snapshots_but_a_block_reads_through() {
    // A method defined before the `using` never sees it; a block
    // created before it does, because the block resolves through its
    // lexical parent at call time.
    run_test_once(
        r#"
            module SnapA
              refine(String) { def tag;  "A"; end }
            end
            module SnapB
              refine(String) { def tag2; "B"; end }
            end
            chk = -> { [ ("x".tag rescue "-"), ("x".tag2 rescue "-") ] }
            def snap0; [ ("x".tag rescue "-"), ("x".tag2 rescue "-") ]; end
            using SnapA
            def snap1; [ ("x".tag rescue "-"), ("x".tag2 rescue "-") ]; end
            using SnapB
            def snap2; [ ("x".tag rescue "-"), ("x".tag2 rescue "-") ]; end
            [chk.call, snap0, snap1, snap2]
            "#,
    );
}

#[test]
fn refinement_does_not_escape_its_scope() {
    // The refined method is invisible outside the activating scope,
    // and the refined class itself never gains it.
    run_test_once(
        r#"
            module EscA
              refine(String) { def only_here; :yes; end }
            end
            inner = Module.new do
              using EscA
              def self.run; "x".only_here; end
            end
            [inner.run,
             ("x".only_here rescue $!.class.to_s),
             String.instance_methods(false).include?(:only_here)]
            "#,
    );
}

/// A refinement of a basic operation has to reach both tiers. Both the
/// VM's assembly and the JIT answer `Integer#+` without a lookup, so
/// `refine` has to invalidate that fast path the same way a redefinition
/// does; the dispatch it falls back to is already refinement-aware.
/// #1066.
#[test]
fn refinement_of_a_basic_operation_is_honored() {
    run_test_once(
        r#"
            module BopPlus
              refine(Integer) { def +(o); 42; end }
            end
            inner = Module.new do
              using BopPlus
              def self.direct; 1 + 1; end
              def self.viajit(a, b); a + b; end
            end
            i = 0
            while i < 200      # past the JIT thresholds
              inner.viajit(1, 1)
              i = i.succ
            end
            [inner.direct, inner.viajit(1, 1), 1 + 1]
            "#,
    );
}

/// A refinement of a basic operation binds lexically like any other, so
/// a scope that never activated it keeps the builtin. That is also what
/// lets the JIT keep its inline path there: `assume_basic_op` asks the
/// compiling scope's set rather than a global flag, so `refine`-ing an
/// operator costs nothing outside the scopes that `using` it.
#[test]
fn refinement_of_a_basic_operation_does_not_escape_its_scope() {
    run_test_once(
        r#"
            module BopScoped
              refine(Integer) { def +(o); 42; end }
            end
            inner = Module.new do
              using BopScoped
              def self.run; 1 + 1; end
            end
            def outside(a, b); a + b; end
            i = 0
            while i < 200      # past the JIT thresholds, unrefined scope
              outside(1, 1)
              i = i.succ
            end
            [inner.run, outside(1, 1), 1 + 1]
            "#,
    );
}

/// The library's own arithmetic is not the user's scope. monoruby writes
/// `Array#map` and friends in Ruby, where CRuby uses C — and a C frame
/// carries no cref, so a refinement of `Integer#+` must not reach the
/// `i += 1` those bodies loop on. Before the fix `map` ended after one
/// iteration.
#[test]
fn refinement_of_a_basic_operation_does_not_leak_into_ruby_builtins() {
    run_test_once(
        r#"
            module BopLeak
              refine(Integer) { def +(o); 42; end }
            end
            inner = Module.new do
              using BopLeak
              def self.run
                [[1, 2, 3].map { |x| x * 2 }, (1..3).sum, [1, 2, 3].sum, 1 + 1]
              end
            end
            inner.run
            "#,
    );
}

/// The same boundary for a protocol dispatch: interpolation runs in the
/// user's own iseq and sees the refinement, while `Array#join` reaching
/// for `to_s` from inside the library does not. CRuby draws the line in
/// exactly this place because `join` is C.
#[test]
fn refinement_stops_at_the_ruby_implemented_builtin_boundary() {
    run_test_once(
        r##"
            module BopToS
              refine(Integer) { def to_s; "REFINED"; end }
            end
            inner = Module.new do
              using BopToS
              def self.run; ["#{1}", [1].join, [1].to_s, 1.to_s]; end
            end
            inner.run
            "##,
    );
}

#[test]
fn using_gathers_refinements_of_ancestors() {
    // `using M` activates what M's *included* modules refine too.
    run_test_once(
        r#"
            module AncInner
              refine(Integer) { def wrap; "<#{to_s}>"; end }
            end
            module AncOuter
              include AncInner
              refine(String) { def wrap; "'" + self + "'"; end }
            end
            Module.new do
              using AncOuter
              def self.run; [1.wrap, "x".wrap]; end
            end.run
            "#,
    );
}

#[test]
fn sibling_refinements_see_each_other() {
    // All the refinements defined in *one* module are visible from
    // each other's method bodies, including a sibling defined after
    // the body that calls into it.
    run_test_once(
        r#"
            module Json
              refine(Integer) { def fmt; to_s; end }
              refine(Array)   { def fmt; "[" + map { |i| i.fmt }.join(",") + "]"; end }
              refine(Hash)    { def fmt; "{" + map { |k, v| k.fmt + ":" + v.fmt }.join(",") + "}"; end }
            end
            Module.new do
              using Json
              def self.run; [{1 => 2}, {3 => 4}].fmt; end
            end.run
            "#,
    );
}

#[test]
fn using_is_rejected_where_it_is_illegal() {
    // `Module#using` is out in a method body, `main.using` anywhere
    // but the top level.
    run_test_once(
        r#"
            OUT = []
            MAIN = self
            m = Module.new do
              def self.f; using Module.new; end
            end
            begin; m.f; rescue RuntimeError => e; OUT << e.message; end
            module UsingPos
              begin
                MAIN.send(:using, Module.new)
                OUT << :no_raise
              rescue RuntimeError => e
                OUT << e.message
              end
            end
            OUT
            "#,
    );
}

#[test]
fn refined_call_sites_survive_jit_compilation() {
    // `run_test` repeats enough to compile: the refined call has to
    // resolve the same way once it is machine code, and two scopes
    // with different sets must not share an answer. The third class
    // activates nothing and must still see the unrefined world.
    run_test(
        r#"
            module JitR1
              refine(String) { def kind; "R1"; end }
            end
            module JitR2
              refine(String) { def kind; "R2"; end }
            end
            class JitA
              using JitR1
              def run(n); r = nil; n.times { r = "x".kind }; r; end
            end
            class JitB
              using JitR2
              def run(n); r = nil; n.times { r = "x".kind }; r; end
            end
            class JitC
              def run(n); r = nil; n.times { r = ("x".kind rescue "none") }; r; end
            end
            [JitA.new.run(30), JitB.new.run(30), JitC.new.run(30)]
            "#,
    );
}

#[test]
fn redefining_the_refined_class_reaches_compiled_code() {
    // Reopening the refined class after the body is compiled must
    // not disturb the refinement, and must be visible outside it.
    run_test_once(
        r#"
            module JitR3
              refine(String) { def shout; upcase + "!"; end }
            end
            class JitHot
              using JitR3
              def run(n); r = nil; n.times { r = "hi".shout }; r; end
            end
            before = JitHot.new.run(300)
            class String
              def shout; "GLOBAL"; end
            end
            [before, JitHot.new.run(300), "hi".shout]
            "#,
    );
}

#[test]
fn reflection_honours_the_callers_refinements() {
    // Ruby 4.0 has `send`, `respond_to?`, `Object#method`,
    // `instance_method`, blocks and `eval` all resolve through the
    // activated refinement.
    run_test_once(
        r#"
            module RefR
              refine String do
                def foo; "refined"; end
              end
            end
            class RefC
              using RefR
              def direct      = "x".foo
              def via_send    = "x".send(:foo)
              def via_respond = "x".respond_to?(:foo)
              def via_method  = "x".method(:foo).call
              def via_unbound = String.instance_method(:foo).bind("x").call
              def in_block    = [1].map { "x".foo }.first
              def in_eval     = eval('"x".foo')
            end
            c = RefC.new
            [c.direct, c.via_send, c.via_respond, c.via_method,
             c.via_unbound, c.in_block, c.in_eval,
             ("x".foo rescue $!.class.to_s),
             "x".respond_to?(:foo)]
            "#,
    );
}

#[test]
fn implicit_protocol_dispatch_honours_refinements() {
    // String interpolation's `#to_s`, `Symbol#to_proc` and the
    // `&obj` coercion's `#to_proc` all dispatch from inside
    // monoruby's own Ruby-level core library; the scope that counts
    // is still the user's.
    run_test_once(
        r##"
            module ProtoR
              refine Integer do
                def to_s; "<" + (self + 0).abs.inspect + ">"; end
              end
              refine String do
                def to_proc; ->(*) { "coerced" }; end
              end
            end
            Module.new do
              using ProtoR
              def self.run
                ["#{7}", [1, 2].map(&:to_s), ["a"].map(&"anything")]
              end
            end.run
            "##,
    );
}

#[test]
fn alias_inside_a_refinement_names_the_refined_class() {
    // `alias new old` in a refine block resolves `old` on the class
    // being refined; the alias exists only under the refinement.
    run_test_once(
        r#"
            r = Module.new do
              refine Array do
                alias_method :orig_count, :count
              end
            end
            inner = Module.new do
              using r
              def self.run; [1, 2].orig_count; end
            end
            [inner.run, ([1, 2].orig_count rescue $!.class.to_s)]
            "#,
    );
}

#[test]
fn refinement_import_methods_argument_checks() {
    // Nothing is imported unless every argument is a Ruby module.
    run_test(
        r#"
            src = Module.new { def imported; :imported; end }
            out = []
            Module.new do
              refine String do
                begin
                  import_methods src, Integer
                rescue TypeError
                  out << :TypeError
                end
                out << instance_methods(false)
                begin
                  import_methods src, Kernel
                rescue ArgumentError
                  out << :ArgumentError
                end
                import_methods src
                out << instance_methods(false)
              end
            end
            out
            "#,
    );
}

#[test]
fn refinement_import_methods_requires_def_defined_bodies() {
    // CRuby's check is on the method-entry TYPE, not on where the body
    // ultimately came from: an `alias` entry (either form) and a
    // visibility re-declaration of an inherited method raise even
    // though the body they lead to is plain Ruby, while
    // `define_method(name, method_obj)` re-registers the original
    // ISEQ and imports. `define_method` with a block, accessors and
    // native methods raise. Each rejecting module carries ONLY the
    // offending entry — a raise mid-module leaves earlier entries of
    // that module imported in CRuby, and this must not depend on
    // method-table iteration order.
    run_test(
        r#"
            probe = lambda do |src|
              begin
                Module.new { refine(String) { import_methods src } }
                :imported
              rescue ArgumentError => e
                # The message names the module by its inspect (an address
                # for anonymous modules); keep only the stable tail.
                "ArgumentError: ##{e.message.split('#').last}"
              end
            end
            base = Module.new { def rm; 1; end }
            [
              probe.call(Module.new { def ok; 1; end }),
              probe.call(Module.new { include base; private :rm }),
              probe.call(Module.new { define_method(:dm) { 1 } }),
              probe.call(Module.new { define_method(:dm2, base.instance_method(:rm)) }),
              probe.call(Module.new { attr_reader :foo }),
              probe.call(Module.new { def s; 1; end; alias_method :am, :s }.tap { |m| m.send(:remove_method, :s) }),
              probe.call(Module.new { def s; 1; end; alias kw s }.tap { |m| m.send(:remove_method, :s) }),
            ]
            "#,
    );
    // Math's methods are native in both implementations.
    run_test_error(
        r#"
            Module.new { refine(String) { import_methods Math } }
            "#,
    );
}

// ----- eval through builtin frames -----

#[test]
fn class_eval_string_through_builtin_caller() {
    // `Module#class_eval` is reachable through a builtin frame
    // (here `Array#each`, `Array#map`). The eval used to require
    // the immediate caller to be a Ruby method; it now walks the
    // CFP chain to find the nearest Ruby frame, so this works.
    run_test(
        r#"
            c = Class.new
            [1].each do |_|
              c.class_eval "def hi; 'hi'; end"
            end
            c.new.hi
            "#,
    );
}

#[test]
fn module_eval_string_through_builtin_caller() {
    run_test(
        r#"
            m = Module.new
            [m].map { |mod| mod.module_eval "def greet; 'hey'; end" }
            o = Object.new
            o.extend(m)
            o.greet
            "#,
    );
}

#[test]
fn define_method_strict_arity_too_few() {
    // A method defined from a Proc/block enforces method-style
    // arity, so calling with fewer args than the block declares
    // raises ArgumentError instead of filling missing params with
    // nil (the proc-style behaviour).
    run_test_error(
        r#"
            class C
              define_method(:m) { |a, b| [a, b] }
            end
            C.new.m(1)
            "#,
    );
}

#[test]
fn define_method_strict_arity_too_many() {
    // Likewise, extra arguments are rejected.
    run_test_error(
        r#"
            class C
              define_method(:m) { |a| a }
            end
            C.new.m(1, 2)
            "#,
    );
}

#[test]
fn define_method_no_destructure_single_array() {
    // Block-style auto-destructuring of a single Array argument
    // must not happen for define_method bodies — the array is
    // passed through as one value.
    run_test(
        r#"
            class C
              define_method(:m) { |a| a }
            end
            C.new.m([1, 2])
            "#,
    );
}

#[test]
fn define_method_rest_arity() {
    // Rest params on a method-style body still accept any extra
    // positional args without ArgumentError.
    run_test(
        r#"
            class C
              define_method(:m) { |a, b, *c| [a, b, c] }
            end
            C.new.m(1, 2, 3, 4)
            "#,
    );
}

#[test]
fn define_method_proc_unaffected() {
    // The original Proc passed to define_method keeps its
    // block-style behaviour when invoked directly — only the
    // wrapper installed as a method becomes strict. Calling the
    // original proc with one arg fills `b` with nil; the method
    // would raise ArgumentError instead (covered by
    // `define_method_strict_arity_too_few`).
    run_test(
        r#"
            p = Proc.new { |a, b| [a, b] }
            Class.new do
              define_method(:m, p)
            end
            p.call(1)
            "#,
    );
}

#[test]
fn undefined_instance_methods_returns_undef_names() {
    // `undef_method` marks the slot Undefined; the new builtin
    // surfaces those names.
    run_test(
        r#"
            class P
              def foo; end
              def bar; end
              undef_method :foo
            end
            P.undefined_instance_methods.sort
            "#,
    );
}

#[test]
fn undefined_instance_methods_empty_when_none() {
    run_test(
        r#"
            class C
              def foo; end
            end
            C.undefined_instance_methods
            "#,
    );
}

#[test]
fn undefined_instance_methods_only_self() {
    // Inherited undefs are NOT included — only entries on the
    // class's own method table count.
    run_test(
        r#"
            class P
              def foo; end
              undef_method :foo
            end
            class C < P
            end
            C.undefined_instance_methods
            "#,
    );
}

#[test]
fn set_temporary_name_empty_string_raises() {
    run_test_error(
        r#"
            Module.new.set_temporary_name("")
            "#,
    );
}

#[test]
fn set_temporary_name_constant_name_raises() {
    run_test_error(
        r#"
            Module.new.set_temporary_name("Object")
            "#,
    );
}

#[test]
fn set_temporary_name_constant_path_raises() {
    run_test_error(
        r#"
            Module.new.set_temporary_name("A::B")
            "#,
    );
}

#[test]
fn set_temporary_name_leading_colons_raises() {
    run_test_error(
        r#"
            Module.new.set_temporary_name("::A")
            "#,
    );
}

#[test]
fn set_temporary_name_permanent_module_raises() {
    // Built-in / constant-bound classes are permanent and refuse
    // a temporary rename.
    run_test_error(
        r#"
            Object.set_temporary_name("fake")
            "#,
    );
}

#[test]
fn set_temporary_name_accepts_non_constant_strings() {
    // Strings that don't parse as a constant or constant path are
    // accepted: lowercase initial, embedded non-identifier
    // characters, lowercase second segment, trailing `::`, etc.
    run_test(
        r#"
            m = Module.new
            results = []
            results << m.set_temporary_name("name").name
            results << m.set_temporary_name("Template['foo.rb']").name
            results << m.set_temporary_name("a::B").name
            results << m.set_temporary_name("A::b").name
            results << m.set_temporary_name("A::B::").name
            results << m.set_temporary_name("A=").name
            results
            "#,
    );
}

#[test]
fn set_temporary_name_bare_leaf_for_anonymous_parent() {
    // When the parent chain contains an anonymous module, an
    // explicit `set_temporary_name` call on a leaf still returns
    // the bare name (no `#<Module:0x..>::leaf` rendering).
    run_test(
        r#"
            m = Module.new
            module m::N; end
            m::N.set_temporary_name("fake_name")
            m::N.name
            "#,
    );
}

#[test]
fn set_temporary_name_anonymous_nested_module_is_not_permanent() {
    // A module assigned through an anonymous parent isn't itself
    // permanent: `set_temporary_name` succeeds on it.
    run_test(
        r#"
            m = Module.new
            module m::N; end
            m::N.set_temporary_name("ok")
            m::N.name
            "#,
    );
}

#[test]
fn deprecate_constant_returns_self() {
    run_test(
        r#"
            m = Module.new
            m.const_set(:X, 1)
            m.deprecate_constant(:X).equal?(m)
            "#,
    );
}

#[test]
fn deprecate_constant_undefined_name_raises() {
    run_test_error(
        r#"
            Module.new.deprecate_constant(:UNDEFINED)
            "#,
    );
}

#[test]
fn deprecate_constant_emits_warning_when_warning_deprecated_true() {
    // The warning should reach $stderr.write. We capture stderr by
    // pointing $stderr at a String-with-write stub and asserting on
    // the captured message.
    run_test(
        r##"
            old_dep = Warning[:deprecated]
            old_stderr = $stderr
            captured = String.new
            $stderr = Class.new {
              define_method(:write) { |s| captured << s; s.size }
            }.new
            begin
              Warning[:deprecated] = true
              m = Module.new
              m.const_set(:X, 1)
              m.deprecate_constant(:X)
              m::X
            ensure
              Warning[:deprecated] = old_dep
              $stderr = old_stderr
            end
            captured =~ /warning: constant .+::X is deprecated/ ? :ok : captured
            "##,
    );
}

#[test]
fn deprecate_constant_silent_when_warning_deprecated_false() {
    run_test(
        r##"
            old_dep = Warning[:deprecated]
            old_stderr = $stderr
            captured = String.new
            $stderr = Class.new {
              define_method(:write) { |s| captured << s; s.size }
            }.new
            begin
              Warning[:deprecated] = false
              m = Module.new
              m.const_set(:X, 1)
              m.deprecate_constant(:X)
              m::X
            ensure
              Warning[:deprecated] = old_dep
              $stderr = old_stderr
            end
            captured.empty?
            "##,
    );
}

#[test]
fn deprecate_constant_accepts_multiple_names_as_strings_and_symbols() {
    run_test(
        r#"
            m = Module.new
            m.const_set(:X, 1)
            m.const_set(:Y, 2)
            m.deprecate_constant("X", :Y)
            [m::X, m::Y]
            "#,
    );
}

#[test]
fn deprecate_constant_warns_when_removed() {
    // CRuby ≥3.4: `remove_const` on a deprecated constant fires
    // the deprecation warning before the slot is deleted.
    run_test(
        r##"
            old_dep = Warning[:deprecated]
            old_stderr = $stderr
            captured = String.new
            $stderr = Class.new {
              define_method(:write) { |s| captured << s; s.size }
            }.new
            begin
              Warning[:deprecated] = true
              m = Module.new
              m.const_set(:X, 1)
              m.deprecate_constant(:X)
              m.module_eval { remove_const :X }
            ensure
              Warning[:deprecated] = old_dep
              $stderr = old_stderr
            end
            captured =~ /warning: constant .+::X is deprecated/ ? :ok : captured
            "##,
    );
}

#[test]
fn ruby2_keywords_undefined_method_raises_nameerror() {
    run_test_error(
        r#"
            Class.new { ruby2_keywords :missing_method }
            "#,
    );
}

#[test]
fn ruby2_keywords_non_symbol_string_raises_typeerror() {
    run_test_error(
        r#"
            Class.new { ruby2_keywords Object.new }
            "#,
    );
}

#[test]
fn ruby2_keywords_accepts_symbol_for_existing_method() {
    // No-op call returning nil; should not raise.
    run_test(
        r#"
            c = Class.new { def foo(*a); a; end; ruby2_keywords :foo }
            c.new.foo(1, 2)
            "#,
    );
}

#[test]
fn ruby2_keywords_accepts_string_for_existing_method() {
    run_test(
        r#"
            c = Class.new { def foo(*a); a; end; ruby2_keywords "foo" }
            c.new.foo(1, 2)
            "#,
    );
}

#[test]
fn define_method_visibility_inherits_from_class_body() {
    // Inside the class body the current visibility wins.
    run_test(
        r#"
            klass = Class.new do
              define_method(:bar) { :bar }
              private
              define_method(:baz) { :baz }
            end
            [klass.public_method_defined?(:bar), klass.private_method_defined?(:baz)]
            "#,
    );
}

#[test]
fn define_method_visibility_default_public_when_cross_class() {
    // Calling via `send` from a different class always installs
    // public, even if the *caller's* lexical visibility is private.
    run_test(
        r#"
            klass = Class.new
            Class.new do
              klass.send(:define_method, :bar) { :bar }
              private
              klass.send(:define_method, :baz) { :baz }
            end
            [
              klass.public_method_defined?(:bar),
              klass.public_method_defined?(:baz),
              klass.private_method_defined?(:baz),
            ]
            "#,
    );
}

#[test]
fn define_method_initialize_is_private() {
    // Even called from a public scope, `:initialize` is private.
    run_test(
        r#"
            klass = Class.new do
              define_method(:initialize) { }
            end
            [
              klass.private_method_defined?(:initialize),
              klass.public_method_defined?(:initialize),
            ]
            "#,
    );
}

#[test]
fn define_method_on_frozen_module_raises_frozenerror() {
    run_test_error(
        r#"
            Class.new { freeze; define_method(:foo) {} }
            "#,
    );
}

#[test]
fn attr_boolean_argument_returns_method_names() {
    // The legacy `attr name, true|false` form returns the list of
    // installed reader/writer names. Stronger CRuby-vs-monoruby
    // comparison of the emitted-warning text is covered by the
    // `core/module/attr_spec.rb` ruby/spec suite (which uses
    // mspec's `complain` matcher).
    run_test(
        r#"
            c = Class.new
            r1 = c.send(:attr, :foo, true)
            r2 = c.send(:attr, :bar, false)
            r1 + r2
            "#,
    );
}

#[test]
fn class_eval_too_many_args_message_uses_1_to_3_range() {
    // CRuby's `Module#class_eval` reports `expected 1..3` (not
    // `0..3`) for the string form's arity error, since the no-arg
    // block dispatch is a different path.
    run_test_error(
        r#"
            Class.new.class_eval("nil", "f", 1, :extra)
            "#,
    );
}

#[test]
fn module_eval_too_many_args_uses_1_to_3_range() {
    run_test_error(
        r#"
            Class.new.module_eval("nil", "f", 1, :extra)
            "#,
    );
}

#[test]
fn method_defined_module_does_not_search_object_or_kernel() {
    // CRuby: `Module#method_defined?` on a plain Module receiver
    // does NOT walk into `Object`/`Kernel`, even though monoruby's
    // class store wires every Module's superclass through `Object`
    // for dispatch reasons. So `:hash` (a Kernel method) shouldn't
    // surface here.
    run_test(
        r#"
            Module.new.method_defined?(:hash)
            "#,
    );
}

#[test]
fn method_defined_class_still_finds_inherited() {
    // Class receivers continue to walk into Object/Kernel — verify
    // we didn't break the common case.
    run_test(
        r#"
            Class.new.method_defined?(:hash)
            "#,
    );
}

#[test]
fn module_eval_redef_warning_uses_qualified_name() {
    // The "warning: already initialized constant ..." message must
    // be qualified with the receiver's name even when the
    // assignment happens through `module_eval` against an
    // anonymous module — the regex
    // `/already initialized constant .+::TEST/` from
    // `core/module/const_added_spec.rb` requires a parent
    // qualifier, even if it's the anonymous-module render.
    run_test(
        r##"
            old_stderr = $stderr
            captured = String.new
            $stderr = Class.new {
              define_method(:write) { |s| captured << s; s.size }
            }.new
            begin
              mod = Module.new
              mod.module_eval("TEST = 1; TEST = 2")
            ensure
              $stderr = old_stderr
            end
            captured =~ /already initialized constant .+::TEST/ ? :ok : captured
            "##,
    );
}

#[test]
fn const_set_redef_warning_uses_qualified_name() {
    run_test(
        r##"
            old_stderr = $stderr
            captured = String.new
            $stderr = Class.new {
              define_method(:write) { |s| captured << s; s.size }
            }.new
            begin
              m = Module.new
              m.const_set(:X, 1)
              m.const_set(:X, 2)
            ensure
              $stderr = old_stderr
            end
            captured =~ /already initialized constant .+::X/ ? :ok : captured
            "##,
    );
}

#[test]
fn ruby2_keywords_warns_when_method_has_no_splat() {
    run_test(
        r##"
            old_stderr = $stderr
            captured = String.new
            $stderr = Class.new {
              define_method(:write) { |s| captured << s; s.size }
            }.new
            begin
              c = Class.new { def foo(a, b, c); end }
              c.send(:ruby2_keywords, :foo)
            ensure
              $stderr = old_stderr
            end
            captured =~ /Skipping set of ruby2_keywords flag for foo/ ? :ok : captured
            "##,
    );
}

#[test]
fn ruby2_keywords_warns_when_method_has_explicit_keyword() {
    run_test(
        r##"
            old_stderr = $stderr
            captured = String.new
            $stderr = Class.new {
              define_method(:write) { |s| captured << s; s.size }
            }.new
            begin
              c = Class.new { def foo(*a, b:); end }
              c.send(:ruby2_keywords, :foo)
            ensure
              $stderr = old_stderr
            end
            captured =~ /Skipping set of ruby2_keywords flag for foo/ ? :ok : captured
            "##,
    );
}

#[test]
fn ruby2_keywords_warns_when_method_has_post_argument() {
    run_test(
        r##"
            old_stderr = $stderr
            captured = String.new
            $stderr = Class.new {
              define_method(:write) { |s| captured << s; s.size }
            }.new
            begin
              c = Class.new { def foo(*a, b); end }
              c.send(:ruby2_keywords, :foo)
            ensure
              $stderr = old_stderr
            end
            captured =~ /Skipping set of ruby2_keywords flag for foo/ ? :ok : captured
            "##,
    );
}

#[test]
fn ruby2_keywords_silent_for_compatible_signature() {
    // `def foo(*args)` is the canonical compatible shape — must
    // not warn.
    run_test(
        r##"
            old_stderr = $stderr
            captured = String.new
            $stderr = Class.new {
              define_method(:write) { |s| captured << s; s.size }
            }.new
            begin
              c = Class.new { def foo(*args); end }
              c.send(:ruby2_keywords, :foo)
            ensure
              $stderr = old_stderr
            end
            captured.empty?
            "##,
    );
}

#[test]
fn name_constant_rebind_promotes_existing_named_module() {
    // `m::N` was created with `module m::N; end`, so it already has
    // a leaf name "N" but with an anonymous parent. Binding it to
    // a permanent constant must replace the anon parent with the
    // new owner, so `Module#name` renders the full path.
    run_test_with_prelude(
        r#"
            m::N.name
            "#,
        r#"
            module ModuleSpecs2; module Anonymous2; end; end
            m = Module.new
            module m::N; end
            ModuleSpecs2::Anonymous2::WasAnnon2 = m::N
            "#,
    );
}

#[test]
fn name_anonymous_parent_promotion_propagates_to_descendant() {
    // Promoting `m` to a permanent constant should also flip its
    // descendant `m::N` to permanent — the qualified rendering
    // walks through `m`'s new permanent name.
    run_test_with_prelude(
        r#"
            m::N.name
            "#,
        r#"
            module ModuleSpecs3; end
            m = Module.new
            module m::N; end
            ModuleSpecs3::Mod3 = m
            "#,
    );
}

#[test]
fn name_promotion_discards_temporary_on_descendant() {
    // A descendant that explicitly chose a temporary name (via
    // `set_temporary_name`) gets the constant-bound leaf restored
    // when an ancestor is promoted to permanent.
    run_test_with_prelude(
        r#"
            m::N.name
            "#,
        r#"
            module ModuleSpecs4; end
            m = Module.new
            module m::N; end
            m::N.set_temporary_name("fake")
            ModuleSpecs4::Mod4 = m
            "#,
    );
}

#[test]
fn set_temporary_name_propagates_to_nested_module_render() {
    // When the receiver's leaf name changes via
    // `set_temporary_name`, descendants' cached qualified names
    // must be invalidated so the next call rebuilds with the new
    // leaf.
    run_test(
        r#"
            m = Module.new
            m::N = Module.new
            m::N.name # warm the cache with the anon-parent rendering
            m.set_temporary_name "m"
            m::N.name
            "#,
    );
}

#[test]
fn name_promotion_does_not_replace_already_permanent() {
    // Once a module has a permanent constant binding, a *second*
    // binding under a different parent must not silently move it.
    run_test_with_prelude(
        r#"
            ModuleSpecsP1::Inner.name
            "#,
        r#"
            module ModuleSpecsP1; end
            module ModuleSpecsP2; end
            module ModuleSpecsP1::Inner; end
            ModuleSpecsP2::Alias = ModuleSpecsP1::Inner
            "#,
    );
}

#[test]
fn set_temporary_name_on_descendant_after_promotion_is_rejected() {
    // After `M = m` promotes m::N, calling `set_temporary_name`
    // on m::N must raise `RuntimeError("can't change permanent
    // name")` — the promotion really did make it permanent.
    run_test_error(
        r#"
            module ModuleSpecs5; end
            m = Module.new
            module m::N; end
            ModuleSpecs5::Mod5 = m
            m::N.set_temporary_name("nope")
            "#,
    );
}

#[test]
fn class_exec_module_def_uses_lexical_scope() {
    // CRuby: `module Inner` inside `A.class_exec { ... }` creates
    // toplevel `::Inner`, NOT `A::Inner`, because `class_exec`
    // changes only the receiver (for `def`), not the lexical
    // scope.
    run_test(
        r#"
            class ClassExecLexA; end
            ClassExecLexA.class_exec {
              module ClassExecLexInner; end
            }
            [
              Object.constants.include?(:ClassExecLexInner),
              ClassExecLexA.constants.include?(:ClassExecLexInner),
            ]
            "#,
    );
}

#[test]
fn module_eval_block_module_def_uses_lexical_scope() {
    // Same rule for `module_eval(&block)` — the block-form's body
    // doesn't change lexical scope for `module Foo; end`.
    run_test(
        r#"
            class ModEvalBlockA; end
            ModEvalBlockA.module_eval {
              module ModEvalBlockInner; end
            }
            [
              Object.constants.include?(:ModEvalBlockInner),
              ModEvalBlockA.constants.include?(:ModEvalBlockInner),
            ]
            "#,
    );
}

#[test]
fn instance_exec_module_def_uses_lexical_scope() {
    run_test(
        r#"
            class InstanceExecA; end
            InstanceExecA.new.instance_exec {
              module InstanceExecInner; end
            }
            [
              Object.constants.include?(:InstanceExecInner),
              InstanceExecA.constants.include?(:InstanceExecInner),
            ]
            "#,
    );
}

#[test]
fn class_keyword_still_pushes_lexical_scope() {
    // Negative control: `class Outer; class Inner; end; end`
    // must still nest Inner under Outer (the keyword form is a
    // real lexical push).
    run_test(
        r#"
            class ClassKwOuter
              class ClassKwInner; end
            end
            ClassKwOuter::ClassKwInner.name
            "#,
    );
}

#[test]
fn class_exec_def_still_lands_on_receiver() {
    // The receiver-as-default-definee semantics for `def` must
    // be preserved — `def` inside `class_exec` still adds to the
    // receiver class.
    run_test(
        r#"
            klass = Class.new
            klass.class_exec do
              def hi; :hi; end
            end
            klass.new.hi
            "#,
    );
}

#[test]
fn define_method_trailing_comma_arity_is_one() {
    // CRuby's `|a,|` reports `arity = 1` (not 2) for both proc
    // and method/lambda forms — the trailing comma is a hint to
    // the runtime, not a "second required arg".
    run_test(
        r#"
            class C; define_method(:m) { |a,| a }; end
            C.new.method(:m).arity
            "#,
    );
}

#[test]
fn define_method_trailing_comma_parameters() {
    // `Method#parameters` should report the trailing-comma rest
    // as absent — only the explicit positionals appear.
    run_test(
        r#"
            class C; define_method(:m) { |a,| a }; end
            C.new.method(:m).parameters
            "#,
    );
}

#[test]
fn define_method_trailing_comma_strict_arity_rejects_extras() {
    // The method form is strict: passing extras raises
    // ArgumentError even though the block-form proc would absorb
    // them.
    run_test_error(
        r#"
            class C; define_method(:m) { |a,| a }; end
            C.new.m(1, 2)
            "#,
    );
}

#[test]
fn define_method_trailing_comma_no_destructure() {
    // `m([1, 2])` returns `[1, 2]` whole — trailing-comma in
    // method form does NOT auto-splat a single Array argument.
    run_test(
        r#"
            class C; define_method(:m) { |a,| a }; end
            C.new.m([1, 2])
            "#,
    );
}

#[test]
fn proc_trailing_comma_block_form_auto_splats() {
    // The block form: `proc { |a,| a }.call([1, 2])` returns 1
    // because the trailing comma's "block-style implicit rest"
    // makes the caller treat a single Array as auto-splat.
    run_test(
        r#"
            proc { |a,| a }.call([1, 2])
            "#,
    );
}

#[test]
fn proc_trailing_comma_block_form_absorbs_extras() {
    // Without strict-arity (block form), extras are absorbed.
    run_test(
        r#"
            proc { |a,| a }.call(1, 2, 3)
            "#,
    );
}

#[test]
fn lambda_trailing_comma_arity_is_one() {
    // The `lambda` form is method-style strict but reports the
    // same arity = 1 as proc.
    run_test(
        r#"
            lambda { |a,| a }.arity
            "#,
    );
}

#[test]
fn explicit_anonymous_rest_arity_negative() {
    // Sanity: an *explicit* anonymous rest still flips arity to
    // the negative form (`-2`).
    run_test(
        r#"
            class C; define_method(:m) { |a, *| a }; end
            C.new.method(:m).arity
            "#,
    );
}

// -- define_method Method/UnboundMethod bind validation ----------------

#[test]
fn define_method_unbound_subclass_ok() {
    // Binding a parent's UnboundMethod onto a subclass is OK
    // because the subclass's ancestors include the parent.
    run_test(
        r#"
            parent = Class.new { def foo; :p; end }
            child  = Class.new(parent) { define_method(:bar, parent.instance_method(:foo)) }
            child.new.bar
            "#,
    );
}

#[test]
fn define_method_unbound_unrelated_class_typeerror() {
    // Binding `M::C.instance_method(:foo)` onto an unrelated
    // class raises TypeError mentioning the qualified owner.
    run_test_error(
        r#"
            module Mod1; class Owner1; def foo; end; end; end
            Class.new { define_method(:bar, Mod1::Owner1.instance_method(:foo)) }
            "#,
    );
}

#[test]
fn define_method_unbound_singleton_to_other_typeerror() {
    // A singleton-class method bound onto an unrelated regular
    // class raises with the "can't bind singleton method to a
    // different class" wording.
    run_test_error(
        r#"
            c = Class.new { class << self; def foo; end; end }
            um = c.method(:foo).unbind
            Class.new { define_method(:bar, um) }
            "#,
    );
}

#[test]
fn define_method_module_owner_binds_freely() {
    // A method whose owner is a Module (not Class) can be
    // re-bound to any receiver — CRuby skips the subclass check
    // because the module could be included anywhere.
    run_test(
        r#"
            mod = Module.new { def foo; :ok; end }
            obj = Object.new
            obj.singleton_class.define_method(:bar, mod.instance_method(:foo))
            obj.bar
            "#,
    );
}

// -- module_function toggle state machine ------------------------------

#[test]
fn module_function_toggle_off_by_public_no_args() {
    // `module_function` then `public` (no args) resets the
    // module-function toggle, so subsequent `def`s become
    // regular instance methods (not module functions).
    run_test(
        r#"
            m = Module.new do
              module_function
              def t1; end
              public
              def t2; end
            end
            [m.respond_to?(:t1), m.respond_to?(:t2)]
            "#,
    );
}

#[test]
fn module_function_with_define_method_block() {
    // Methods installed via `define_method` after a
    // `module_function` toggle become module functions too.
    run_test(
        r#"
            m = Module.new do
              module_function
              define_method(:t1) { }
            end
            m.respond_to?(:t1)
            "#,
    );
}

#[test]
fn module_function_with_define_method_unbound() {
    run_test(
        r#"
            src = Module.new { def t1; end }
            m = Module.new do
              module_function
              define_method(:t2, src.instance_method(:t1))
            end
            m.respond_to?(:t2)
            "#,
    );
}

// -- caller format ----------------------------------------------------

#[test]
fn caller_locations_returns_a_location() {
    // `caller` formats labels with single quotes (Ruby 3.4+),
    // so `caller_locations`'s regex split (`['`](.+)'`) actually
    // matches and the result is a `CallerLocation` rather than
    // the unmatched-string fallback. We assert on a property
    // that's stable across CRuby versions: lineno is non-nil.
    run_test(
        r#"
            def f; caller_locations(1, 1)[0].lineno.is_a?(Integer); end
            f
            "#,
    );
}

// -- constants helpers ------------------------------------------------

#[test]
fn module_constants_class_method_returns_toplevel() {
    // No-arg `Module.constants` includes a freshly-defined
    // toplevel constant.
    run_test(
        r#"
            count = Module.constants.size
            module ModConstSpec1; end
            after = Module.constants.size
            Object.send(:remove_const, :ModConstSpec1)
            after - count
            "#,
    );
}

#[test]
fn module_constants_inherits_dedups() {
    // Inheritance through multiple includes is deduped.
    run_test_with_prelude(
        r#"
            c.constants.count(:CONST_DEDUP)
            "#,
        r#"
            m = Module.new { CONST_DEDUP = 1 }
            c = Class.new { include m }
            "#,
    );
}

#[test]
fn module_constants_filters_private() {
    // `private_constant`-marked entries don't appear in
    // `Module#constants`.
    run_test(
        r#"
            c = Class.new
            c.const_set(:PUB_CONST, 1)
            c.const_set(:PRIV_CONST, 2)
            c.send(:private_constant, :PRIV_CONST)
            c.constants.sort
            "#,
    );
}

#[test]
fn qualified_constant_no_toplevel_fallback() {
    // `A::X` does not fall through to Object's own top-level constants
    // (`String::Hash` raises NameError), but the walk still continues
    // into modules mixed into Object and normal ancestors resolve.
    run_tests(&[
        r#"begin; String::Hash; :no; rescue NameError; :nme; end"#,
        r#"begin; Enumerable::Hash; :no; rescue NameError; :nme; end"#,
    ]);
    run_test(
        r#"
            module QTopA; X = 1; module Inner; Y = 2; end; end
            [QTopA::X, QTopA::Inner::Y, defined?(QTopA::X)]
            "#,
    );
}

#[test]
fn const_missing_message_uses_name_then_inspect() {
    // A qualified miss crafts its prefix from the module's `#name`,
    // falling back to `#inspect` for an anonymous module.
    run_test(
        r#"
            m = Module.new { def self.name; "MdName"; end }
            begin; m::NOPE; rescue NameError => e; e.message; end
            "#,
    );
}

#[test]
fn private_constant_qualified_access() {
    // A `private_constant` is not `defined?` through the `A::B` form and
    // cannot be reopened with a qualified `class`/`module` keyword, but
    // stays reachable lexically.
    run_test(
        r#"
            module PrivC
              class Sec; end
              private_constant :Sec
              REACH = (Sec.equal?(const_get(:Sec)))
            end
            [
              defined?(PrivC::Sec),
              (begin; class PrivC::Sec; end; :no; rescue NameError; :nme; end),
              PrivC::REACH,
            ]
            "#,
    );
}

#[test]
fn toplevel_class_binds_on_object_inside_module() {
    // `class ::Foo` / `module ::Foo` bind at the top level (Object)
    // regardless of the enclosing lexical scope, so reopening a nested
    // class through `class ::Object; module ...` reaches the same class.
    run_test(
        r#"
            module TlWrap
              class Cont; class Child; end; end
              class ::Object
                TL_TOP = :tl_top
                module TlWrap
                  class Cont
                    class Child
                      def self.m; TL_TOP; end
                    end
                  end
                end
              end
            end
            [TlWrap::Cont::Child.m, Object.const_defined?(:TL_TOP)]
            "#,
    );
}

#[test]
fn private_constant_routes_through_const_missing() {
    // A private constant access invokes `const_missing`, so a custom
    // hook can intercept it; the default hook surfaces the "private
    // constant" NameError.
    run_test(
        r#"
            module PcMiss
              X = 1
              private_constant :X
              def self.const_missing(n); n == :X ? :intercepted : super; end
            end
            r1 = PcMiss::X
            module PcMiss2
              Y = 1
              private_constant :Y
            end
            r2 = (begin; PcMiss2::Y; rescue NameError => e; e.message.include?("private"); end)
            [r1, r2]
            "#,
    );
}

#[test]
fn const_set_allows_non_ascii_uppercase_name() {
    // Unicode uppercase (e.g. Greek `Ἅ`) is a valid constant-name start.
    run_test(r#"m = Module.new; m.const_set("ἍBB", 5); m.const_get("ἍBB")"#);
}

// -- module_function eval-boundary isolation --------------------------

#[test]
fn module_function_inside_eval_does_not_leak_outside() {
    // CRuby: `eval "module_function"` mutates the eval's *own*
    // cref copy, so `def test1` outside the eval is a regular
    // instance method (not a module function). Without the
    // cref-dup before `Kernel#eval`'s block invocation, the
    // toggle would leak through to the surrounding module body.
    run_test(
        r#"
            m = Module.new do
              eval "module_function"
              def test1; end
            end
            m.respond_to?(:test1)
            "#,
    );
}

#[test]
fn module_function_inside_eval_works_for_local_defs() {
    // Counterpart to the boundary test: when `module_function`
    // *and* the `def`s live inside the same eval, the toggle
    // does apply (as expected).
    run_test(
        r##"
            m = Module.new do
              eval <<-CODE
                module_function
                def test1; end
                def test2; end
              CODE
            end
            [m.respond_to?(:test1), m.respond_to?(:test2)]
            "##,
    );
}

#[test]
fn private_inside_eval_does_not_leak_outside() {
    // Same isolation rule applies to `private` (no args). A
    // `private` toggled inside an eval must not turn the outer
    // module body's subsequent `def` into a private method.
    run_test(
        r#"
            c = Class.new do
              eval "private"
              def public_after_eval; :ok; end
            end
            c.public_method_defined?(:public_after_eval)
            "#,
    );
}

#[test]
fn define_method_with_method_via_block_amp() {
    // `&Method` as a block argument needs `Method#to_proc` to fire
    // before `define_method` can install it. The bytecode for
    // `&expr` (where `expr` isn't a Lambda / LocalVar) doesn't
    // emit a `to_proc` call, so the runtime fallback in
    // `Executor::generate_proc_inner` covers it. Surfaced by
    // `core/time/fixtures/classes.rb:7`'s
    // `define_method(:now, &Time.method(:now))` — without the
    // fallback it raised `RuntimeError: not yet implemented:
    // block handler unknown handler ...`.
    run_test(
        r#"
            class Holder
              class << self
                define_method(:now, &Time.method(:now))
              end
            end
            Holder.now.is_a?(Time)
            "#,
    );
}

#[test]
fn define_method_with_user_to_proc_via_block_amp() {
    // Same fallback also accepts user-defined `to_proc`. The
    // returned Proc determines the installed method body.
    run_test(
        r#"
            class Coercible
              def to_proc
                proc { |x| x * 10 }
              end
            end
            class Box
              define_method(:scale, &Coercible.new)
            end
            Box.new.scale(7)
            "#,
    );
}

#[test]
fn module_using_argchecks() {
    // Refinements are unimplemented, so `using` only has to agree
    // with CRuby on what it accepts and where it may appear.
    run_test(r#"Module.new { using Module.new }.class.to_s"#);
    run_test(r#"m = Module.new; r = nil; mod = Module.new { r = using m }; r.equal?(mod)"#);
    // A Class is not a refinement container.
    run_test_error(r#"Module.new { using Class.new }"#);
    run_test_error(r#"Module.new { using "foo" }"#);
    // ... and it is not permitted in a method body.
    run_test(
        r#"
            mod = Module.new do
              def self.foo
                using Module.new
              end
            end
            begin
              mod.foo
            rescue RuntimeError => e
              e.message
            end
            "#,
    );
}

#[test]
fn visibility_shadow_follows_redefinition() {
    // `public :inherited_method` is a visibility modifier, not a
    // copy of the body: redefining the ancestor's method afterwards
    // must be visible through the subclass (CRuby's ZSUPER entry).
    run_test(
        r#"
            class VSParent
              private
              def m; :before; end
            end
            class VSChild < VSParent
              public :m
            end
            class VSParent
              def m; :after; end
            end
            [VSChild.new.m,
             VSChild.instance_method(:m).owner.to_s,
             VSChild.public_instance_methods(false).include?(:m)]
            "#,
    );
}

#[test]
fn non_utf8_constant_name() {
    // A constant named by a String in a non-UTF-8 encoding is one
    // name, not a `::`-separated path: it must round-trip through
    // const_set / const_get / const_defined?.
    run_test(
        r#"
            m = Module.new
            name = "CS_CONST\u{3bb}".encode("euc-jp")
            m.const_set(name, 2)
            [m.const_get(name), m.const_defined?(name), m.constants.size]
            "#,
    );
}

#[test]
fn set_temporary_name_erases_nested_names() {
    // A never-named module still qualifies what is nested under it,
    // but one whose name was explicitly erased does not — and
    // re-naming it brings the subtree's names back.
    run_test(
        r#"
            m = Module.new
            m::N = Module.new
            a = m::N.name.sub(/0x\h+/, "0xADDR")
            m.set_temporary_name "m"
            b = m::N.name
            m.set_temporary_name nil
            c = m::N.name
            m.set_temporary_name "y"
            [a, b, c, m::N.name]
            "#,
    );
}

#[test]
fn module_nesting_inside_method_body() {
    // `Module.nesting` reports the nesting where the running code
    // was *written*. Calling a method from an unrelated class body
    // must not leak that body's scope into the answer.
    run_test(
        r#"
            module NestA
              module NestB
                def self.f; Module.nesting.map(&:to_s); end
                def self.g; [1].map { Module.nesting.map(&:to_s) }.first; end
              end
            end
            module NestC
              $r = [NestA::NestB.f, NestA::NestB.g]
            end
            $r << Module.nesting.map(&:to_s)
            "#,
    );
}

#[test]
fn eval_resolves_constants_in_the_caller_scope() {
    // The eval body is anchored to the Ruby scope that wrote the
    // call, even when reached through a builtin frame (`send`), and
    // the receiver of a `module_eval` / `instance_eval` is pushed
    // *onto* that scope rather than replacing it.
    run_test(
        r#"
            module EvA
              Lookup = :found
              module EvB
                def self.direct;      module_eval("Lookup"); end
                def self.via_send(m); send(m, "Lookup"); end
                def self.nesting;     module_eval("Module.nesting.map(&:to_s)"); end
                def self.plain;       eval("Lookup"); end
                def self.plain_send(m); send(m, "Lookup"); end
              end
            end
            [EvA::EvB.direct,
             EvA::EvB.via_send(:module_eval),
             EvA::EvB.nesting,
             EvA::EvB.plain,
             EvA::EvB.plain_send(:eval)]
            "#,
    );
}

#[test]
fn instance_eval_constant_lookup_order() {
    // `instance_eval "..."` looks in the receiver's singleton class,
    // then the receiver's class, and only then in the caller's
    // lexical scope.
    run_test(
        r#"
            module IEv
              module ReceiverScope
                class Receiver
                  FOO = :Receiver
                end
              end
              module CallerScope
                FOO = :CallerScope
                class Caller
                  FOO = :Caller
                  def get(receiver) = receiver.instance_eval("FOO")
                end
              end
            end
            r = IEv::ReceiverScope::Receiver.new
            a = IEv::CallerScope::Caller.new.get(r)
            r.singleton_class.const_set(:FOO, :singleton)
            [a, IEv::CallerScope::Caller.new.get(r)]
            "#,
    );
}

#[test]
fn const_source_location_of_the_class_keyword() {
    // The location recorded for a constant created by `class Foo` /
    // `module Foo` is that keyword's own line, not the line of the
    // body it appears in.
    run_test_once(
        r#"
            module CslOuter
              class CslInner
              end
              module CslMod
              end
            end
            base = CslOuter.const_source_location(:CslInner)[1]
            [base, CslOuter.const_source_location(:CslMod)[1] - base]
            "#,
    );
}

#[test]
fn method_added_sees_the_def_line() {
    // `caller_locations` inside `method_added` reports the line of
    // the `def` that triggered it. The hook is dispatched through
    // the invoker, which writes no caller pc, so the location has to
    // travel out-of-band.
    run_test_once(
        r#"
            $lines = []
            Class.new do
              def self.method_added(name)
                $lines << caller_locations(1, 1)[0].lineno
              end

              def first
              end

              def second
              end
            end
            $lines.map { |l| l - $lines[0] }
            "#,
    );
}
#[test]
fn define_method_argument_errors() {
    // `rb_mod_define_method` names the argument's *class*, so `nil`
    // reports `NilClass`; with no body at all it is
    // `rb_block_lambda`'s missing-block ArgumentError, not an arity
    // mismatch.
    run_tests(&[
        r#"c = Class.new; (c.send(:define_method, :m, "s") rescue [$!.class, $!.message])"#,
        r#"c = Class.new; (c.send(:define_method, :m, 5) rescue [$!.class, $!.message])"#,
        r#"c = Class.new; (c.send(:define_method, :m, nil) rescue [$!.class, $!.message])"#,
        r#"c = Class.new; (c.send(:define_method, :m, true) rescue [$!.class, $!.message])"#,
        r#"c = Class.new; (c.send(:define_method, :m) rescue [$!.class, $!.message])"#,
        // The working forms are untouched.
        r#"c = Class.new; c.send(:define_method, :m) { 7 }; c.new.m"#,
        r#"c = Class.new; c.send(:define_method, :m, proc { 8 }); c.new.m"#,
        r#"c = Class.new { def orig; 9; end }; c.send(:define_method, :m, c.instance_method(:orig)); c.new.m"#,
    ]);
}
/// Modules nested in a cycle (`m::N::Back = m`): naming walks stop
/// where the chain comes round, and a temporary name is the whole
/// prefix of what nests under it.
#[test]
fn module_names_through_a_nesting_cycle() {
    run_test_once(
        r#"
            # (Anonymous prefixes carry addresses, and CRuby before 4.0
            # renders them where 4.0 passes a temporary name down: only
            # the leaf is compared.)
            leaf = ->(mod) { mod.name&.sub(/\A.*::/, "") }
            m = Module.new
            m::N = Module.new
            m::N::Back = m
            r = [leaf.(m::N), leaf.(m::N::Back)]
            m.set_temporary_name "m"
            r << leaf.(m::N) << m::N::Back.name
            a = Module.new
            b = Module.new
            a::B = b
            b::A = a
            r << leaf.(a) << leaf.(b) << leaf.(a::B) << leaf.(b::A)
            Outer = a
            r << a.name << b.name << a::B.name << b::A.name
            r
            "#,
    );
}

#[test]
fn alias_method_invalid_symbol_name() {
    run_test_once(
        r#"
            c = Class.new { def m = 1 }
            bad = (+"\xFF").force_encoding(Encoding::UTF_8)
            o = Object.new
            o.define_singleton_method(:to_str) { bad }
            [(c.send(:alias_method, bad, :m) rescue [$!.class, $!.message]),
             (c.send(:alias_method, o, :m) rescue [$!.class, $!.message])]
            "#,
    );
}

/// `const_get` / `const_defined?` with a String path while the Ruby
/// the walk runs for a segment — an autoload, a `const_missing`, each
/// running `GC.start` here — collects. A segment's Symbol is looked
/// for, and its String or "wrong constant name" NameError made, only
/// when the walk reaches it, so nothing made before is freed under
/// it, and a name the autoloaded file defined is found; the String a
/// `#to_str` answered stays reachable for the messages.
#[test]
fn const_path_walk_survives_collections() {
    run_test_once(
        r##"
            r = []
            paths = [1, 2].map { "/tmp/monoruby_const_path_gc_#{_1}_#{Process.pid}.rb" }
            File.write(paths[0], <<~RUBY)
              module CgGcFoo
                GC.start
                $cg_junk = Array.new(3000) { "y" * 40 }
                class Qx7Widget; end
              end
            RUBY
            File.write(paths[1], <<~RUBY)
              module CgGcBar
                GC.start
                $cg_junk = Array.new(3000) { "y" * 40 }
                class Qx8Gadget; end
              end
            RUBY
            autoload :CgGcFoo, paths[0]
            autoload :CgGcBar, paths[1]
            class CgGcHost
              def self.const_missing(n)
                GC.start
                $cg_junk = Array.new(3000) { "y" * 40 }
                case n.to_s
                when /\ACgGcBaz/ then const_set(n, Module.new)
                when "CgGcNum" then 1
                else super
                end
              end
            end
            class CgGcPath
              def initialize(*parts) = @parts = parts
              def to_str = @parts.join
            end
            r << Object.const_get("CgGcFoo::" + "Qx7" + "Widget").name
            r << Object.const_defined?("CgGcBar::" + "Qx8" + "Gadget")
            ["CgGcBaz1::bad_name", "CgGcBaz2::" + "Zq9" + "Thing",
             CgGcPath.new("CgGc", "Baz3::"), CgGcPath.new("CgGc", "Num::X")].each do |name|
              r << CgGcHost.const_get(name)
            rescue NameError, TypeError => e
              r << [e.class, e.message]
            end
            paths.each { File.delete(_1) }
            r
            "##,
    );
}

/// `mk(name)`: a class with the temporary name *name*; `n(mod)`: what
/// there is to say about the name of *mod*.
const TEMPORARY_NAME_PRELUDE: &str = r##"
def mk(name) = Class.new.set_temporary_name(name)
def n(mod) = [mod.name&.b, mod.name&.encoding&.to_s, mod.name.frozen?]
def err; yield; rescue => e; "#{e.class}: #{e.message}"; end
"##;

#[test]
fn set_temporary_name_keeps_the_string() {
    // #3070: the name is the String that was given when it is frozen,
    // and otherwise a frozen copy of it, in its encoding.
    run_test_with_prelude(
        r##"
        frozen = "f<x>".freeze
        unfrozen = +"f<x>"
        copied = mk(unfrozen)
        unfrozen << "q"
        sub = Class.new(String)
        sub_unfrozen = sub.new("f<x>")
        sub_frozen = sub.new("f<x>").freeze
        with_ivar = +"f<x>"
        with_ivar.instance_variable_set(:@a, 1)
        ivar_copied = mk(with_ivar).name.instance_variables
        with_ivar.freeze
        conv = Object.new
        def conv.to_str() = "f<x>"
        shared = ("abc" * 40 + "<").byteslice(1, 100)
        [
          mk(frozen).name.equal?(frozen),
          copied.name, copied.name.frozen?, unfrozen.frozen?,
          mk(sub_unfrozen).name.class == sub, mk(sub_unfrozen).name.equal?(sub_unfrozen),
          mk(sub_frozen).name.equal?(sub_frozen),
          ivar_copied, mk(with_ivar).name.equal?(with_ivar),
          mk(shared).name == shared,
          n(mk(conv)),
          n(mk("f<x>")),
          n(mk("f<x>".encode("US-ASCII"))),
          n(mk("f<x>".encode("ISO-8859-1"))),
          n(mk("oé<>".encode("ISO-8859-1"))),
          n(mk("あ<".encode("EUC-JP"))),
          n(mk("あ<".encode("UTF-16LE"))),
          n(mk("\xff<".b)),
          n(mk("\xff")),
          mk("fé<x>").to_s, mk("fé<x>").to_s.encoding.to_s,
          mk("oé<>".encode("ISO-8859-1")).to_s.encoding.to_s,
          mk("fé<x>").new.inspect[0, 8],
        ]
        "##,
        TEMPORARY_NAME_PRELUDE,
    );
}

#[test]
fn set_temporary_name_refuses_constant_paths_of_any_encoding() {
    run_test_with_prelude(
        r##"
        [
          err { mk("É") }, err { mk("A::É") }, err { mk("::É") },
          err { mk("É".encode("ISO-8859-1")) },
          err { mk("") }, err { mk(5) },
          mk("é").name, mk("A::é").name, mk("A::").name, mk("::").name, mk("A\n").name,
          mk("A".encode("UTF-16LE")).name.bytes,
        ]
        "##,
        TEMPORARY_NAME_PRELUDE,
    );
}

#[test]
fn set_temporary_name_renames_nested_modules() {
    // #3070: a nested module is named after its outer one again, in place
    // of a temporary name of its own.
    run_test_with_prelude(
        r##"
        res = []
        # A path below a temporary name takes its encoding, and is an fstring.
        c = mk("f<x>"); d = c.const_set(:D, Class.new)
        res << n(d) << d.name.equal?(-"f<x>::D")
        ["oé<>".encode("ISO-8859-1"), "f<x>".encode("US-ASCII"), "あ<".encode("EUC-JP")].each do |s|
          res << n(mk(s).const_set(:D, Class.new))
        end
        c = mk("o<>".encode("ISO-8859-1")); res << n(c.const_set("É", Class.new))

        c = Class.new
        d = c.const_set(:D, Class.new)
        e = d.const_set(:E, Module.new)
        d.set_temporary_name("in<>"); res << [n(d), n(e)]
        e.set_temporary_name("e<>"); res << [n(d), n(e)]
        c.set_temporary_name("out<>"); res << [n(c), n(d), n(e)]
        d.set_temporary_name(nil); res << [n(c), n(d), n(e)]
        c.set_temporary_name("o2<>"); res << [n(c), n(d), n(e)]
        d.set_temporary_name("in<>")
        c.set_temporary_name(nil); res << [n(c), n(d), n(e), e.inspect[0, 11]]
        d.set_temporary_name("in<>"); res << [n(c), n(d), n(e)]
        c.set_temporary_name("o3<>"); res << [n(c), n(d), n(e)]

        # A permanently named module keeps its name.
        c = Class.new; c.const_set(:D, String); c.set_temporary_name("p<>")
        res << String.name
        # Cycles.
        c = mk("o<>"); c.const_set(:D, c); c.set_temporary_name("p<>"); res << n(c)
        c = mk("o<>"); d = c.const_set(:D, Class.new); d.const_set(:C, c)
        c.set_temporary_name("p<>"); res << [n(c), n(d)]
        c = Class.new; d = Class.new; d.const_set(:C, c); c.const_set(:D, d)
        e = c.const_set(:E, Class.new)
        res << e.name.end_with?("::C::E")
        d.set_temporary_name("d<>"); res << [n(c), n(d), n(e)]
        d.set_temporary_name(nil); res << [n(c), n(d), n(e)]
        # A singleton class is rendered as before.
        c = mk("o<>"); o = Object.new
        c.const_set(:S, c.singleton_class); c.const_set(:T, o.singleton_class)
        c.set_temporary_name("p<>")
        res << c::S.inspect << c::T.inspect.start_with?("#<Class:#<Object:") << c.name
        # An autoload constant stays unloaded.
        c = Class.new; c.autoload(:Zz, "/nonexistent_3070"); c.set_temporary_name("p<>")
        res << c.autoload?(:Zz)
        res
        "##,
        TEMPORARY_NAME_PRELUDE,
    );
}

#[test]
fn permanent_name_reaches_temporarily_named_nested_modules() {
    // #3070: also one that had its temporary name before it was bound,
    // and one whose name was erased.
    run_test_once(&format!(
        r##"
        {TEMPORARY_NAME_PRELUDE}
        res = []
        c = mk("o<>"); d = mk("d<>"); c.const_set(:D, d)
        res << n(d); c.set_temporary_name("p<>"); res << n(d)
        c = mk("o<>"); d = mk("d<>"); c.const_set(:D, d); Q3070A = c
        res << n(c) << n(d) << err {{ d.set_temporary_name("x<>") }}
        c = mk("o<>"); d = c.const_set(:D, Class.new); d.set_temporary_name(nil); Q3070B = c
        res << n(c) << n(d)
        c = Class.new; d = mk("d<>"); c.const_set("É", d); Q3070C = c
        res << n(c) << n(d)
        res
        "##
    ));
}

/// `enc` answers a text's bytes and encoding, addresses blanked.
const CLASS_NAME_TEXT_PRELUDE: &str = r##"
        def enc(s) = [s.b.gsub(/0x\h{8,}/n, "0x").inspect, s.encoding.to_s]
        $VERBOSE = nil
        Encoding.default_external = "UTF-8"
        class T3078É; def q; end; end
        names = [T3078É]
        ["Ａあ3078".encode("EUC-JP"), "É3078".encode("ISO-8859-1")].each do |n|
          Object.const_set(n, Class.new { def q; end; def z(k) = @z = k })
          names << Object.const_get(n)
        end
        ["あ<".encode("EUC-JP"), "é<", "f<x>", "\xFF<"].each do |n|
          names << Class.new { def q; end; def z(k) = @z = k }.set_temporary_name(n)
        end
        names << Class.new { def q; end; def z(k) = @z = k }
"##;

/// #3078: `rb_any_to_s` and what is built on it are in the encoding of
/// the class name.
#[test]
fn text_with_class_name_encoding() {
    run_test_once(&format!(
        r##"
        {CLASS_NAME_TEXT_PRELUDE}
        res = names.flat_map do |c|
          o = c.new
          def o.w = @w = self
          [enc(o.to_s), enc(o.inspect), enc(o.w.inspect)]
        end
        # An interpolation whose `to_s` answers no String.
        res += names.flat_map do |c|
          c.define_method(:to_s) {{ 1 }}
          o = c.new
          [enc("#{{o}}"), enc("a#{{o}}")]
        end
        c = Class.new
        res << enc(c.const_set(:D, Class.new).name) << enc(c::D.to_s)
        res << enc(c::D.const_set(:"É", Class.new).name)
        res
        "##
    ));
}

/// A path is read segment by segment: a broken one is reported when it is
/// reached, after the ones before it were looked up (#3095).
#[test]
fn const_path_with_a_broken_segment() {
    run_test_with_prelude(
        r##"
        b = "\xE3\x81"
        ["Azz::#{b}", "A::#{b}", "A::B::#{b}", b, "#{b}::A", "::#{b}", "A::Zz::#{b}", "A::b::#{b}", "#{b}:",
         "A::#{b}:x", "A::::#{b}", "a::#{b}", "A:#{b}", "B#{b}", "A::M#{b}::Q", "A::M::#{b}::a",
         "::Azz::#{b}", "A::M::", "A::#{b}::"].map { |s|
          [Object, A, CM].map { |r|
            [m{r.const_get(s)}, m{r.const_get(s, false)}, m{r.const_defined?(s)}, m{r.const_source_location(s)&.size}] } } +
        ["é".encode("UTF-16LE"), "\xff".dup.force_encoding("EUC-JP"), "A::\xff".dup.force_encoding("US-ASCII"),
         "A::\xff".b, "A::B\xff".b].map { |s|
          [m{Object.const_get(s)}, m{Object.const_defined?(s)}, m{Object.const_source_location(s)&.size}] }
        "##,
        r##"
        def m
          yield.inspect
        rescue Exception => e
          "#{e.class}: #{e.message.b}"
        end
        module A; B = 1; module M; end; end
        class CM; def self.const_missing(n) = A; end
        "##,
    );
}
