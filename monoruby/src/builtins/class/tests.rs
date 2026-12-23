use crate::tests::*;

/// The public `Class#allocate` carries the same inline generator as
/// `__builtin_allocate__`. The inline must keep CRuby semantics: a
/// user override (a different FuncId) is dispatched instead, a
/// singleton-class receiver raises TypeError (receiver-identity
/// guard), and a class without an allocator raises TypeError.
#[test]
fn class_allocate_inline() {
    run_test(
        r#"
        class A; end
        class B; def self.allocate; :overridden; end; end
        res = []
        res << A.allocate.class.to_s
        res << B.allocate.to_s
        res << (begin; Object.new.singleton_class.allocate; rescue TypeError => e; e.message; end)
        res << (begin; Integer.allocate; rescue TypeError => e; e.message; end)
        res
        "#,
    );
}

/// The frame-free `Foo.new` (`JitContext::inline_class_new`) emits the
/// allocation and the constructor as the *caller's* instructions, so
/// every semantic the trampoline used to carry has to survive without a
/// frame: strict arity, the receiver-identity guard that keeps
/// `o.singleton_class.new` raising, a user `initialize` that really
/// runs, and a re-`def` of `initialize` invalidating the compile.
#[test]
fn class_new_inline() {
    run_test(
        r#"
        class Empty; end
        class Point
          def initialize(x, y); @x = x; @y = y; end
          def to_a; [@x, @y]; end
        end
        res = []
        res << Empty.new.class.to_s
        res << Point.new(1, 2).to_a
        res << Point.new(1, 2).instance_variables
        res << (begin; Empty.new(1); rescue ArgumentError => e; e.class.to_s; end)
        res << (begin; Point.new(1); rescue ArgumentError => e; e.class.to_s; end)
        res << (begin; Empty.new.singleton_class.new; rescue TypeError => e; e.class.to_s; end)
        res
        "#,
    );
}

/// A `new` / `initialize` (re)definition after the site is hot must be
/// picked up: both are ordinary method definitions, so the site's
/// class-version guard is what stands behind the specialization.
#[test]
fn class_new_inline_redefinition() {
    run_test(
        r#"
        class C
          def initialize(x); @x = x; end
          def x; @x; end
        end
        res = []
        30.times { res << C.new(1).x }
        class C; def initialize(x); @x = x * 10; end; end
        30.times { res << C.new(1).x }
        class D
          def initialize(x); @x = x; end
        end
        def D.new(x); :custom; end
        30.times { res << D.new(1).to_s }
        res.uniq
        "#,
    );
}

/// A polymorphic `KS[i].new` site gets one PIC arm per receiver class,
/// each emitting its construction inline: every arm must build its own
/// class, pick up a later `initialize` redefinition in one class only,
/// and still raise for a singleton class reaching the site.
#[test]
fn class_new_inline_polymorphic() {
    run_test_once(
        r#"
        class Q1; def initialize(a, b); @a = a; @b = b; end; def v; [self.class.to_s, @a, @b]; end; end
        class Q2 < Q1; end
        class Q3 < Q1; def initialize(a, b); @a = b; @b = a; end; end
        class Q4 < Q1; end
        ks = [Q1, Q2, Q3, Q4]
        res = []
        40.times { |i| res << ks[i & 3].new(i, 1).v }
        class Q2; def initialize(a, b); @a = :redef; @b = b; end; end
        40.times { |i| res << ks[i & 3].new(i, 1).v }
        ks[3] = Q4.new(0, 0).singleton_class
        res << (begin; 40.times { |i| ks[i & 3].new(i, 1) }; rescue TypeError => e; e.message; end)
        res
        "#,
    );
}

/// Shapes the frame-free path must decline rather than mis-compile: a
/// constructor with a block, with keywords, with a splat, one that
/// calls `super`, and a class whose allocator is not the stock object
/// one.
#[test]
fn class_new_inline_declines() {
    run_test(
        r#"
        class Blocky
          def initialize; @r = block_given? ? yield : :none; end
          def r; @r; end
        end
        class Kw
          def initialize(a:, b: 2); @a = a; @b = b; end
          def to_a; [@a, @b]; end
        end
        class Base; def initialize(x); @x = x; end; end
        class Derived < Base
          def initialize(x); super(x + 1); end
          def x; @x; end
        end
        class MyArray < Array; end
        res = []
        30.times { res << Blocky.new { :blk }.r }
        30.times { res << Blocky.new.r }
        30.times { res << Kw.new(a: 1).to_a }
        30.times { res << Kw.new(**{a: 1, b: 3}).to_a }
        30.times { |i| res << Derived.new(i).x }
        args = [1, 2]
        class Pair; def initialize(a, b); @a = a; @b = b; end; def to_a; [@a, @b]; end; end
        30.times { res << Pair.new(*args).to_a }
        30.times { res << MyArray.new(2, 0).to_a }
        res.uniq
        "#,
    );
}

#[test]
fn test_class() {
    run_test("Time.superclass.to_s");
    run_test(
        r#"
        class A
          def f
            42
          end
        end
        A.new.f"#,
    );
    run_test(
        r#"
        class A
          class B
            def f
              42
            end
          end
        end
        A::B.new.f"#,
    );
}

#[test]
fn initializer() {
    run_test(
        r#"
        class A
          attr_accessor :w, :x, :y, :z
          def initialize(x,y,z)
            @w = 42
            @x = x
            @y = y
            @z = z
          end
        end
        a = A.new(7, 11, 17)
        [a.w, a.x, a.y, a.z]
        "#,
    );
    run_test_with_prelude(
        r##"
        $res = []
        C.new(1,2,3, a:1, b:2)
        $res
        "##,
        r##"
        class C
          def initialize(*a)
            $res << a.inspect
          end
        end
        "##,
    );
}

#[test]
fn inherited_callback() {
    run_test_once(
        r##"
        $res = []
        class A
          def self.inherited(subclass)
            $res << "inherited:#{subclass}"
          end
        end
        class B < A
        end
        $res
        "##,
    );
    run_test_once(
        r##"
        $res = []
        class A
          def self.inherited(subclass)
            $res << "inherited:#{subclass}"
          end
        end
        class B < A
        end
        class C < B
        end
        $res
        "##,
    );
}

#[test]
fn inherited_callback_class_new() {
    run_test(
        r##"
        $res = []
        class A
          def self.inherited(subclass)
            $res << "inherited"
          end
        end
        Class.new(A)
        $res
        "##,
    );
}

#[test]
fn class_new_block_runs_after_inherited_hook() {
    // `Class.new(sup) { block }` must fire `inherited` before yielding the block.
    run_test(
        r##"
        $res = []
        class D
          def self.inherited(sub)
            $res << "inherited:#{self}"
          end
        end
        k = Class.new(D) { $res << "block" }
        $res
        "##,
    );
}

#[test]
fn class_allocate_superclass_raises() {
    // Uninitialized class (from Class.allocate) must raise TypeError on #superclass.
    run_test_error("Class.allocate.superclass");
    // But BasicObject#superclass must still return nil (not raise).
    run_test("BasicObject.superclass.inspect");
}

#[test]
fn class_new_bypasses_user_allocate() {
    // User-level `def self.allocate` must NOT be called by Class#new
    // (CRuby uses an internal C-level allocator).
    run_test(
        r#"
        klass = Class.new do
          def self.allocate
            raise "allocate should not be called"
          end
        end
        instance = klass.new
        [instance.is_a?(klass), instance.class == klass]
        "#,
    );
    // But `klass.allocate` called directly still dispatches to user override.
    run_test_error(
        r#"
        klass = Class.new do
          def self.allocate
            raise "boom"
          end
        end
        klass.allocate
        "#,
    );
    // Built-in undef_allocate (e.g. Complex) must still prevent instantiation.
    run_test_error("Complex.new(1)");
    run_test_error("Rational.new(1)");
}

#[test]
fn class_dup_preserves_singleton_class() {
    // `def self.foo` on the original must survive `.dup`.
    run_test(
        r#"
        klass = Class.new do
          def hello; "hello"; end
          def self.message; "text"; end
        end
        d = klass.dup
        [d.new.hello, d.message]
        "#,
    );
    // `extend`-ed module must remain in the dup's singleton-class ancestor chain.
    run_test(
        r#"
        mod = Module.new do
          def greet; "hi"; end
        end
        klass = Class.new
        klass.extend(mod)
        d = klass.dup
        d.greet
        "#,
    );
    // Superclass singleton methods are still inherited through the dup.
    run_test(
        r#"
        sup = Class.new do
          def self.message; "text"; end
          def hello; "hello"; end
        end
        klass = Class.new(sup)
        d = klass.dup
        [d.new.hello, d.message]
        "#,
    );
}

#[test]
fn defined_scoped_const_via_self() {
    // `defined?(self::C)` must resolve the constant against the parent
    // expression (here: self, the receiver in the inherited hook).
    run_test(
        r##"
        $res = []
        parent = Class.new do
          def self.inherited(subclass)
            $res << defined?(self::C)
            $res << const_defined?(:C)
            $res << constants
          end
        end
        class parent::C < parent; end
        $res
        "##,
    );
    // `defined?` returns nil when the scoped constant is missing.
    run_test(
        r#"
        m = Module.new
        defined?(m::NOPE).inspect
        "#,
    );
}

#[test]
fn class_new() {
    // Class.new creates an anonymous class whose superclass is Object
    run_test("Class.new.superclass");
    // Class.new with explicit superclass
    run_test(
        r#"
            class A; end
            Class.new(A).superclass
            "#,
    );
    // Instance of anonymous class
    run_test(
        r#"
            k = Class.new
            k.new.is_a?(k)
            "#,
    );
    // Methods defined on anonymous class
    run_test(
        r#"
            k = Class.new
            k.define_method(:foo) { 42 }
            k.new.foo
            "#,
    );
    // Inherits methods from superclass
    run_test(
        r#"
            class A
              def greet; "hello"; end
            end
            k = Class.new(A)
            k.new.greet
            "#,
    );
    // Class.new with non-class argument raises TypeError
    run_test_error("Class.new(42)");
    run_test_error("Class.new(:sym)");
}

#[test]
fn class_new_with_block() {
    // Class.new with block yields the new class
    run_test(
        r#"
            k = Class.new { |c| c.define_method(:foo) { 42 } }
            k.new.foo
            "#,
    );
    // Block receives the anonymous class as argument
    run_test(
        r#"
            res = nil
            k = Class.new { |c| res = c }
            res == k
            "#,
    );
    // Class.new(superclass) with block
    run_test(
        r#"
            class A
              def greet; "hello"; end
            end
            k = Class.new(A) { def shout; "HI"; end }
            [k.new.greet, k.new.shout]
            "#,
    );
}

#[test]
fn class_with_parents() {
    run_test(
        r#"
        class A
            class B
                class C
                end
                $x = C
            end
        end
        $x
        "#,
    );
    run_test("Math::DomainError");
}

#[test]
fn alias_keyword() {
    run_test(
        r#"
            class Foo
              def bar; "bar"; end
              alias baz bar
            end
            Foo.new.baz
            "#,
    );
}

#[test]
fn alias_keyword_with_symbol() {
    run_test(
        r#"
            class Foo
              def bar; "bar"; end
              alias :baz :bar
            end
            Foo.new.baz
            "#,
    );
    run_test(
        r#"
            class Foo
              def bar; "bar"; end
              alias :'baz' bar
            end
            Foo.new.baz
            "#,
    );
    run_test(
        r#"
            class Foo
              def bar; "bar"; end
              alias :"baz" :bar
            end
            Foo.new.baz
            "#,
    );
}

#[test]
fn alias_keyword_interpolated_symbol() {
    run_test(
        r##"
            class Foo
              def bar; "bar"; end
              x = "baz"
              alias :"#{x}" bar
            end
            Foo.new.baz
            "##,
    );
    run_test(
        r##"
            class Foo
              def hello; "hello"; end
              alias greet :"hel#{"lo"}"
            end
            Foo.new.greet
            "##,
    );
    run_test(
        r##"
            class Foo
              def bar; "bar"; end
              x = "ba"
              y = "r"
              alias :"foo" :"#{x}#{y}"
            end
            Foo.new.foo
            "##,
    );
}

#[test]
fn alias_global_var() {
    // Aliasing a global variable to a special variable used to be
    // unsupported, but Phase C of the GvarTable refactor made it work
    // the same way as CRuby.
    run_test(
        r#"
            "hello world" =~ /world/
            alias $MATCH $&
            $MATCH
            "#,
    );
    run_test(
        r#"
            $a = 42
            alias $b $a
            $b
            "#,
    );
    run_test(
        r#"
            $a = 10
            alias $b $a
            $b = 99
            [$a, $b]
            "#,
    );
    // alias chain: $c -> $b -> $a
    run_test(
        r#"
            $a = 1
            alias $b $a
            alias $c $b
            $c = 42
            [$a, $b, $c]
            "#,
    );
}

#[test]
fn special_gvar_pre_post_match() {
    // Pre-match ($`), matched ($&), post-match ($') backed by hooked
    // getters in GvarTable.
    run_test(
        r#"
            "hello world" =~ /world/
            [$`, $&, $']
            "#,
    );
    run_test(
        r#"
            "abcXYZdef" =~ /XYZ/
            [$`, $&, $']
            "#,
    );
    // After a non-matching regex, all three reset to nil.
    run_test(
        r#"
            "foo" =~ /X/
            [$`, $&, $']
            "#,
    );
}

#[test]
fn special_gvar_nth_match() {
    // $1..$9 backed by hooked getter that parses the integer suffix
    // out of the IdentId at runtime.
    run_test(
        r#"
            "2024-04-11" =~ /(\d+)-(\d+)-(\d+)/
            [$1, $2, $3]
            "#,
    );
    // $~ is an alias-capable hooked variable (writing nil clears it).
    run_test(
        r#"
            "abc" =~ /(.)(.)(.)/
            alias $md $~
            $md.to_a
            "#,
    );
}

#[test]
fn special_gvar_load_path_aliases() {
    // `$:` should alias `$LOAD_PATH` (both backed by the same hooked
    // getter in GvarTable::init_builtin_gvars).
    run_test(
        r#"
            $LOAD_PATH.class == Array
            "#,
    );
    run_test(
        r#"
            $LOAD_PATH.equal?($:)
            "#,
    );
    // $LOADED_FEATURES has the right class and reflects the loaded
    // files. (Note: monoruby reconstructs a fresh array on each
    // access, so `equal?` against `$"` is NOT tested here.)
    run_test(
        r#"
            $LOADED_FEATURES.class == Array
            "#,
    );
    run_test(
        r#"
            $".class == Array
            "#,
    );
}

#[test]
fn special_gvar_program_name_alias() {
    // $PROGRAM_NAME is an alias of $0; assigning to one is visible
    // through the other.
    run_test(
        r#"
            $PROGRAM_NAME == $0
            "#,
    );
}

#[test]
fn special_gvar_match_data_clear_via_nil_assignment() {
    // `$~ = nil` is the one supported write to a hooked match data
    // variable; it must clear $~, $&, $', $`, and $1..$N.
    run_test(
        r#"
            "abc" =~ /(b)/
            $~ = nil
            [$~, $&, $', $`, $1]
            "#,
    );
}

#[test]
fn defined_hooked_special_vars() {
    // `defined?` consults GvarTable::defined_runtime, which treats
    // $~/$LOAD_PATH/$LOADED_FEATURES as always defined and treats
    // $&/$'/$`/$N as defined only when the underlying $~ has a
    // value (mirroring CRuby's BACK_REF / NTH_REF semantics).
    run_test(
        r#"
            [defined?($~), defined?($&), defined?($'), defined?($`),
             defined?($1), defined?($LOAD_PATH), defined?($:),
             defined?($LOADED_FEATURES), defined?($")]
            "#,
    );
    // After a successful match, $&/$'/$`/$N also become defined.
    run_test(
        r#"
            "abc" =~ /(b)/
            [defined?($&), defined?($'), defined?($`), defined?($1)]
            "#,
    );
    // But undefined names are still nil.
    run_test(
        r#"
            defined?($there_is_no_such_global_xxxxx)
            "#,
    );
}

#[test]
fn write_to_readonly_special_var_raises() {
    // Hooked variables registered with `setter == None` raise on
    // assignment, both directly...
    run_test_error(r#"$& = "x""#);
    run_test_error(r#"$' = "x""#);
    run_test_error(r#"$` = "x""#);
    run_test_error(r#"$1 = "x""#);
    run_test_error(r#"$LOAD_PATH = []"#);
}

#[test]
fn write_through_alias_to_readonly_raises() {
    // ...and via aliases. CRuby reports the alias name in the error
    // message; we don't necessarily match the message text, but we do
    // match the fact that it raises.
    run_test_error(
        r#"
            alias $ro_alias $&
            $ro_alias = "x"
            "#,
    );
}

#[test]
fn def_operator_dmul() {
    run_test(
        r#"
            class Foo
              def **(other)
                "pow #{other}"
              end
            end
            Foo.new ** 3
            "#,
    );
}

//#[test]
//fn def_operator_not() {
//    // Parsing `def !` is now supported; verify it doesn't cause a parse error.
//    run_test(
//        r#"
//        class Foo
//          def !
//            "negated"
//          end
//        end
//        !Foo.new
//        "#,
//    );
//}

#[test]
fn def_operator_unmatch() {
    // Parsing `def !~` is now supported; verify it doesn't cause a parse error.
    run_test(
        r#"
            class Foo
              def !~(other)
                "not match #{other}"
              end
            end
            Foo.new !~ /regex/
            "#,
    );
}

#[test]
fn class_allocate() {
    run_tests(&[
        "Class.allocate.class",
        "Class.allocate.is_a?(Class)",
        "String.allocate.class",
        r#"
            class Foo; end
            Foo.allocate.class
            "#,
        "Class.allocate.equal?(Class.allocate)",
        "Hash.allocate.class",
        "Hash.allocate.is_a?(Hash)",
        r#"
            class MyHash < Hash; end
            MyHash.allocate.class
            "#,
        "Array.allocate.class",
        r#"
            class MyArray < Array; end
            MyArray.allocate.class
            "#,
        "String.allocate.class",
        "String.allocate",
        r#"
            class MyString < String; end
            MyString.allocate.class
            "#,
        "Time.allocate.class",
        "Range.allocate.class",
        "Exception.allocate.class",
        r#"
            class MyError < StandardError; end
            MyError.allocate.class
            "#,
        "Regexp.allocate.class",
        "IO.allocate.class",
    ]);
    // allocator undefined for immediate classes
    run_test_error("NilClass.allocate");
    run_test_error("TrueClass.allocate");
    run_test_error("FalseClass.allocate");
    run_test_error("Symbol.allocate");
    // allocator undefined for special classes
    run_test_error("Proc.allocate");
    run_test_error("Method.allocate");
    run_test_error("UnboundMethod.allocate");
    run_test_error("Binding.allocate");
    run_test_error("Struct.allocate");
}

#[test]
fn unmatch_operator() {
    // Default !~ (negation of =~)
    run_tests(&[r#""hello" !~ /ell/"#, r#""hello" !~ /xyz/"#]);
    // Override both =~ and !~
    run_test(
        r#"
            class Bar
              def =~(other)
                "matched"
              end
              def !~(other)
                "custom not match"
              end
            end
            [Bar.new =~ "x", Bar.new !~ "x"]
            "#,
    );
    // Override only =~; default !~ should negate it
    run_test(
        r#"
            class Baz
              def =~(other)
                true
              end
            end
            Baz.new !~ "x"
            "#,
    );
}

#[test]
fn class_subclasses_count() {
    // `Class#subclasses` tracks every direct subclass. (This used to be
    // written with a thread pool; monoruby is single-threaded and no
    // longer runs Thread bodies, so it is expressed directly.)
    run_test(
        r#"
            superclass = Class.new
            200.times.map { Class.new(superclass) }
            superclass.subclasses.size
            "#,
    );
}

#[test]
fn class_subclasses_order_and_index() {
    // Newest first, as CRuby lists them; a class created after an
    // earlier query, one with an included module between it and its
    // superclass, and one whose superclass arrives late through
    // `initialize` are all found. Singleton classes and grandchildren
    // are not listed.
    run_test(
        r#"
            a = Class.new
            b = Class.new(a); c = Class.new(a)
            first = a.subclasses.map { |k| [b, c].index(k) }
            k = Class.allocate
            d = Class.new(a)
            m = Module.new
            e = Class.new(a) { include m }
            o = a.new; o.singleton_class
            g = Class.new(b)
            mid = a.subclasses.map { |x| [b, c, d, e].index(x) }
            k.send(:initialize, a)
            [first, mid, a.subclasses.map { |x| [b, c, d, e, k].index(x) },
             b.subclasses == [g], c.subclasses, g.subclasses]
            "#,
    );
}

#[test]
fn thread_new_returns_a_thread() {
    // monoruby is single-threaded: Thread.new stores the block but never
    // runs it, and blocking / observation APIs (#join, #value, #status,
    // ...) are intentionally undefined (they would only hang or lie).
    // Only the identity is meaningful.
    run_test(r#"Thread.new { 42 }.is_a?(Thread)"#);
    run_test(r#"Thread.current.equal?(Thread.current)"#);
}

#[test]
fn class_allocate_then_initialize() {
    // #2647: an uninitialized class cannot be inherited from, and a class
    // initialized after `Class.allocate` takes its superclass's allocator.
    run_test_once(
        r##"
        res = []
        c = Class.allocate
        res << (Class.new(c) rescue [$!.class, $!.message])
        res << (Class.allocate.send(:initialize, c) rescue [$!.class, $!.message])
        c.send(:initialize, String)
        res << c.superclass << c.new << c.new.class.equal?(c) << c.new("ab").size
        d = Class.allocate
        d.send(:initialize)
        res << d.new.class.equal?(d) << d.superclass
        e = Class.allocate
        e.send(:initialize, Array)
        res << e.new << e.new(2, 1) << e.new.class.equal?(e)
        f = Class.allocate
        f.send(:initialize, Class.new(Hash))
        res << f.new << Class.new(c).new("x")
        # The rest of what `Class.new` does: the superclass's singleton
        # methods, the `inherited` hook and the block.
        base = Class.new do
          def self.cm = :cm
          def self.name = "base"
          def self.inherited(k) = ($inherited_by = k; super)
        end
        g = Class.allocate
        res << g.name
        g.send(:initialize, base) { def hi = :hi }
        res << g.cm << g.name << $inherited_by.equal?(g) << g.new.hi
        res << g.singleton_class.superclass.equal?(base.singleton_class)
        res << c.try_convert("a") << e.try_convert([1])
        i = Class.allocate
        i.send(:initialize, Integer)
        res << (i.new rescue $!.class)
        res
        "##,
    );
}
