extern crate monoruby;
use monoruby::tests::*;

#[test]
fn bare_regexp_in_conditional_matches_lastline() {
    // A regexp literal in a conditional matches `$_` implicitly
    // (prism's MatchLastLineNode), setting `$~` — including the
    // interpolated form.
    run_test_once(
        r#"
        $_ = "hello"
        res = []
        res << (/ell/ ? :match : :nomatch)
        res << (/xyz/ ? :match : :nomatch)
        x = "ll"
        res << (/he#{x}/ ? :match : :nomatch)
        res << $~[0]
        res
        "#,
    );
}

#[test]
fn splat_calls_to_a_on_basic_object() {
    // The splat coercion falls back to a raw `to_a` lookup when the
    // object has no `respond_to?` (a bare BasicObject) — CRuby's
    // rb_check_funcall still calls it. Objects without `to_a` wrap.
    run_test_once(
        r#"
        splat = BasicObject.new
        def splat.to_a; [2, 3, 4]; end
        a = [1, *splat]
        o = Object.new
        [a.size, a[1], a[3], [9, *o].size, [*nil]]
        "#,
    );
}

#[test]
fn sclass_return_exits_enclosing_method() {
    // `return` in a singleton-class body returns from the method
    // executing the sclass expression (CRuby), including through a
    // block, and still runs the sclass path when no return triggers.
    run_test_once(
        r#"
        def m1
          obj = Object.new
          class << obj
            return :inner
          end
          :outer
        end
        def m2
          obj = Object.new
          # A class body opens a fresh local scope, so gate on a global.
          class << obj
            return :early if $sclass_flag
          end
          :late
        end
        $sclass_flag = true
        a = m2
        $sclass_flag = false
        b = m2
        [m1, a, b]
        "#,
    );
}

#[test]
fn redo_runs_pending_ensures() {
    // `redo` exits the begin/ensure regions it is written inside —
    // their ensure bodies run before the body restarts, both in a
    // block (no local loop) and in a `while` loop.
    run_test_once(
        r#"
        r = []
        c = {}
        [1, 2, 3].each do |i|
          begin
            r << i * 10
            redo if c[i].nil? && i == 1 && (c[i] = true)
          ensure
            r << i * 100
          end
        end
        w = []
        done = false
        i = 0
        while i < 2
          i += 1
          begin
            w << i
            unless done
              done = true
              redo
            end
          ensure
            w << -i
          end
        end
        [r, w]
        "#,
    );
}

#[test]
fn yield_reaches_lexical_home_through_escaped_frames() {
    // `yield` / `block_given?` in a define_method body (and in a Proc
    // whose defining method has returned) refer to the block of the
    // lexical home method — the call-site block of the defined method
    // is ignored, and the home's block survives frame escape via
    // handler materialization.
    run_test_once(
        r#"
        res = []
        class Y
          def self.define_deep(&blk)
            define_method('deep') do |v|
              yield v
            end
          end
          define_deep { |v| v * 2 }
        end
        res << Y.new.deep(2)
        class Z
          define_method(:bg) { block_given? }
        end
        res << (Z.new.bg { :ignored })
        def esc
          proc { yield }
        end
        res << esc { :from_block }.call
        def escl
          lambda { yield }
        end
        res << escl { :lam }.call
        def make_proc
          Proc.new { yield }
        end
        def with_block
          make_proc { 99 }
        end
        res << with_block.call
        res
        "#,
    );
}

#[test]
fn return_in_ensure_supersedes_and_swallows() {
    // A `return` in an ensure body supersedes the in-flight return
    // (running the *outer* ensure bodies, whose returns supersede
    // again), and swallows an in-flight exception — restoring `$!` to
    // its value at region entry.
    run_test_once(
        r#"
        $pad = []
        def f
          begin
            begin
              $pad << :inner_begin
              return :inner_begin
            ensure
              $pad << :inner_ensure
              return :inner_ensure
            end
          ensure
            $pad << :outer_ensure
            return :outer_ensure
          end
        end
        r1 = f
        def g
          begin
            raise "x"
          ensure
            $pad << :before_return
            return :swallowed
          end
        end
        r2 = g
        [r1, r2, $!, $pad]
        "#,
    );
}

#[test]
fn eigenclass_tower() {
    // MRI's full eigenclass tower: a meta-metaclass is classed by the
    // meta-metaclass of Class, methods on an ancestor's meta-metaclass
    // dispatch through `singleton_class` (which, like MRI's
    // rb_singleton_class, ensures the exposed eigenclass belongs to
    // its own eigenclass), and `class << obj` re-linking still works.
    run_test_once(
        r#"
        module MM
          class C
            class << self
              class << self
                def ham; 'iberico'; end
              end
            end
          end
          class D < C; end
          class A; end
        end
        res = [MM::D.singleton_class.ham]
        res << MM::A.singleton_class.singleton_class.is_a?(Class.singleton_class.singleton_class)
        class << Class
          def self.ex_cm; :cm; end
        end
        res << MM::A.singleton_class.singleton_class.respond_to?(:ex_cm)
        def metaclass_of(obj)
          class << obj; self; end
        end
        class BB; def self.cheese; 'stilton'; end; end
        metaclass_of(metaclass_of(BB)).send(:define_method, :cheese) { 'gouda' }
        res << metaclass_of(BB).cheese
        res << BB.cheese
        res
        "#,
    );
}

#[test]
fn interpolation_and_eval_source_encoding() {
    // Interpolation seeds its result from the source encoding and
    // negotiates each piece like `<<` (raising CompatibilityError on
    // an incompatible mix); an eval'd string with no magic comment
    // contributes its own encoding as the source encoding.
    run_test_once(
        r##"
        res = []
        res << eval('"a#{"b"}c"'.dup.force_encoding("us-ascii")).encoding.to_s
        res << eval("__ENCODING__".dup.force_encoding("us-ascii")).to_s
        res << eval("# encoding: utf-8\n__ENCODING__".dup.force_encoding("us-ascii")).to_s
        a = "あ"
        b = "\xff".dup.force_encoding "binary"
        begin
          "#{a} #{b}"
        rescue Encoding::CompatibilityError => e
          res << e.message
        end
        res << "x#{"あ"}".encoding.to_s
        res
        "##,
    );
}

#[test]
fn symbol_literal_takes_source_encoding() {
    // A non-ASCII symbol literal in a binary-encoded source reports
    // ASCII-8BIT and is a distinct symbol from the same bytes in a
    // UTF-8 source (per-(bytes, encoding) identity — CRuby).
    run_test_once(
        r##"
        require "tmpdir"
        path = File.join(Dir.tmpdir, "mrb_binsym_#{Process.pid}.rb")
        File.binwrite(path, (+"# encoding: binary\n").force_encoding("binary") +
          "$binsym = :il_était\n".b +
          "$binsym_frozen = [:il_était].first\n".b)
        load path
        File.delete(path)
        utf8 = :il_était
        [$binsym.encoding.name, $binsym.to_s.bytes,
         $binsym_frozen.encoding.name,
         utf8.encoding.name, ($binsym == utf8)]
        "##,
    );
}

#[test]
fn eval_cref_semantics() {
    // Class-variable and constant crefs of receiver-anchored string
    // evals: class_eval sees the module's cvars; instance_eval skips
    // its singleton cref for cvars (caller's scope wins) but checks
    // the receiver's class for constants between the singleton class
    // and the caller's lexical scopes; a `class << obj` body at the
    // toplevel has no cvar scope at all.
    run_test_once(
        r##"
        $r = []
        m = Module.new
        $r << m.class_eval("@@cv1 = 39; @@cv1")
        class ECS_Recv; FOO9 = :receiver_class; end
        module ECS_CS
          @@cv2 = :caller
          FOO9 = :caller_class
          class C
            def get_const(obj) = obj.instance_eval("FOO9")
            def get_cvar(obj) = obj.instance_eval("@@cv2") rescue :err
          end
        end
        $r << ECS_CS::C.new.get_const(ECS_Recv.new)
        # The defined? probe takes the same blended route.
        recv = ECS_Recv.new
        $r << recv.instance_eval("defined?(FOO9)")
        $r << recv.instance_eval("defined?(NOT_DEFINED_ANYWHERE9)").inspect
        $r << recv.instance_eval("FOO9") rescue $r << :e1
        obj2 = Object.new
        begin
          class << obj2
            @@cv3 = 1
          end
          $r << :sclass_ok
        rescue RuntimeError => e
          $r << e.message
        end
        $r
        "##,
    );
}

#[test]
fn pattern_matching_desugar() {
    // case/in, `expr => pat`, and `expr in pat` are desugared in the
    // prism lowerer to ===/deconstruct/deconstruct_keys calls, local
    // bindings, and NoMatchingPatternError raises. run_test warms the
    // JIT, so the generated code is exercised in both tiers.
    run_test(
        r##"
        $r = []
        # array / find / hash / alternation / pin / capture / guard
        [[0, 1, 2], {name: "Alice", age: 30}, 5, [1, 2, 3, 4, 5], "s"].each do |v|
          case v
          in [0, *rest]
            $r << [:arr, rest]
          in {name: String => n, age: Integer => a}
            $r << [:hash, n, a]
          in Integer | Float if v > 4
            $r << :num
          in [*pre, 3, *post]
            $r << [:find, pre, post]
          in String => s
            $r << [:str, s]
          end
        end
        # one-line forms
        $r << (1 in Integer)
        $r << ({a: 1} in {a: 0.. => x})
        {b: 7} => {b:}
        $r << b
        # pin expression, deconstruct_keys arguments, **rest
        obj = Object.new
        def obj.deconstruct_keys(keys)
          $r << keys
          {a: 1, b: 2, c: 3}
        end
        case obj
        in {a: ^(2 - 1), **rest}
          $r << rest
        end
        # exhaustion raises with the subject's inspect in the message
        begin
          case [9, 9]
          in [0]
          end
        rescue NoMatchingPatternError => e
          $r << e.message.include?("[9, 9]")
        end
        # deconstruct is cached across branches of one case, but the
        # cache resets between executions of the enclosing loop
        $decon_calls = 0
        arr = Object.new
        def arr.deconstruct
          $decon_calls += 1
          [1]
        end
        2.times do
          case arr
          in [0]
            $r << :zero
          in [1, *]
            $r << :one
          end
        end
        $r << $decon_calls
        # nested patterns and variable scope after the case
        case {status: [:ok, 200]}
        in {status: [Symbol => s, Integer => code]} if code < 300
          $r << [s, code]
        end
        $r
        "##,
    );
}

#[test]
fn sclass_constants_resolve_per_object() {
    // A `def` inside `class << obj` shares its iseq across executions
    // while each execution owns a distinct singleton class. Constant
    // lookup must use the *runtime* cref (the receiver's singleton
    // class / the per-execution nested class), not the last-stamped
    // static one — including through the inline constant cache and
    // the JIT (run_test warms both).
    run_test(
        r##"
        $r = []
        # Constants stored directly in the singleton class.
        2.times do |i|
          $i = i
          obj = Object.new
          class << obj
            CONST = ($i + 1)
            def foo
              CONST
            end
          end
          10.times { $r << obj.foo }
        end
        # A class nested inside `class << obj` is distinct per
        # execution; its methods must see their own class's constants.
        $classes = []
        2.times do |i|
          $i = i
          obj = Object.new
          class << obj
            class X
              $classes << self
              CONST2 = ($i + 1)
              def foo
                CONST2
              end
            end
            10.times { $r << X.new.foo }
          end
        end
        $r << ($classes[0] != $classes[1])
        # A singleton def (`def a.meth`) still resolves through its
        # lexical scope, not the receiver's ancestry.
        module CSPO_M
          CONST3 = :lexical
          class CSPO_A
            CONST3 = :receiver
          end
          a = CSPO_A.new
          def a.bar; CONST3; end
          CSPO_OBJ = a
        end
        10.times { $r << CSPO_M::CSPO_OBJ.bar }
        $r
        "##,
    );
}

#[test]
fn sclass_constants_cover_lookup_paths() {
    // Exercises every runtime-cref recovery path: `defined?` (the
    // probe/check-constant route), the ancestor-chain fallback when
    // the constant lives on the receiver's class rather than the
    // lexical scope, `def self.f` inside a class nested under
    // `class << obj` (owner is the metaclass, cref is the attached
    // class), and three receivers interleaved so the JIT compiles
    // against a constant cache filled for a different self class.
    run_test(
        r##"
        $r = []
        TOPC9 = :top
        # defined?(CONST) resolves through the runtime cref too. The
        # calls happen AFTER the loop so the earlier receivers see a
        # stale static stamp. The TOPC9 probe misses the singleton
        # class and walks out to the enclosing lexical scope.
        dobjs = []
        2.times do |i|
          $i = i
          obj = Object.new
          class << obj
            CONST_D = $i + 10
            def dcheck
              [defined?(CONST_D), CONST_D, defined?(TOPC9)]
            end
          end
          dobjs << obj
        end
        10.times { dobjs.each { |o| $r << o.dcheck } }
        # Lexical miss falls back to the runtime singleton class's
        # ancestors: the constant lives on each receiver's class. A
        # body-level read takes the same route without any `def`.
        class CCLP_A; CONST_F = :a; end
        class CCLP_B; CONST_F = :b; end
        fobjs = [CCLP_A.new, CCLP_B.new]
        fobjs.each do |obj|
          class << obj
            $r << CONST_F
            def fb; CONST_F; end
          end
        end
        10.times { fobjs.each { |o| $r << o.fb } }
        # `def self.f` in a class nested under `class << obj`: the
        # method's owner is the metaclass, but constants resolve in
        # the attached per-execution class.
        $classes2 = []
        2.times do |i|
          $i = i
          obj = Object.new
          class << obj
            CONST_OUTER = :o
            class Y
              $classes2 << self
              CONST_S = $i + 100
              def self.sfoo
                # The probe misses Y and hits the enclosing singleton
                # class, one lexical level out.
                [CONST_S, defined?(CONST_OUTER)]
              end
            end
          end
        end
        10.times { $classes2.each { |c| $r << c.sfoo } }
        $r << ($classes2[0] != $classes2[1])
        # `||=` on a constant in the body takes the definedness-check
        # route; re-opening the same singleton class hits its cache.
        qobj = Object.new
        3.times do
          class << qobj
            CONST_Q ||= :q
            $r << CONST_Q
          end
        end
        # Three receivers interleaved: the constant cache flips
        # between self classes while each method body gets JIT
        # compiled, forcing the cache-key mismatch recompile path.
        objs = []
        3.times do |i|
          $i = i
          o = Object.new
          class << o
            CONST_J = $i
            def jfoo; CONST_J; end
          end
          objs << o
        end
        30.times { objs.each_with_index { |o, i| $r << (o.jfoo == i) } }
        $r
        "##,
    );
}

#[test]
fn binary_source_bytes_survive_load_and_eval() {
    // The source pipeline carries raw bytes: a `# encoding: big5`
    // source whose literals hold non-UTF-8 bytes round-trips through
    // `load` and `eval` without mangling, and the literal takes the
    // declared encoding.
    run_test_once(
        r##"
        require "tmpdir"
        path = File.join(Dir.tmpdir, "mrb_bytes_magic_#{Process.pid}.rb")
        src = (+"# encoding: big5\n").force_encoding("binary") +
              "$bytes_result = '\xA7A\xA6n'.bytes\n".b +
              "$enc_result = '\xA7A'.encoding.to_s\n".b
        File.binwrite(path, src)
        load path
        r1 = [$bytes_result, $enc_result]
        code = File.read(path, encoding: "utf-8")
        $bytes_result = nil
        eval(code)
        r2 = $bytes_result
        File.delete(path)
        [r1, r2]
        "##,
    );
}

#[test]
fn zsuper_with_literal_block_forwards_arguments() {
    // `super { ... }` (no argument list) must forward the enclosing
    // method's positional and keyword arguments implicitly and only
    // override the block — the shape ActiveRecord's
    // Migration::Current#create_table relies on. Regression: the
    // literal block used to demote the call to an explicit-args super
    // with an empty argument list.
    run_test_once(
        r#"
        class ZsBase
          def m(*a, **k, &b)
            [a, k, b ? b.call : nil]
          end
          def n(x) = yield(x)
        end
        class ZsSub < ZsBase
          def m(*a, **k)
            super { 99 }
          end
          def n(x)
            super { |v| v * 2 }
          end
        end
        [ZsSub.new.m(1, 2, x: 3), ZsSub.new.n(21)]
        "#,
    );
    // `super()` — explicit empty parens — is distinct: it passes NO
    // arguments (with or without a block).
    run_test_once(
        r#"
        class ZpBase
          def q(*a) = a
          def r(*a) = [a, block_given? ? yield : nil]
        end
        class ZpSub < ZpBase
          def q(x) = super()
          def r(x) = super() { :blk }
        end
        [ZpSub.new.q(5), ZpSub.new.r(6)]
        "#,
    );
}

#[test]
fn dot_called_operator_with_dots_forwarding() {
    // `recv.+(...)` / `recv.[](...)` — an explicit dot call of an
    // operator method whose arguments are `...`-forwarded (the shape
    // ActiveSupport's `delegate :+, to: :records` generates). The empty
    // static argument list used to make the parser treat `.+` as unary
    // `+@` (and `.[]` as a zero-element Index), losing the forwarded
    // arguments.
    run_test_once(
        r#"
        class Wrap
          def initialize(a) = @a = a
          def +(...)
            @a.+(...)
          end
          def [](...)
            @a.[](...)
          end
          def -(other) = @a - other
        end
        w = Wrap.new([1, 2, 3])
        [w + [4], w[0], w - [2]]
        "#,
    );
}

#[test]
fn main_context_stack_budget_allows_deep_recursion() {
    // The primary context's Ruby-frame stack budget is 1 MiB (formerly
    // 64 KiB, which ActiveRecord's require chain outgrew — the nested
    // Kernel#require frames alone overflowed it). ~2000 nested frames
    // must complete like CRuby. Fiber contexts keep their own 64 KiB
    // budget (bounded by their 256 KiB stack allocations).
    run_test_once("def __deep(n) = n == 0 ? 0 : 1 + __deep(n - 1); __deep(2000)");
    // Runaway recursion must still be caught by the stack guard (the
    // exact depth differs from CRuby, so no differential comparison).
    run_test_error("def __inf(n) = __inf(n + 1); __inf(0)");
}

#[test]
fn module_def_in_class_eval_block_uses_def_site_lexical_scope() {
    // A `module X; end` inside a block run via `class_eval(&blk)` defines
    // X under the *block's* lexical scope, regardless of what class body
    // the class_eval call itself is executing under. Regression: when the
    // include ran inside another class body (ActiveRecord::Base including
    // SignedId, whose Concern `included do ... end` block defines a module
    // and prepends it two lines later), the runtime class-context stack
    // leaked the outer body's cref through the block boundary, landing the
    // constant on the receiver where the following lexical reference could
    // not see it.
    run_test_once(
        r#"
        module CrefMixin
          BLK = proc do
            module DefinedInBlock
              def hello = :hi
            end
            singleton_class.prepend DefinedInBlock
          end
          def self.append_features(base)
            super
            base.class_eval(&BLK)
          end
        end
        class CrefTop; end
        CrefTop.include(CrefMixin)
        r = [CrefTop.hello, CrefMixin.const_defined?(:DefinedInBlock, false),
             CrefTop.const_defined?(:DefinedInBlock, false)]
        CrefMixin.send(:remove_const, :DefinedInBlock)
        class CrefBody
          include CrefMixin
        end
        r + [CrefBody.hello, CrefMixin.const_defined?(:DefinedInBlock, false),
             CrefBody.const_defined?(:DefinedInBlock, false)]
        "#,
    );
    // Constant assignment in a class_eval'd block follows the same rule
    // (the classic "use const_set if you mean the receiver" gotcha).
    run_test_once(
        r#"
        class CaRecv; end
        module CaHome
          BLK = proc { CONST_IN_BLOCK = 42 }
        end
        class CaOuter
          CaRecv.class_eval(&CaHome::BLK)
        end
        [CaHome.const_defined?(:CONST_IN_BLOCK, false),
         CaRecv.const_defined?(:CONST_IN_BLOCK, false),
         CaOuter.const_defined?(:CONST_IN_BLOCK, false)]
        "#,
    );
}

#[test]
fn accessor_reached_through_forwarding_calls_the_wrapper() {
    // `delegate` (ActiveSupport) makes `def name(...) = target.name(...)`;
    // when `name` is an attr/Struct reader, the hot site has a splat, a
    // `**` and a block argument. Such a site calls the accessor's wrapper
    // (it used to deopt on every call); the wrapper binds the arguments
    // as the VM does, so an empty forward reads the ivar and a non-empty
    // one raises ArgumentError.
    run_test(
        r#"
        class FwdR
          attr_reader :options
          attr_writer :w
          def initialize = @options = {a: 1}
          def get_w = @w
        end
        FwdS = Struct.new(:x, :y)
        class FwdD
          def initialize(r, s) = (@r = r; @s = s)
          def options(...) = @r.options(...)
          def opts2(*a, **k, &b) = @r.options(*a, **k, &b)
          def sx(*a, **k, &b) = @s.x(*a, **k, &b)
          def blk = @r.options { 1 }
          def bad(*a) = @r.options(*a)
        end
        r = FwdR.new
        s = FwdS.new(1, 2)
        d = FwdD.new(r, s)
        res = [d.options, d.opts2, d.blk, d.sx]
        res << (d.bad(1) rescue $!.message)
        res << (d.opts2(1, 2) rescue $!.message)
        res << (d.sx(1) rescue $!.message)
        res << (d.opts2(k: 1) rescue $!.message)
        res << d.opts2 { :ignored }
        res
        "#,
    );
}

#[test]
fn accessor_called_with_wrong_arity_does_not_abort_jit() {
    // A callsite that resolves to an attr_reader/attr_writer but does not
    // have the canonical accessor shape (extra argument, block, ...) is a
    // legal program that raises ArgumentError (or ignores the block) at
    // runtime. The JIT's inline accessor lowering used to assert on the
    // shape and abort the whole process once the site got hot
    // (ActiveRecord's method_missing machinery probes accessor-named
    // methods with arguments). Warm the sites past the JIT threshold.
    run_test_once(
        r#"
        class AccArity
          attr_reader :x
          attr_writer :y
          def initialize = @x = 7
        end
        a = AccArity.new
        r = []
        30.times do
          r << (a.x(1) rescue :argerr)
          r << (a.x { :blk })
          r << (a.send(:y=, 1, 2) rescue :argerr2)
        end
        r.uniq
        "#,
    );
    // Cover every guard arm through the shape that actually reaches the
    // JIT's FuncKind dispatch (and originally tripped the asserts in
    // ActiveRecord): a *polymorphic* callsite inside a hot method, where
    // one receiver class resolves the name to a plain method (keeping the
    // site cached and compiling) and the other to an attr/Struct accessor
    // whose callsite shape is non-canonical. Writer names cannot be
    // direct-called with extra shapes, so those go through aliases.
    run_test_once(
        r#"
        class PolyPlain
          def m(x) = x + 10
          def mb(&b) = :plain_mb
          def wm(*a) = a.size
          def sg(x) = x - 1
          def sw(*a) = :plain_sw
        end
        class PolyAcc
          attr_reader :m, :mb
          attr_writer :w
          alias wm w=
          def initialize
            @m = 7
            @mb = 8
          end
        end
        struct_cls = Struct.new(:sg) do
          alias sw sg=
        end
        objs = [PolyPlain.new, PolyAcc.new, PolyPlain.new, struct_cls.new(5)]
        def drive(o)
          pr = proc { :block_arg }
          r = []
          r << (o.m(1) rescue :reader_arity) if o.respond_to?(:m)
          r << (o.mb { :blk }) if o.respond_to?(:mb)
          r << (o.mb(&pr)) if o.respond_to?(:mb)
          r << (o.wm(1, 2) rescue :writer_arity) if o.respond_to?(:wm)
          r << (o.sg(3) rescue :struct_reader_arity) if o.respond_to?(:sg)
          r << (o.sw(4) { :blk } rescue :struct_writer_block) if o.respond_to?(:sw)
          r
        end
        out = []
        40.times { |i| out << drive(objs[i % objs.size]) }
        out.uniq
        "#,
    );
}

#[test]
fn random_formatter_wiring() {
    // CRuby wires the (initially method-less) Random::Formatter module into
    // Random at boot; requiring `random/formatter` (directly or via
    // securerandom) fills it in. Seeded output must match CRuby bit-for-bit
    // (same MT stream through the same vendored `choose`).
    run_test_once(
        r#"
        before = Random.respond_to?(:alphanumeric)
        require "random/formatter"
        res = [before,
               Random.ancestors.include?(Random::Formatter),
               Random.new(42).alphanumeric(12),
               Random.new(7).hex(8),
               Random.new(1).base64(6),
               Random.alphanumeric(8).size]
        require "securerandom"
        res << SecureRandom.alphanumeric(9).size
        res << SecureRandom.random_number(100).between?(0, 99)
        res << (SecureRandom.random_number.is_a?(Float))
        res << SecureRandom.uuid.size
        res
        "#,
    );
    // #2338: `Random::Formatter#random_number` / `#rand` take a Range, and
    // a limit that gives no value falls back to a float in [0, 1).
    run_test_once(
        r#"
        require "securerandom"
        def t; yield; rescue => e; [e.class, e.message]; end
        res = []
        res << t { (11...13).cover?(SecureRandom.random_number(11...13)) }
        res << t { SecureRandom.random_number(12345678901234567890..12345678901234567895)
                     .between?(12345678901234567890, 12345678901234567895) }
        res << t { SecureRandom.random_number(0.6..0.9).between?(0.6, 0.9) }
        res << t { SecureRandom.random_number(-5).class }
        res << t { SecureRandom.random_number(-0.5).class }
        res << t { SecureRandom.rand(11...13).class }
        res << t { SecureRandom.random_number("x") }
        res << t { SecureRandom.random_number(0).class }
        res << t { SecureRandom.random_number(1..0).class }
        res << t { SecureRandom.random_number(1...1).class }
        res << t { SecureRandom.random_number(1.0..1.0) }
        res << t { SecureRandom.random_number(1..) }
        res << t { SecureRandom.random_number(Float::NAN) }
        res << t { SecureRandom.random_number(-Float::MAX..Float::MAX).class }
        res << t { SecureRandom.random_number(2**70).class }
        res << t { SecureRandom.random_number(-(2**70)).class }
        res << t { SecureRandom.random_number(1.5r) }
        res << t { SecureRandom.random_number("a".."c") }
        res << t { 1000.times.map { SecureRandom.random_number(3..5) }.uniq.sort }
        res << t { 1000.times.map { SecureRandom.random_number(3...5) }.uniq.sort }
        res
        "#,
    );
    // The Cipher error class ActiveRecord::Encryption rescues.
    run_test_once(
        r#"
        require "openssl"
        [OpenSSL::Cipher::CipherError < OpenSSL::OpenSSLError,
         OpenSSL::Cipher::CipherError < StandardError]
        "#,
    );
}

#[test]
fn protected_call_checks_defining_class_not_receiver_class() {
    // CRuby permits a receiver-qualified protected call when the caller's
    // self is_a? the method's DEFINING class/module — not the receiver's
    // class. Sibling subclasses and module-defined protected methods are
    // where the two rules diverge (ActiveRecord::Calculations'
    // `aggregate_column` is called across Relation subclasses this way).
    run_test_once(
        r#"
        class ProtBase
          protected def prot; :ok; end
        end
        class ProtA < ProtBase; end
        class ProtB < ProtBase
          def call_on(other) = other.prot
        end
        module ProtM
          protected def mprot; :mod_ok; end
        end
        class ProtC; include ProtM; end
        class ProtD
          include ProtM
          def call_on(other) = other.mprot
        end
        res = [ProtB.new.call_on(ProtA.new), ProtD.new.call_on(ProtC.new)]
        res << (begin; ProtA.new.prot; rescue NoMethodError => e; e.class.to_s; end)
        res << (begin; Object.new.instance_eval { ProtA.new.prot }; rescue NoMethodError => e; e.class.to_s; end)
        res
        "#,
    );
}

#[test]
fn const_reassignment_reaches_specialized_bodies() {
    // A constant folded into a JIT-specialized (inlined) callee must observe
    // a later reassignment: the const-version guard in the specialized body
    // recompiles the entry via its idx (GuardConstVersionSpecialized) and
    // side-exits, so the next call folds the new value.
    run_test_once(
        r#"
        SPECIALIZED_CONST_K = 7
        def specialized_const_callee
          SPECIALIZED_CONST_K * 2
        end
        def specialized_const_driver
          s = 0
          30.times { s += specialized_const_callee }
          s
        end
        a = specialized_const_driver
        Object.send(:remove_const, :SPECIALIZED_CONST_K)
        SPECIALIZED_CONST_K = 40
        b = specialized_const_driver
        c = specialized_const_driver
        [a, b, c]
        "#,
    );
}

#[test]
fn end_block_registers_at_exit() {
    // `END { ... }` desugars through an `at_exit` registration (the
    // ArgList::with_block constructor path). The block runs at process
    // exit, after the harness's final `p`, so the compared value is
    // unaffected.
    run_test_once("END { }; :done");
}

#[test]
fn builtin_subclass_initialize_hash_time_range() {
    // Hash.new / Time.new / Range.new route through the generic
    // `Class#new`, so subclass-overridden `initialize` — including keyword
    // parameters — is dispatched. Previously Hash/Time rejected the
    // keywords at their builtin `new` boundary, and Range silently folded
    // the keyword hash into the third positional slot (the `exclude_end`
    // flag), yielding `1...5` instead of `1..5`.
    run_test_once(
        r#"
        class KwHash < Hash
          attr_reader :opt
          def initialize(opt: nil)
            super()
            @opt = opt
          end
        end
        class KwRange < Range
          attr_reader :opt
          def initialize(a, b, opt: nil)
            super(a, b)
            @opt = opt
          end
        end
        class KwTime < Time
          attr_reader :opt
          def initialize(opt: nil)
            super(2020, 1, 2, 3, 4, 5, "+00:00")
            @opt = opt
          end
        end
        h = KwHash.new(opt: 1)
        r = KwRange.new(1, 5, opt: 2)
        t = KwTime.new(opt: 3)
        [h.opt, h.class.name, r, r.opt, r.to_a, t.year, t.utc_offset, t.opt]
        "#,
    );
}

#[test]
fn range_new_semantics_via_class_new() {
    // Direct Range instances come out frozen; subclass instances don't.
    // A second `initialize` raises NameError (unfrozen subclass) or
    // FrozenError (frozen direct instance); incomparable endpoints raise
    // ArgumentError; `allocate` + `initialize` matches `Range.new`.
    run_test_once(
        r#"
        sub = Class.new(Range)
        errs = []
        begin; sub.new(1, 2).send(:initialize, 3, 4); rescue => e; errs << [e.class.to_s, e.message]; end
        begin; Range.new(1, 2).send(:initialize, 3, 4); rescue => e; errs << e.class.to_s; end
        begin; Range.new(1, Object.new); rescue => e; errs << e.class.to_s; end
        alloc = Range.allocate
        alloc.send(:initialize, 5, 6)
        [Range.new(1, 2), Range.new(1, 2).frozen?, Range.new(1, 2, true),
         sub.new(1, 2).frozen?, (1..2).frozen?, alloc, alloc.frozen?] + errs
        "#,
    );
    // Hash defaults / default procs / capacity: still work through the
    // Class#new route.
    run_test_once(
        r#"
        [Hash.new(9)[:missing], Hash.new { |h, k| "d-#{k}" }[:k],
         Hash.new(capacity: 8), Class.new(Hash).new(7).default]
        "#,
    );
    // Time.new positional forms (offset-explicit, so the expectation is
    // timezone-independent) still work through the Class#new route.
    run_test_once(
        r#"
        t = Time.new(2020, 1, 2, 3, 4, 5, "+09:00")
        [t.year, t.month, t.day, t.hour, t.utc_offset, Time.new(2020, 1, 1, in: "+09:00").utc_offset]
        "#,
    );
}

#[test]
fn and_assignment_target_read_by_rhs() {
    // `x = a && b`: the truthy value of `a` must not be visible to `b`
    // through `x` (the target was used as the scratch register, so
    // `name = MAPPING[name] && MAPPING[name][variant]` looked the hash
    // up with itself as the key).
    run_test(
        r#"
        def f(x)
          x = (x + 1) && (x + 1)
          x
        end
        def g(x)
          x = x + 1 && x + 1
          x
        end
        def h(x)
          x = (x + 1) || (x + 1)
          x
        end
        m = { 'Times' => { none: 'Times-Roman' } }
        def lookup(m, name, variant)
          name = m[name] && m[name][variant]
          name
        end
        x = 1
        x = (x + 1) && (x + 1)
        y = nil
        y = y && y.foo
        [f(1), g(1), h(1), lookup(m, 'Times', :none), lookup(m, 'Courier', :none), x, y]
        "#,
    );
}

#[test]
fn string_eq_against_bool_union_slot() {
    // The JIT's `String#==` / `#!=` constant fold asks whether the rhs
    // class defines `to_str`; a slot toggling between `true` and `false`
    // carries the synthetic BOOL class, which has no module to search.
    run_test(
        r#"
        def f(s, i)
          x = (i % 2 == 0)
          [s == x, s != x, "a" == x, x == s]
        end
        r = []
        40.times { |i| r << f("a", i) }
        r.uniq
        "#,
    );
}

#[test]
fn unary_op_on_bool_union_slot_under_refinements() {
    // With refinements active, the JIT's method check for a BOOL-tagged
    // receiver falls back to the unrefined, version-stamped lookup; that
    // fallback must take the compile-time class version rather than
    // re-borrow the CODEGEN RefCell the compilation already holds.
    run_test(
        r#"
        module RefBool
          refine String do
            def shout = upcase + "!"
          end
        end
        using RefBool
        def f(i)
          x = (i % 2 == 0)
          [!x, x.to_s, "a".shout]
        end
        r = []
        40.times { |i| r << f(i) }
        r.uniq
        "#,
    );
}

#[test]
fn attr_accessor_through_symbol_proc_under_refinements() {
    // `ary.sum(&:attr)` dispatches the accessor through the method
    // invoker, whose callee frame sits below its `rsp`; the attr_reader /
    // attr_writer wrappers must reserve that frame before calling into
    // Rust, or the saved cfp is overwritten by the C return address. With
    // refinements active the next dispatch walks the cfp chain and
    // crashed.
    run_test(
        r#"
        module AttrRef
          refine String do
            def x = 1
          end
        end
        using AttrRef
        class Pt
          attr_accessor :y
          def initialize(y); @y = y; end
        end
        pts = [Pt.new(1), Pt.new(2), Pt.new(3)]
        pts.each { |pt| pt.send(:y=, pt.y * 10) }
        [pts.sum(&:y), pts.map(&:y), pts.each_with_object([]) { |pt, a| a << pt.y }, "a".x]
        "#,
    );
}

#[test]
fn struct_setter_through_the_method_invoker() {
    // The same for the setter of a Struct member, whose wrapper calls
    // into Rust too (#2764): `inject(:v=)` reaches it through the
    // invoker, and the NoMethodError of the next step walked a cfp
    // chain that started at the wrapper's return address.
    run_test(
        r#"
        s = Struct.new(:v)
        o = s.new(1)
        r = begin
          [o, "x", 1].inject(:v=)
        rescue NoMethodError => e
          e.class
        end
        [r, o.v, [s.new(1), "y"].inject(:v=), o.public_send(:v=, 2), o.method(:v=).call(3), o.v]
        "#,
    );
}

#[test]
fn struct_setter_through_a_generic_send() {
    // A call site that has seen too many receiver classes resolves its
    // target at run time. On aarch64 that call sequence reads the saved
    // cfp back from the callee frame as the invoker does, and the loop's
    // safepoint poll then read the frame chain from wherever the setter's
    // wrapper had left it (#2764: under gc-stress every poll collects).
    run_test(
        r#"
        def f(h)
          o = Struct.new(:v).new(1)
          o.v = h
          i = 0
          i += 1 while i < 3
          o.v
        end
        r = nil
        200.times { |k| r = f({ k => 1 }) }
        r
        "#,
    );
}

#[test]
fn safe_navigation_with_an_explicit_index_call() {
    // `h&.[](k)` is a method call with safe navigation, not an index
    // expression: a nil receiver answers nil instead of raising
    // (`@fields&.[](name) || superclass.field(name)` in hexapdf).
    run_test(
        r#"
        x = nil
        h = { a: 1 }
        def m(o) = o&.[](0)
        [x&.[](0), (x&.[](1) || 2), h&.[](:a), h&.fetch(:a), x&.fetch(:a), m(nil), m([5]), h&.[](:b)]
        "#,
    );
}

#[test]
fn block_local_variable_assigned_in_nested_block() {
    // A block-local (`|;g|`) the block itself never touches before a
    // nested block assigns it still has a slot in the block's frame
    // (ruby/spec language/block_spec.rb failed to load on this).
    run_test(
        r#"
        r = []
        [1].each {|;g| [2].each { r << defined?(g); g = 1 }; r << g }
        f = ->(a; g) { [1].each { g = a }; g }
        r << f.(3)
        r << [1].map {|; x, y| [x, y] }
        r
        "#,
    );
}

#[test]
fn defined_assignment_declares_its_local() {
    // `defined?(x = 1)` does not assign, but declares `x`; a block that
    // assigns it afterwards must find the slot.
    run_test(
        r#"
        defined?(x = 1)
        defined?(y ||= 1)
        z = defined?(w += 1)
        [1].each { x = 2; y = 3; w = 4 }
        [x, y, z, w]
        "#,
    );
}

#[test]
fn class_reopen_type_errors_name_the_previous_definition() {
    run_test_once(
        r#"
        CRNum = 1
        module CRMod; end
        class CRCls; end
        r = []
        [-> { class CRNum; end }, -> { class CRMod; end }, -> { module CRCls; end },
         -> { class nil::Foo; end }, -> { class 1::Foo; end }, -> { nil::Foo }].each do |l|
          l.call
        rescue TypeError => e
          first, second = e.message.lines
          r << [first.chomp, second&.sub(/\A.*?:\d+: /, "")]
        end
        r
        "#,
    );
}

#[test]
fn single_pattern_missing_key_raises_key_error() {
    run_test(
        r#"
        r = []
        [-> { case {a: 1}; in {b: 2}; end },
         -> { {a: 1} => {b:} },
         -> { {a: {b: 1}} => {a: {c:}} },
         -> { case {a: 1}; in {b:} if true; end },
         -> { case {a: 1}; in {b: 2}; in {c: 3}; end },
         -> { {a: 1} => {a: 2} }].each do |l|
          l.call
        rescue NoMatchingPatternError => e
          r << e.class
          r << [e.key, e.matchee, e.message] if e.is_a?(NoMatchingPatternKeyError)
        end
        r
        "#,
    );
}

#[test]
fn defined_method_asks_a_redefined_respond_to() {
    // `defined?(obj.m)` reaches `respond_to_missing?` through
    // `rb_check_funcall`: a redefined `respond_to?` is asked first.
    run_test_once(
        r#"
        $log = []
        class DRTFalse
          def respond_to?(name, all = false) = false
          def respond_to_missing?(name, all) = ($log << :rtm; true)
        end
        class DRTTrue
          def respond_to?(name, all = false) = ($log << [name, all]; true)
          def respond_to_missing?(name, all) = ($log << [:rtm, name, all]; true)
        end
        class DRTOne
          def respond_to?(name) = ($log << name; false)
        end
        Warning[:deprecated] = false
        [defined?(DRTFalse.new.x), defined?(DRTTrue.new.x), defined?(DRTOne.new.x), $log]
        "#,
    );
}

#[test]
fn invalid_break_and_return_are_rescued_at_the_exit() {
    // A `break` / `return` that cannot reach its target raises
    // LocalJumpError at the exit, inside the regions around it.
    run_test(
        r#"
        def lj_b; proc { begin; break 1; rescue LocalJumpError => e; e.message; end }; end
        def lj_r; proc { begin; return 1; rescue LocalJumpError => e; [e.message, $!.class]; end }; end
        def lj_e; proc { begin; begin; break 1; ensure; $lj << :ens; end; rescue LocalJumpError; :r; end }; end
        $lj = []
        t1 = Thread.new { begin; break :x; rescue LocalJumpError => e; e.message; end }
        t2 = Thread.new { begin; return; rescue LocalJumpError => e; e.message; end }
        [lj_b.call, lj_r.call, lj_e.call, $lj, t1.value, t2.value]
        "#,
    );
}

#[test]
fn invalid_break_and_return_are_rescued_inside_an_ensure_region() {
    // Issue #1801: the regions around an invalid exit rescue its
    // LocalJumpError even when they have an `ensure`, and each body runs
    // once (`CheckExit` raises ahead of the replay). `exit_value` /
    // `reason` are CRuby's for both exits.
    run_test(
        r#"
        $lj = []
        def lj_b; proc { begin; break 7; rescue LocalJumpError => e; [e.message, e.reason, e.exit_value]; ensure; $lj << :b; end }; end
        def lj_r; proc { x = 8; begin; return x; rescue LocalJumpError => e; [e.message, e.reason, e.exit_value]; ensure; $lj << :r; end }; end
        def lj_n; proc { begin; begin; break :v; ensure; $lj << :in; end; rescue LocalJumpError => e; [:out, e.exit_value]; ensure; $lj << :out; end }; end
        def lj_o; proc { begin; return 9; ensure; $lj << :o; end }; end
        def lj_t; proc { n = 0; begin; n += 1; break n if n < 3; n; rescue LocalJumpError; retry; ensure; $lj << n; end }; end
        o = begin; lj_o.call; rescue LocalJumpError => e; [e.class, e.exit_value]; end
        t1 = Thread.new { begin; break 1; rescue LocalJumpError => e; e.message; ensure; $lj << :t1; end }
        t2 = Thread.new { begin; return 2; rescue LocalJumpError => e; e.message; ensure; $lj << :t2; end }
        res = [lj_b.call, lj_r.call, lj_n.call, o, lj_t.call, t1.value, t2.value, $lj.map(&:to_s).sort]
        $lj = []
        res
        "#,
    );
    // Valid exits out of an `ensure` region are untouched.
    run_test(
        r#"
        $lj = []
        def vb; [1, 2, 3].each { |x| begin; break x * 10 if x == 2; ensure; $lj << x; end }; end
        def vr; [1, 2, 3].each { |x| begin; return x * 100 if x == 3; rescue LocalJumpError; return :bad; ensure; $lj << -x; end }; end
        l = lambda { begin; break 5; ensure; $lj << :l; end }
        res = [vb, vr, l.call, $lj]
        $lj = []
        res
        "#,
    );
}

#[test]
fn break_from_a_proc_called_in_its_defining_frame_is_rescued_in_the_block() {
    // Issue #1816: the defining frame is on the stack but has left the
    // call that received the block, so the `break` raises LocalJumpError
    // at the `break`, where the block's own `rescue` sees it.
    run_test(
        r#"
        $lj = []
        def lj1; pr = proc { begin; break 1; rescue LocalJumpError => e; [:blk, e.message, e.exit_value]; end }; [pr.call, :after]; rescue LocalJumpError; :in_m; end
        def lj2; pr = proc { begin; break 2; rescue LocalJumpError; :blk; ensure; $lj << 2; end }; [1].each(&pr); rescue LocalJumpError; :in_m; end
        def lj3; pr = proc { break 3 }; pr.call; rescue LocalJumpError => e; [:in_m, e.exit_value]; end
        def lj4; pr = proc { begin; break 4; rescue LocalJumpError; :blk; end }; pr.yield; end
        res = [lj1, lj2, lj3, lj4, $lj]
        $lj = []
        res
        "#,
    );
    // The defining frame is suspended at something other than a send
    // carrying the block: a `yield`, or an operator / index call into a
    // Ruby-defined method.
    run_test(
        r#"
        class BrkOp; def +(pr) = pr.call; def [](pr) = pr.call; end
        def ljy; pr = proc { break 1 }; yield(pr); rescue LocalJumpError; :outer; end
        def ljo; pr = proc { break 2 }; BrkOp.new + pr; rescue LocalJumpError => e; [:op, e.reason, e.exit_value]; end
        def lji; pr = proc { break 3 }; BrkOp.new[pr]; rescue LocalJumpError => e; [:idx, e.reason, e.exit_value]; end
        [
          ljy { |pr| begin; pr.call; rescue LocalJumpError => e; [:inner, e.reason, e.exit_value]; end },
          ljo,
          lji,
        ]
        "#,
    );
    // Breaks out of the call that received the block stay valid, however
    // the block reaches its caller.
    run_test(
        r#"
        class BrkFoo
          def it; yield 1; :no; end
          def it2(&b) = it(&b)
          def method_missing(n, *a) = yield
          def respond_to_missing?(*) = true
        end
        class BrkBar < BrkFoo
          def it; super { |x| break [:super, x] }; end
        end
        def brk_fwd(&) = BrkFoo.new.it2(&)
        [
          [1, 2, 3].each { |v| break v * 2 if v == 2 },
          BrkFoo.new.it2 { |v| break [:it2, v] },
          BrkFoo.new.zzz { break :mm },
          BrkBar.new.it,
          BrkFoo.new.send(:it) { break :send },
          brk_fwd { break :fwd },
          Object.new.instance_exec(5) { |q| break [:iexec, q] },
          [[1, 2]].each { |a, b| [3].each { break [:inner, a, b] }; break :outer },
          [1, 2].each_slice(1) { break :slice },
        ]
        "#,
    );
}

#[test]
fn block_pass_one_parameter_respond_to_warns() {
    // #2446: the conversion protocol asks a user `respond_to?` by its
    // arity: one parameter is asked with the name alone after a
    // deprecation warning (at the converting line), more than two is
    // an ArgumentError, anything else gets `name, true`.
    run_test_once(
        r##"
        require "stringio"
        def cap; $stderr = StringIO.new; yield; s = $stderr.string; $stderr = STDERR; s; end
        class C2446; def respond_to?(m) = true; end
        class D2446; def respond_to?(a, b, c) = true; end
        class E2446; def respond_to?(*a) = ($args = a; true); end
        class F2446; def respond_to?() = true; end
        o = Object.new
        def o.to_s = "OBJ"
        def o.respond_to?(m) = false
        rel = ->(s, line) { s.lines.map { |l| l.sub(/\A.*?:(\d+): warning: /) { "#{$1.to_i - line}: " } } }
        r = []
        Warning[:deprecated] = true
        s = cap { r << ([1].map(&C2446.new) rescue $!.inspect) }; line = __LINE__
        r << rel.(s, line)
        s = cap { r << (("a" + C2446.new) rescue $!.inspect) }; line = __LINE__
        r << rel.(s, line)
        s = cap { r << ([1].map(&o) rescue $!.inspect) }; line = __LINE__
        r << rel.(s, line)
        r << ([1].map(&D2446.new) rescue $!.inspect)
        r << ([1].map(&E2446.new) rescue $!.inspect) << $args
        r << ([1].map(&F2446.new) rescue $!.inspect)
        Warning[:deprecated] = false
        r << cap { r << ([1].map(&C2446.new) rescue $!.inspect) }
        r
        "##,
    );
}

#[test]
fn defined_method_respond_to_line() {
    // #1802: the one-parameter `respond_to?` warning `defined?(recv.m)`
    // raises is at the `defined?` line, and so is the call site of the
    // `respond_to?` / `respond_to_missing?` it asks, in the VM and in
    // compiled code, not the first line of the enclosing method.
    run_test(
        r##"
        require "stringio"
        $stderr = StringIO.new
        Warning[:deprecated] = true
        class C1802
          def respond_to?(m) = ($at << caller(1, 1)[0][/:(\d+):/, 1].to_i; true)
          def respond_to_missing?(m, p) = ($at << caller(1, 1)[0][/:(\d+):/, 1].to_i; true)
        end
        def f1802
          x = 1
          y = 2
          [defined?(C1802.new.foo), __LINE__]
        end
        $at = []
        r, line = f1802
        w = $stderr.string.lines.map { |l| l[/:(\d+): warning: C1802/, 1]&.to_i }.compact
        $stderr = STDERR
        Warning[:deprecated] = false
        [r, $at.map { line - _1 }, w.map { line - _1 }]
        "##,
    );
}

#[test]
fn defined_method_one_parameter_respond_to_warns() {
    // The deprecated one-parameter `respond_to?`: warned about (naming
    // `Class#` or, for a singleton method, the receiver's `to_s` + `.`)
    // only under Warning[:deprecated]; a raising `respond_to?` makes the
    // method undefined.
    run_test_once(
        r#"
        require "stringio"
        def cap; $stderr = StringIO.new; yield; s = $stderr.string; $stderr = STDERR; s; end
        class DRTOneW
          def respond_to?(name) = false
        end
        class DRTRaise
          def respond_to?(name, all = false) = raise("boom")
        end
        o = Object.new
        def o.to_s = "OBJ"
        def o.respond_to?(name) = false
        r = []
        Warning[:deprecated] = true
        r << cap { r << defined?(DRTOneW.new.x) }.lines.map { |l| l.sub(/\A.*?warning: /, "") }
        r << cap { r << defined?(o.x) }.lines.map { |l| l.sub(/\A.*?warning: /, "") }
        Warning[:deprecated] = false
        r << cap { r << defined?(DRTOneW.new.x) }
        r << defined?(DRTRaise.new.x)
        r
        "#,
    );
}
