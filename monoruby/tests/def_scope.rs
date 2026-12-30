//! Where `def`, `undef`, `alias`, `private` and the methods that define
//! methods act: the scope they are written in, whoever runs them and from
//! wherever (#2688, `doc/cref.md`).

extern crate monoruby;
use monoruby::tests::*;

/// `vis[mod, name]`: how `mod` itself has the method, nil when it has not.
const VIS: &str = r#"
    vis = ->(m, n) do
      if m.private_method_defined?(n, false) then :private
      elsif m.protected_method_defined?(n, false) then :protected
      elsif m.public_method_defined?(n, false) then :public
      end
    end
"#;

fn check(code: &str) {
    run_test(&format!("{VIS}\n{code}"));
}

fn check_once(code: &str) {
    run_test_once(&format!("{VIS}\n{code}"));
}

#[test]
fn a_proc_defines_where_it_was_made() {
    // Called after the block that made it is over, by every way a block
    // is run.
    check(
        r##"
        run = ->(&b) { b.call }
        def __yielder = yield
        res = [
          ->(q) { q.call },
          ->(q) { q[] },
          ->(q) { __yielder(&q) },
          ->(q) { [1].each(&q) },
          ->(q) { Thread.new(&q).join },
          ->(q) { Fiber.new(&q).resume },
          ->(q) { Class.new { q.call } },
          ->(q) { Object.new.instance_eval { q.call } },
        ].map do |how|
          q1 = q2 = q3 = nil
          a = Class.new { q1 = proc { def foo; end } }
          b = Class.new
          b.class_eval { [1].each { q2 = proc { [1].each { def foo; end } } } }
          o = Object.new
          o.instance_eval { q3 = proc { def foo; end } }
          how.(q1); how.(q2); how.(q3)
          [vis[a, :foo], vis[b, :foo], vis[o.singleton_class, :foo]]
        end
        res << Object.private_method_defined?(:foo) << Object.method_defined?(:foo)
        "##,
    );
}

#[test]
fn a_proc_of_a_class_body_and_of_a_method() {
    check_once(
        r##"
        class DefScopeA
          BODY = proc { def from_body; end }
          def self.make = proc { def from_singleton; end }
          def make = proc { def from_method; end }
          def block = [1].each { def from_block; end }
          class << self
            META = proc { def from_meta; end }
            def meta = META
          end
        end
        Class.new { DefScopeA::BODY.call }
        q = DefScopeA.make
        r = DefScopeA.new.make
        Class.new { q.call; r.call; DefScopeA.new.block }
        Object.new.instance_eval { DefScopeA.meta.call }
        %i[from_body from_singleton from_method from_block].map { vis[DefScopeA, it] } +
          [vis[DefScopeA.singleton_class, :from_meta]]
        "##,
    );
}

#[test]
fn undef_and_alias_in_a_proc() {
    check(
        r##"
        k = Class.new { def a; end; def b; end; def c; end }
        q = nil
        k.class_eval { q = proc { undef a; alias bb b } }
        q.call
        k.class_eval { def later; undef c; alias bbb b; end }
        # A caller's instance_exec or Class.new does not matter.
        Object.new.instance_exec { Class.new { k.new.later } }
        [k.instance_methods(false).sort]
        "##,
    );
    run_test_error("1.instance_eval { alias q w }");
    run_test_error("q = 1.instance_eval { -> { def q; end } }; q.call");
}

#[test]
fn a_method_body_block_defines_where_it_is_written() {
    check(
        r##"
        q = nil
        a = Class.new { q = proc { def nested; end } }
        b = Class.new { define_method(:go, q); define_singleton_method(:go, q) }
        b.new.go
        r = [vis[a, :nested], vis[b, :nested]]
        c = Class.new { private; define_method(:go) { [1].each { def nested; end } } }
        c.new.send(:go)
        r << vis[c, :nested]
        # One block, two classes.
        two = [1, 2].map { |i| Class.new { define_method(:go) { eval "def nested#{i}; end" } } }
        two[0].new.go
        r + two.map { vis[it, :nested1] }
        "##,
    );
}

#[test]
fn one_def_run_for_several_classes() {
    check(
        r##"
        mk = -> { Class.new { def outer; def inner; end; end
                              def deep = [1].each { def in_block; end }
                              def self.single; def from_single; end; end } }
        a, b, c = mk[], mk[], mk[]
        a.new.outer
        Class.new(b).new.deep
        Class.new(c).single
        [a, b, c].map { |k| %i[inner in_block from_single].map { |n| vis[k, n] } }
        "##,
    );
    // A module's method, and an object's: neither is owned by the class.
    check(
        r##"
        ms = 2.times.map { Module.new { def outer; def inner; end; end } }
        Class.new { include ms[0] }.new.outer
        os = 2.times.map { o = Object.new; k = Class.new { define_singleton_method(:on) { |x| def x.go; def inner2; end; end } }; k.on(o); [k, o] }
        ms.map { vis[it, :inner] }
        "##,
    );
}

#[test]
fn visibility_belongs_to_the_scope() {
    check(
        r##"
        q = r = nil
        a = Class.new { q = proc { def x; end }; private }
        q.call
        b = Class.new { private; q = proc { def x; end }; public }
        q.call
        c = Class.new { q = proc { private }; r = proc { def x; end; attr_reader :y; define_method(:z) {} } }
        q.call; r.call
        d = Class.new { private; class_eval { def x; end }; def y; end; class_eval { private }; def z; end }
        e = Class.new { private; [1].each { def x; end; public }; def y; end }
        m = Module.new { module_function; r = proc { def x; end; define_method(:y) { 1 } } }
        r.call
        [vis[a, :x], vis[b, :x], vis[c, :x], vis[c, :y], vis[c, :z],
         vis[d, :x], vis[d, :y], vis[d, :z], vis[e, :x], vis[e, :y],
         vis[m, :x], m.respond_to?(:x), m.respond_to?(:y)]
        "##,
    );
    // A method body starts public, whatever its caller said.
    check(
        r##"
        k = Class.new { def go; def x; end; [1].each { def y; end }; end }
        Class.new { private; k.new.go; 1.times { k.new.go } }
        [vis[k, :x], vis[k, :y]]
        "##,
    );
}

#[test]
fn visibility_and_match_data_share_the_frame() {
    // The frame of a class body or of a `define_method`'d block has both a
    // `$~` and a visibility, set in either order.
    check(
        r##"
        r = []
        a = Class.new { define_method(:go) { "abc" =~ /b/; self.class.class_eval { private; def x; end }; r << $~[0]; $_ = "l"; r << $_ } }
        a.new.go
        blk = proc { "abc" =~ /b/; private; r << $~[0]; def y; end; "xyz" =~ /z/; r << $~[0]; def z; end }
        b = Class.new(&blk)
        blk2 = proc { private; "abc" =~ /c/; r << $~[0]; def y; end }
        c = Class.new(&blk2)
        r + [vis[a, :x], vis[b, :y], vis[b, :z], vis[c, :y]]
        "##,
    );
    check_once(
        r##"
        $def_scope = []
        class DefScopeB
          "abc" =~ /b/
          private
          $def_scope << $~[0]
          def x; end
          "xyz" =~ /z/
          public
          $def_scope << $~[0]
          def y; end
        end
        class DefScopeC
          private
          "abc" =~ /b/
          GC.start
          $def_scope << $~[0]
          def x; end
        end
        $def_scope + [vis[DefScopeB, :x], vis[DefScopeB, :y], vis[DefScopeC, :x]]
        "##,
    );
}

#[test]
fn eval_and_bindings() {
    check(
        r##"
        q = nil
        a = Class.new { private; eval "def x; end; public; def y; end"; def z; end; q = binding }
        q.eval "def w; end; public"
        q.eval "def v; end"
        q2 = nil
        b = Class.new { q2 = proc { } }
        q2.binding.eval "def x; end"
        c = Class.new { def go = binding }
        c.new.go.eval "def x; end"
        d = Class.new { def go; eval "self.class.send(:private); def x; end"; def y; end; end }
        d.new.go
        s = Class.new.class_eval "proc { def x; end; self }"
        s = s.call
        o = Object.new
        o.instance_eval("proc { def x; end }").call
        [%i[x y z w v].map { vis[a, it] }, vis[b, :x], vis[c, :x], vis[d, :x], vis[d, :y],
         vis[s, :x], vis[o.singleton_class, :x]]
        "##,
    );
}

#[test]
fn private_called_from_a_method() {
    check_once(
        r##"
        verbose, $VERBOSE = $VERBOSE, nil
        class DefScopeD
          def self.hide = private
          def self.show = public
          def self.run = yield
          hide
          def a; end
          show
          def b; end
          run { private }
          def c; end
          public
          [:private].each(&method(:send))
          def d; end
          public
          send(:private)
          def e; end
          class << self
            private
          end
          public
          def f; end
        end
        module DefScopeE
          def hide = private
        end
        class DefScopeF
          extend DefScopeE
          hide
          def a; end
        end
        $VERBOSE = verbose
        %i[a b c d e f].map { vis[DefScopeD, it] } + [vis[DefScopeF, :a]]
        "##,
    );
    // It says so, but not in a block of the method.
    check_once(
        r##"
        require "stringio"
        old, $stderr = $stderr, StringIO.new
        module DefScopeG
          def self.a = private
          def self.b = public
          def self.c = protected
          def self.d = module_function
          def self.e = [1].each { private }
          a; b; c; d; e
        end
        out, $stderr = $stderr.string, old
        out.lines.map { it[/warning: .*/] }
        "##,
    );
}

#[test]
fn callers_scope_through_a_builtin() {
    // `Array#each` is Ruby here and C in CRuby.
    check(
        r##"
        k = Class.new do
          private
          %w[a b].each(&method(:attr_reader))
          { c: 1 }.each_key(&method(:attr_accessor))
        end
        s = Class.new { private; const_set(:T, Struct.new(:a) { def b; end; attr_reader :c }) }::T
        [vis[k, :a], vis[k, :b], vis[k, :c], vis[k, :c=], vis[s, :a], vis[s, :b], vis[s, :c]]
        "##,
    );
}

#[test]
fn autoload_in_a_proc() {
    check(
        r##"
        q = nil
        k = Class.new { q = proc { autoload :DefScopeAutoload, "/nonexistent" } }
        q.call
        [k.autoload?(:DefScopeAutoload), Object.autoload?(:DefScopeAutoload)]
        "##,
    );
}

#[test]
fn toplevel_visibility_is_per_file() {
    let dir = std::env::temp_dir().join(format!("monoruby_def_scope_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let file = dir.join("loaded.rb");
    std::fs::write(
        &file,
        "def def_scope_l1; end\npublic\ndef def_scope_l2; end\n",
    )
    .unwrap();
    let file = file.display();
    run_test_once_live(&format!(
        r##"
        load "{file}"
        res = [:def_scope_l1, :def_scope_l2].map {{ Object.private_method_defined?(it) }}
        eval "def def_scope_m; end", TOPLEVEL_BINDING
        load "{file}", true
        res << Object.private_method_defined?(:def_scope_m)
        "##
    ));
    std::fs::remove_dir_all(&dir).unwrap();
}

#[test]
fn a_toggle_in_a_method_after_the_body_is_over() {
    // It acts on what the Procs and Bindings of the body define (#3060).
    check(
        r##"
        mk = ->(m = Class) do
          m.new do
            const_set(:Q, proc { |n| define_method(n) { }; attr_reader :"#{n}_r" })
            const_set(:D, proc { def z; end })
            const_set(:B, binding)
            const_set(:P, proc { private })
            def self.hide = private
            def self.guard = protected
            def self.show = public
            def self.in_block = [1].each { private }
            def from_instance = self.class.send(:private)
          end
        end
        res = []
        %i[hide guard show in_block].each do |t|
          k = mk[]
          k.send(t)
          k::Q.call(:q)
          k::D.call
          k::B.eval("def b; end")
          res << [t, vis[k, :q], vis[k, :q_r], vis[k, :z], vis[k, :b]]
        end
        k = mk[]
        k.new.from_instance
        k::D.call
        res << vis[k, :z]
        # The later of the two counts, from the body or from a method.
        k = mk[]
        k::P.call
        k.show
        k::D.call
        res << vis[k, :z]
        k.show
        k::P.call
        k::D.call
        res << vis[k, :z]
        # Another class made by the same block is another scope.
        k, l = mk[], mk[]
        k.hide
        l::D.call
        k::D.call
        res << vis[k, :z] << vis[l, :z]
        # class_eval, and a body that runs again.
        body = proc { const_set(:E, proc { def e; end }) unless const_defined?(:E, false); def ev; end }
        k = Class.new
        k.class_eval(&body)
        k.define_singleton_method(:nothing) { private }
        k.nothing
        k::E.call
        k.class_eval(&body)
        res << vis[k, :e] << vis[k, :ev]
        res
        "##,
    );
}

#[test]
fn module_function_in_a_method_after_the_body_is_over() {
    check(
        r##"
        m = Module.new do
          const_set(:Q, proc { def z = 1 })
          def self.mf = module_function
        end
        m.mf
        m::Q.call
        [vis[m, :z], m.respond_to?(:z)]
        "##,
    );
}

#[test]
fn a_toggle_in_a_method_and_another_body_of_the_class() {
    // Only the body the method is written in shares its scope.
    check_once(
        r##"
        class DefScopeReopened; def self.hide = private; hide; def a; end; end
        class DefScopeReopened; hide; def b; end; Q = proc { def c; end }; end
        DefScopeReopened.hide
        DefScopeReopened::Q.call
        class DefScopeReopened; def d; end; end
        %i[a b c d].map { vis[DefScopeReopened, it] }
        "##,
    );
}

#[test]
fn one_def_that_ran_in_several_scopes() {
    // The receiver need not have to do with any of the scopes.
    check(
        r##"
        has = ->(ks) { ks.map { |k| k.instance_methods(false).include?(:inner) } }
        mk = ->(n = 2) do
          n.times.map do
            o = Object.new
            k = Class.new { def self.mk(x); def x.go; def inner; end; end; end }
            k.mk(o)
            [k, o]
          end
        end
        res = []
        3.times do |i|
          objs = mk[3]
          objs[i][1].go
          res << has[objs.map(&:first)]
        end
        objs = mk[]
        objs[0][1].clone.go
        res << has[objs.map(&:first)]
        o = Object.new
        ks = 2.times.map { Class.new { def self.mk(x); def x.go; def inner; end; end; end }.tap { it.mk(o) } }
        o.go
        res << has[ks]
        a, b = 2.times.map { Class.new { def outer; def inner; end; end } }
        k = Class.new(a) { define_method(:q, a.instance_method(:outer)) }
        k.new.q
        res << has[[a, b, k]]
        # Classes that have the method from another one.
        by = [
          ->(k) { k.alias_method(:outer2, :outer); :outer2 },
          ->(k) { k.send(:public, :outer); :outer },
          ->(k) { k },
        ]
        by.each do |f|
          a, b = 2.times.map { Class.new { private def outer; def inner; end; end } }
          k = Class.new(b)
          f[k]
          k.new.send(f[k].is_a?(Symbol) ? f[k] : :outer)
          res << has[[a, b, k]]
        end
        a, b = 2.times.map { Module.new { def outer; def inner; end; end } }
        k = Class.new { define_method(:q, b.instance_method(:outer)) }
        k.new.q
        res << has[[a, b, k]]
        ms = 2.times.map { Module.new { module_function; def outer; def inner; end; end } }
        ms[0].outer
        res << has[ms]
        res
        "##,
    );
}

#[test]
fn a_method_of_a_copied_class_defines_in_the_copy() {
    check(
        r##"
        has = ->(*ks) { ks.map { |k| k.method_defined?(:inner) } }
        res = []
        a = Class.new { def outer; def inner; end; end }
        b = a.dup
        b.new.outer
        res << has[a, b]
        a = Class.new { def outer; def inner; end; end }
        b = a.dup
        a.new.outer
        res << has[a, b]
        # A `def self.outer` is written in the original.
        a = Class.new { def self.outer; def inner; end; end }
        b = a.dup
        b.outer
        res << has[a, b]
        m = Module.new { def outer; def inner; end; end }
        n = m.dup
        Object.new.extend(n).outer
        res << has[m, n]
        # The singleton class of a clone.
        o = Object.new
        o.instance_eval { def outer; def inner; end; end }
        c = o.clone
        c.outer
        res << [o, c].map { |x| x.respond_to?(:inner) }
        res
        "##,
    );
}

// An `eval` without a Binding runs under a copy of the cref of the frame
// that called it, default visibility included. A method runs under the
// cref its `def` ran under, so a `def` in the `eval` takes the default
// visibility of that scope as it stands when the method is called:
// private for a method defined at the toplevel — while a `def` written
// in the method's body, one evaluated by a Binding of the method, and
// one in a method of a class, make public ones (#3321).
#[test]
fn an_eval_in_a_toplevel_method_defines_private_methods() {
    check_once(
        r##"
        def ds_e1 = eval("def ds_m1 = 1")
        def ds_e2 = [1].each { eval("def ds_m2 = 1") }
        def ds_e3 = eval("eval('def ds_m3 = 1')")
        def ds_e4 = eval("public; def ds_m4 = 1")
        def ds_e5 = eval("private def ds_m5 = 1; def ds_m5b = 2")
        def ds_e6 = (def ds_m6 = 1)
        def ds_e7 = binding.eval("def ds_m7 = 1")
        def ds_e8 = instance_eval("def ds_m8 = 1")
        def ds_e9 = Object.class_eval("def ds_m9 = 1")
        class Object; def ds_e10 = eval("def ds_m10 = 1"); end
        o = Object.new
        def o.ds_e11 = eval("def ds_m11 = 1")
        class DsEvalK
          private
          def inner = eval("def ds_m12 = 1")
          public
          def ds_e12 = inner
        end
        # A method defined by a method shares its cref.
        def ds_e13; def ds_e13b = eval("def ds_m13 = 1"); end
        ds_e1; ds_e2; ds_e3; ds_e4; ds_e5; ds_e6; ds_e7; ds_e8; ds_e9; ds_e10
        o.ds_e11
        DsEvalK.new.ds_e12
        ds_e13; ds_e13b
        names = %i[ds_m1 ds_m2 ds_m3 ds_m4 ds_m5 ds_m5b ds_m6 ds_m7 ds_m9 ds_m10 ds_m11 ds_m13]
        [names.map { |n| vis[Object, n] }, singleton_methods.include?(:ds_m8),
         vis[DsEvalK, :ds_m12], o.singleton_methods.sort]
        "##,
    );
}

// The scope is shared, not copied when the method is defined: what the
// body said last counts, also after the `def` and after the body is over.
#[test]
fn an_eval_in_a_method_takes_the_standing_visibility_of_its_scope() {
    check_once(
        r##"
        res = []
        class DsStand1; def a = eval("def x = 1"); private; def b; end; end
        class DsStand2; def a = eval("def x = 1"); protected; end
        class DsStand3; private; def a = eval("def x = 1"); public; end
        class DsStand4; def outer; def inner = eval("def x = 1"); end; private; end
        [DsStand1, DsStand2, DsStand3].each { |c| c.new.send(:a); res << vis[c, :x] }
        DsStand4.new.outer; DsStand4.new.inner; res << vis[DsStand4, :x]
        # Reopening the class is another scope.
        class DsStand1; def c = eval("def y = 1"); end
        DsStand1.new.c; res << vis[DsStand1, :y]
        # While the body runs.
        class DsStand5
          def a(n) = eval("def #{n} = 1")
          new.a(:x)
          private
          new.a(:y)
          public
          new.a(:z)
        end
        res << %i[x y z].map { |n| vis[DsStand5, n] }
        # A block of `Class.new`, and `module_function`.
        k = Class.new { def a = eval("def x = 1"); private }
        k.new.a; res << vis[k, :x]
        m = Module.new { def self.a = eval("def x = 1"); module_function }
        m.a; res << [m.singleton_methods.sort, vis[m, :x]]
        # The toplevel.
        public
        def ds_s6 = eval("def ds_sm6 = 1")
        ds_s6; res << vis[Object, :ds_sm6]
        private
        ds_s6; res << vis[Object, :ds_sm6]
        def ds_s7 = eval("def ds_sm7 = 1")
        public
        ds_s7; res << vis[Object, :ds_sm7]
        private
        res
        "##,
    );
}
