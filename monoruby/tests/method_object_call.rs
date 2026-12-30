//! `Method#call` reaches the bound method through the JIT's inline path
//! rather than the builtin, so each shape the inline path must still get
//! right gets a case here.
extern crate monoruby;
use monoruby::tests::*;

/// A one-argument `[]` has its own instruction. Exercise a cached Method
/// site and the Method arm of a mixed Array/Method site across redefinition.
#[test]
fn method_index_follows_lookup_before_and_after_warmup() {
    run_test_once(
        r#"
        def read_method(m) = m[2]
        def mixed(x) = x[2]
        def sample(m)
          a = [0, 1, :array]
          200.times.map { [read_method(m), mixed(a), mixed(m)] }.uniq
        end
        m = 1.method(:+)
        answers = [sample(m)]
        class Method
          def [](i) = [:changed, i]
        end
        answers << sample(m)
        module First
          def [](i) = [:prepended, i]
        end
        Method.prepend(First)
        answers << sample(m)
        "#,
    );
}

#[test]
fn method_index_respects_visibility_and_refinements() {
    run_test_once(
        r#"
        class Method
          private :[]
          def private_index = self[2]
        end
        def unrefined(m)
          m[2]
        rescue NoMethodError
          :missing
        end
        module Refined
          refine Method do
            def [](i) = [:refined, i]
          end
        end
        using Refined
        def refined(m) = m[2]
        m = 1.method(:+)
        200.times.map { [unrefined(m), m.private_index, refined(m)] }.uniq
        "#,
    );
}

/// The ordinary shape, hot enough to be JIT-compiled: a fixed-arity
/// method called through a `Method` held in a local.
#[test]
fn a_hot_method_object_call() {
    run_test(
        r#"
        class C
          def g(x) = x ^ x >> 16
        end
        m = C.new.method(:g)
        a = 0
        i = 0
        while i < 30000
          a = m.call(i)
          i += 1
        end
        a
        "#,
    );
}

/// Every arity the inline argument copy has to handle, including zero,
/// plus the `[]` and `===` spellings that share the entry.
#[test]
fn arities_and_aliases() {
    run_test(
        r#"
        class C
          def none = 42
          def one(a) = a * 2
          def three(a, b, c) = a + b + c
        end
        o = C.new
        res = []
        i = 0
        while i < 3000
          res = [o.method(:none).call, o.method(:one).call(5),
                 o.method(:three).call(1, 2, 3),
                 o.method(:one)[7], o.method(:one).===(9)]
          i += 1
        end
        res
        "#,
    );
}

/// The receiver the callee sees is the one the `Method` is bound to, not
/// the `Method` object: the inline path writes `SELF` from the
/// `MethodInner`, so a method reading `self` would catch a slip here.
#[test]
fn the_bound_receiver_reaches_self() {
    run_test(
        r#"
        class C
          def initialize(n) = @n = n
          def get = @n
        end
        ms = [C.new(1).method(:get), C.new(2).method(:get)]
        res = []
        i = 0
        while i < 3000
          res = [ms[0].call, ms[1].call]
          i += 1
        end
        res
        "#,
    );
}

/// A `method_missing` proxy `Method` (from `respond_to_missing?`): the
/// inline path cannot express its dispatch and has to leave for the
/// runtime helper, which prepends the target name.
#[test]
fn a_method_missing_proxy() {
    run_test(
        r#"
        class P
          def respond_to_missing?(n, p) = n == :zap
          def method_missing(n, *a) = [n, a]
        end
        m = P.new.method(:zap)
        res = nil
        i = 0
        while i < 3000
          res = m.call(1, 2)
          i += 1
        end
        res
        "#,
    );
}

/// A call site alternating between a proxy `Method` and an ordinary one,
/// so the inline path and its bail-out both run at the same site.
#[test]
fn a_proxy_and_an_ordinary_method_at_one_site() {
    run_test(
        r#"
        class P
          def respond_to_missing?(n, p) = n == :zap
          def method_missing(n, *a) = [n, a]
          def real(x) = x + 1
        end
        o = P.new
        ms = [o.method(:zap), o.method(:real)]
        res = []
        i = 0
        while i < 6000
          res << ms[i % 2].call(i % 3)
          res.shift if res.size > 2
          i += 1
        end
        res
        "#,
    );
}

/// Wrong arity raises from the inline path's own check, with CRuby's
/// message.
#[test]
fn a_wrong_number_of_arguments() {
    run_test(
        r#"
        class C
          def one(a) = a
        end
        m = C.new.method(:one)
        res = nil
        i = 0
        while i < 3000
          begin
            m.call(1, 2)
          rescue ArgumentError => e
            res = e.message
          end
          i += 1
        end
        res
        "#,
    );
}

/// A block passed through `Method#call` reaches the callee's `yield`.
#[test]
fn a_block_travels_through_the_call() {
    run_test(
        r#"
        class C
          def each2
            yield 1
            yield 2
          end
        end
        m = C.new.method(:each2)
        acc = []
        i = 0
        while i < 3000
          acc = []
          m.call { |v| acc << v }
          i += 1
        end
        acc
        "#,
    );
}

/// A callee that is not a simple fixed-arity iseq (optional, rest and
/// keyword parameters) takes the generic argument marshaller instead of
/// the inline copy.
#[test]
fn a_callee_that_is_not_simple() {
    run_test(
        r#"
        class C
          def opt(a, b = 10) = a + b
          def rest(*a) = a
          def kw(a, k: 5) = a + k
        end
        o = C.new
        res = []
        i = 0
        while i < 3000
          res = [o.method(:opt).call(1), o.method(:opt).call(1, 2),
                 o.method(:rest).call(1, 2, 3), o.method(:kw).call(1)]
          i += 1
        end
        res
        "#,
    );
}

/// Floats crossing the call: the inline path saves and restores the
/// float registers around it, so a loop keeping floats live is the check.
#[test]
fn floats_live_across_the_call() {
    run_test(
        r#"
        class C
          def f(x) = x * 2.0
        end
        m = C.new.method(:f)
        z = 1.0
        w = 0.5
        i = 0
        while i < 30000
          z = z * 1.0000001 + m.call(w)
          w = z * 0.25
          i += 1
        end
        [z.round(6), w.round(6)]
        "#,
    );
}

/// `Method#call` on a builtin (a C function, not an iseq): the callee is
/// not a simple iseq, so this is the other side of the `not_simple`
/// branch.
#[test]
fn a_builtin_behind_a_method_object() {
    run_test(
        r#"
        m = "hello".method(:upcase)
        n = 10.method(:+)
        res = []
        i = 0
        while i < 3000
          res = [m.call, n.call(5)]
          i += 1
        end
        res
        "#,
    );
}

/// The same arity message from the inlined `send`, which shares the
/// argument copy this path was modeled on.
#[test]
fn a_wrong_number_of_arguments_through_send() {
    run_test(
        r#"
        class C
          def one(a) = a
        end
        o = C.new
        res = nil
        i = 0
        while i < 3000
          begin
            o.send(:one, 1, 2)
          rescue ArgumentError => e
            res = e.message
          end
          i += 1
        end
        res
        "#,
    );
}

// The binding of a `Method#to_proc` proc is no frame of the method: the
// method's receiver, no local variables (its parameters included), and
// the same for a method written in Ruby, in Rust, or by the program
// (#3318). `Array#first` and `Integer#times` are bodies of the core that
// nothing has called yet (#3317).
#[test]
fn method_proc_bindings_have_no_local_variables() {
    run_test_once(
        r#"
        class MpbUser
          def plain(a, k: 1) = (b = a)
          define_method(:blocky) { |q| r = q }
          attr_reader :attr
          def self.single(z) = z
          alias_method :other, :plain
        end
        def mpb_top(a) = (t = a)
        u = MpbUser.new
        c = Complex(2, 5)
        [u.method(:plain), u.method(:blocky), u.method(:attr), u.method(:other),
         MpbUser.method(:single), method(:mpb_top), MpbUser.instance_method(:plain).bind(u),
         [1, 2].method(:first), 3.method(:times), Set.method(:new), c.method(:numerator),
         "ab".method(:bytes), (1..3).method(:collect), 1.method(:nonzero?),
         {a: 1}.method(:select), [].method(:size), [1, 2].method(:[])].map do |m|
          f = m.to_proc
          b = f.binding
          info = [m.name, b.receiver.equal?(m.receiver), b.local_variables,
                  b.local_variable_defined?(:a), b.eval("self").equal?(m.receiver),
                  b.eval("__method__"), (b.eval("a") rescue $!.class)]
          b.local_variable_set(:temp, 42)
          [info, b.local_variables, b.eval("temp"), f.binding.local_variables]
        end
        "#,
    );
}

// Where such a binding says it is: at the method, if a `def` or a block
// made it, and nowhere (`(binding)`) if nothing of the program did. It
// stays there whatever the binding evaluates.
#[test]
fn method_proc_bindings_are_where_the_method_is() {
    run_test_once(
        r#"
        class MpbPlace
          def plain(a) = a
          define_method(:blocky) { |q| q }
          attr_reader :attr
          alias_method :other, :plain
        end
        u = MpbPlace.new
        line = __LINE__
        [:plain, :blocky, :attr, :other].map { |n| u.method(n) }.push([].method(:size)).map do |m|
          b = m.to_proc.binding
          place = -> { l = b.source_location; l[0] == __FILE__ ? l[1] - line : l }
          before = place.()
          b.eval("x = 1")
          [m.name, before, place.(), b.eval("__FILE__") == __FILE__,
           (b.eval("raise 'x'") rescue $!.backtrace_locations[0].label)]
        end
        "#,
    );
}

// The code such a binding evaluates sees the constants the method's body
// sees, and a `def` in it goes where one in the method's body goes. A
// method that is no `def` (a block, an attribute, a native function) has
// the toplevel's scope.
#[test]
fn method_proc_bindings_have_the_methods_scope() {
    run_test_once(
        r#"
        module MpbScope
          X = :mx
          class C
            Y = :cy
            def plain(a) = a
            def self.single(z) = z
            define_method(:blocky) { |q| q }
            attr_reader :attr
          end
        end
        MpbAnon = Class.new { def anon = 1 }
        def mpb_scope_top = 1
        c = MpbScope::C.new
        where = lambda do |name|
          [Object, MpbScope::C, MpbAnon, Array].filter_map do |k|
            if k.public_instance_methods(false).include?(name) then [k, :public]
            elsif k.private_instance_methods(false).include?(name) then [k, :private]
            end
          end
        end
        [c.method(:plain), MpbScope::C.method(:single), c.method(:blocky), c.method(:attr),
         MpbAnon.new.method(:anon), method(:mpb_scope_top), [1].method(:size)].each_with_index.map do |m, i|
          b = m.to_proc.binding
          name = :"mpb_made_#{i}"
          b.eval("def #{name} = 1")
          [m.name, (b.eval("[X, Y]") rescue $!.class), b.eval("Module.nesting"), where.(name)]
        end
        "#,
    );
}

// Each binding has variables of its own, and a copy shares them.
#[test]
fn method_proc_bindings_are_separate() {
    run_test_once(
        r#"
        f = "ab".method(:bytes).to_proc
        b = f.binding
        c = b.dup
        b.local_variable_set(:q, 1)
        other = f.binding
        res = [b.local_variables, c.local_variables, other.local_variables,
               b.local_variable_get(:q),
               (begin; b.eval("yield"); rescue SyntaxError; $!.class; end),
               b.eval("defined?(super)"), b.eval("block_given?")]
        200.times do |i|
          x = [i].method(:first).to_proc.binding
          x.local_variable_set(:v, i)
          raise unless x.eval("v") == i && x.receiver == [i]
        end
        res
        "#,
    );
}

// `TOPLEVEL_BINDING` is made before there is a script: it is at `<main>`,
// line 0, and stays there whatever it evaluates (#3322). A Binding made
// at a call site is where that call is.
#[test]
fn the_toplevel_binding_is_at_main() {
    run_test_once(
        r#"
        before = TOPLEVEL_BINDING.source_location
        TOPLEVEL_BINDING.eval("mpb_toplevel_local = 1")
        l = TOPLEVEL_BINDING.source_location
        line = __LINE__
        here = binding
        [before, l, TOPLEVEL_BINDING.dup.source_location, l[0].encoding.to_s, l[0].frozen?,
         here.source_location[1] - line, here.dup.source_location[1] - line,
         proc { binding }.call.source_location[1] - line]
        "#,
    );
}

// The scope is the one the `def` ran in as it stands, not a copy: its
// last `private` or `module_function` counts.
#[test]
fn method_proc_bindings_have_the_standing_visibility_of_the_scope() {
    run_test_once(
        r#"
        vis = ->(m, n) do
          if m.private_method_defined?(n, false) then :private
          elsif m.protected_method_defined?(n, false) then :protected
          elsif m.public_method_defined?(n, false) then :public
          end
        end
        class MpbStand1; def a = 1; private; def b = 2; end
        class MpbStand2; private; def a = 1; public; end
        module MpbStand3; def self.a = 1; module_function; end
        res = [MpbStand1, MpbStand2].map do |c|
          c.new.method(:a).to_proc.binding.eval("def x = 1")
          vis[c, :x]
        end
        MpbStand3.method(:a).to_proc.binding.eval("def x = 1")
        res << [MpbStand3.singleton_methods.sort, vis[MpbStand3, :x]]
        "#,
    );
}

// The file name of a source location is the String the iseq holds in
// CRuby: frozen, an fstring, and one object whoever hands it out (#3328).
#[test]
fn source_locations_share_one_frozen_file_name() {
    run_test_once(
        r#"
        def sl_foo = 1
        pr = proc {}
        SL_X = 1
        class SlK; attr_reader :a; define_method(:b) {}; end
        m = method(:sl_foo)
        tp_path = nil
        TracePoint.new(:call) { |tp| tp_path ||= tp.path }.enable { sl_foo }
        names = [
          m.source_location[0], m.unbind.source_location[0], pr.source_location[0],
          lambda {}.source_location[0], m.to_proc.source_location[0],
          binding.source_location[0], m.to_proc.binding.source_location[0],
          Object.const_source_location(:SL_X)[0], caller_locations(0, 1)[0].path, tp_path,
          SlK.instance_method(:a).source_location[0], SlK.instance_method(:b).source_location[0],
        ]
        other = (eval("def sl_ev = 1", nil, "sl_ev.rb", 5); method(:sl_ev).source_location[0])
        main = TOPLEVEL_BINDING.source_location[0]
        [names.map(&:frozen?), names.map { |n| n.equal?(names[0]) }, names.map { |n| n.equal?(-n) },
         [other, other.frozen?, other.equal?(names[0]), other.equal?(-"sl_ev.rb")],
         [main.frozen?, main.equal?(-main)],
         m.source_location.frozen?, m.source_location.equal?(m.source_location),
         (m.source_location[0] << "x" rescue $!.class)]
        "#,
    );
}

// A Binding whose place is not a call site of its frame — the Proc of a
// block a method was given, `binding` called through `send` — has the
// same file name object as the others.
#[test]
fn bindings_of_passed_blocks_share_the_file_name() {
    run_test_once(
        r#"
        def sl_given(&b) = b.binding
        def sl_sent = send(:binding)
        names = [sl_given { }.source_location[0], sl_sent.source_location[0], binding.source_location[0]]
        [names.map(&:frozen?), names.map { |n| n.equal?(names[2]) }]
        "#,
    );
}
