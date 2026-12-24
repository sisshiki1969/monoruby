//! A call site whose method does not exist dispatches `method_missing`
//! from compiled code, instead of leaving the JIT on every execution.
//!
//! The compiled form is guarded by the receiver class and the class
//! version, so everything that can make the name resolve — a definition on
//! the class or an ancestor, `define_method`, another receiver class —
//! has to take the call back off it.

extern crate monoruby;
use monoruby::tests::*;

/// The dispatch itself, from a loop hot enough to compile: the name, the
/// arguments, a block, and keywords all arrive as they do in the
/// interpreter.
#[test]
fn method_missing_from_compiled_code() {
    run_test(
        r##"
        class MM
          def method_missing(name, *args, **kw, &blk)
            [name, args, kw, blk ? blk.call : nil]
          end
          def respond_to_missing?(*) = true
        end
        m = MM.new
        res = []
        i = 0
        while i < 60
          res << m.whatever
          res << m.whatever(1, 2)
          res << m.whatever(i % 2)
          res << m.whatever(k: 1)
          res << (m.whatever { :from_block })
          res << m.whatever(*[3, 4])
          i += 1
        end
        res.uniq
        "##,
    );
}

/// Defining the method afterwards has to take the call site off the
/// compiled `method_missing` — the class version guard is what does it.
#[test]
fn a_later_definition_takes_over() {
    run_test_once(
        r##"
        class Late
          def method_missing(name, *args) = [:missing, name]
        end
        o = Late.new
        before = []
        i = 0
        while i < 60
          before << o.arrives
          i += 1
        end
        class Late
          def arrives = :defined
        end
        after = []
        i = 0
        while i < 60
          after << o.arrives
          i += 1
        end
        # ... and removing it again goes back to method_missing.
        class Late
          remove_method :arrives
        end
        again = []
        i = 0
        while i < 60
          again << o.arrives
          i += 1
        end
        [before.uniq, after.uniq, again.uniq]
        "##,
    );
    // The definition can arrive on a superclass, or through define_method.
    run_test_once(
        r##"
        class Base; end
        class Sub < Base
          def method_missing(name, *args) = [:missing, name]
        end
        o = Sub.new
        before = []
        i = 0
        while i < 60
          before << o.later
          i += 1
        end
        Base.define_method(:later) { :from_base }
        after = []
        i = 0
        while i < 60
          after << o.later
          i += 1
        end
        [before.uniq, after.uniq]
        "##,
    );
}

/// One call site, two receiver classes, only one of which has the method:
/// the receiver class guard keeps them apart.
#[test]
fn one_site_with_and_without_the_method() {
    run_test(
        r##"
        class Has
          def poke(x) = [:has, x]
        end
        class Hasnt
          def method_missing(name, *args) = [:hasnt, name, args]
        end
        objs = [Has.new, Hasnt.new]
        res = []
        i = 0
        while i < 60
          objs.each { |o| res << o.poke(1) }
          i += 1
        end
        res.uniq
        "##,
    );
}

/// With no `method_missing` anywhere, the compiled call raises what the
/// interpreter raises — including the wording and the class, which differ
/// between a receiver-qualified call (NoMethodError) and a receiverless
/// one (NameError, "undefined local variable or method").
#[test]
fn without_method_missing_the_error_matches() {
    run_test(
        r##"
        class Plain
          def call_it
            i = 0
            msg = nil
            while i < 60
              begin
                self.no_such_method
              rescue NoMethodError => e
                msg = [e.class.to_s, e.message]
              end
              i += 1
            end
            msg
          end
          def vcall_it
            i = 0
            msg = nil
            while i < 60
              begin
                no_such_method
              rescue NameError => e
                # The receiver's `inspect` carries its address; the part
                # before it is what this test is about.
                msg = [e.class.to_s, e.message.sub(/ for .*/, "")]
              end
              i += 1
            end
            msg
          end
        end
        [Plain.new.call_it, Plain.new.vcall_it]
        "##,
    );
}

/// `super` with no super method reaches `method_missing` too — it names
/// the running method rather than a call-site name, so it stays on the
/// interpreter's path; it must still answer.
#[test]
fn super_without_a_super_method() {
    run_test(
        r##"
        class Parent
          def method_missing(name, *args) = [:missing, name, args]
        end
        class Child < Parent
          def orphan(x)
            i = 0
            r = nil
            while i < 60
              r = super
              i += 1
            end
            r
          end
        end
        Child.new.orphan(7)
        "##,
    );
}

/// `method_missing` turning the caller's block literal into a Proc moves
/// the caller's frame to the heap in the middle of the call. The caller
/// must carry on against the heap copy: locals assigned after the call
/// used to land in the abandoned stack frame and read back as `nil`
/// (#1823). This is the interpreter's half — `f` runs once.
#[test]
fn block_captured_by_method_missing_in_the_vm() {
    run_test_once(
        r##"
        class Cap
          def method_missing(*, &b) = b
        end
        def f
          o = Cap.new
          pr = o.bar { 7 }
          x = 1
          y = 2
          [o.class, x, y, pr.call]
        end
        f
        "##,
    );
}

/// The compiled half of #1823: a block literal handed to `method_missing`
/// from compiled code, whether `method_missing` captures it as a Proc or
/// only yields to it, sees the caller's locals and has its stores seen by
/// the caller; and a `method_missing` that defines the missing method
/// leaves nothing cached behind it.
#[test]
fn block_captured_by_method_missing_in_compiled_code() {
    run_test(
        r##"
        class Cap
          def method_missing(name, *a, &b) = b ? b : name
          def respond_to_missing?(*) = true
        end
        class Yld
          def method_missing(name, *a) = yield(*a)
        end
        class Dfn
          def method_missing(name, *a)
            self.class.define_method(name) { |*x| [name, x] }
            send(name, *a)
          end
        end
        def t1(i)
          y = Yld.new; s = 0; y.foo(i) { |v| s += v }; t = s * 2; [s, t]
        end
        def t2(i)
          o = Cap.new; acc = []
          [1, 2].each { |k| pr = o.bar { k + i }; z = k * 10; acc << [pr.call, z] }
          q = acc.size; [acc, q]
        end
        def t3(i)
          d = Dfn.new; a = d.qux(i); b = d.qux(i + 1); [a, b]
        end
        def t4(i)
          o = Cap.new; n = o.zz; w = i + 1; [n, w]
        end
        def t5(i)
          o = Cap.new; f = i * 1.5; pr = o.bar { f }; g = f + 1.0; [g, pr.call]
        end
        def t6
          o = Cap.new; a = 1; o.bar { a += 1 }.call; b = a + 10; [a, b]
        end
        r = []
        40.times { |i| r = [t1(i), t2(i), t3(i), t4(i), t5(i), t6] }
        i = 0; s = 0; o = Cap.new
        while i < 50
          pr = o.bar { s += 1 }
          pr.call
          u = i
          i += 1
        end
        r << [i, s, u]
        "##,
    );
}

/// The arguments of the dispatch: more of them than the buffer on the
/// stack holds, splats anywhere in the list, and a splat with keywords.
#[test]
fn any_number_of_arguments() {
    run_test(
        r##"
        class MM
          def method_missing(name, *args, **kw) = [name, args, kw]
          def respond_to_missing?(*) = true
        end
        m = MM.new
        e, one, many = [], [1], (1..12).to_a
        res = []
        i = 0
        while i < 60
          res << m.w(1, 2, 3, 4, 5, 6, 7)
          res << m.w(1, 2, 3, 4, 5, 6, 7, 8, 9, 10)
          res << m.w(*e) << m.w(*one) << m.w(*many)
          res << m.w(0, *many) << m.w(*many, 0) << m.w(*one, 0, *many)
          res << m.w(0, *many, k: 1) << m.w(*one, **{ k: 2 })
          res << m.w(*nil) << m.w(*(1..3))
          i += 1
        end
        res.uniq
        "##,
    );
}

/// The backtrace of an exception out of `method_missing`: a method the
/// program defined has its own line in it, however the call got there, and
/// the default `BasicObject#method_missing` has none (#3014).
#[test]
fn backtrace_of_method_missing() {
    run_test_with_prelude(
        r##"
        seen = []
        25.times do
          seen << at { Plain.new.foo } << at { undefined_name } << at { undefined_call(1) }
          seen << at { Plain.new.send(:foo) } << at { Plain.new + 1 } << at { Plain.new[1] = 2 }
          seen << at { Raises.new.foo } << at { Raises.new.send(:foo) }
          seen << at { Raises.new.method_missing(:foo) }
          seen << at { Raises.new + 1 } << at { -Raises.new } << at { Raises.new[1] }
          seen << at { Raises.new[1] = 2 } << at { Raises.new.x = 2 }
          seen << at { Supers.new.foo } << at { Supers.new.send(:foo) }
          seen << at { Arity.new.foo(1) } << at { Arity.new.send(:foo, 1) }
          seen << at { Block.new.foo } << at { Child.new.none } << at { Deep.new.foo }
        end
        seen.uniq
        "##,
        r##"
        BASE = __LINE__
        class Plain; end
        class Raises
          def method_missing(name, *args)
            raise "from method_missing"
          end
        end
        class Supers
          def method_missing(name, *args)
            super
          end
        end
        class Arity
          def method_missing(name) = 1
        end
        class Block
          define_method(:method_missing) { |name, *args| raise "block" }
        end
        class Child < Raises
          def none = super
        end
        class Deep
          def method_missing(name, *args) = Raises.new.bar(1)
        end
        def at
          yield
        rescue StandardError => e
          frames = e.backtrace.take_while { |l| !l.include?("#at'") }
          # The calls are in the test's code, whose first line the two
          # harness runs do not share.
          [e.class, frames.map { |l| l =~ /:(\d+):in '(.*)'/ and $2.start_with?("block (") ? $2 : [$1.to_i - BASE, $2] }]
        end
        "##,
    );
}

/// A class that has no `method_missing` at all reports that.
#[test]
fn method_missing_undefined() {
    run_test_once(
        r##"
        class None < BasicObject
          undef_method :method_missing
        end
        o = None.new
        res = []
        i = 0
        while i < 200
          begin
            o.foo(1)
          rescue NoMethodError => e
            res << e.class << e.name
          end
          i += 1
        end
        res.uniq
        "##,
    );
}

/// The compiled call of `method_missing(:name, ...)`: every parameter
/// list it can have, under every way to write the call. The register the
/// name would be in belongs to the caller, so each call sits next to
/// something else that is live there: a local, an unboxed Float, an Array
/// that is not built yet.
#[test]
fn direct_call_of_method_missing() {
    let classes = [
        "def method_missing(n, *a) = [n, a]",
        "def method_missing(n, a) = [n, a]",
        "def method_missing(n) = n",
        "def method_missing(n, *a) = a[0]",
        "def method_missing(n, *a) = 1",
        "def method_missing(n, a = 5, *r, z) = [n, a, r, z]",
        "private def method_missing(n, a = 1, b = 2) = [a, b, n]",
        "def method_missing(n, *a, **k) = [n, a, k]",
        "def method_missing(n, *a, k: 1) = [n, a, k]",
        "def method_missing(n, k:) = [n, k]",
        "def method_missing(*a) = a",
        "def method_missing(n, *a) = [n, a.size, block_given? ? yield(a.first) : 0]",
        "def method_missing(n, *a, &b) = b ? a.each { |x| b.call(x) } : a",
        "def method_missing(n, *a, &b) = TGT.send(n, *a, &b)",
        "def method_missing(n, ...) = TGT.send(n, ...)",
        "def method_missing(n, *a) = n.end_with?('=') ? [:set, a] : [n, a.first]",
        "def method_missing(n, *a) = binding.local_variables.map { |v| binding.local_variable_get(v) }",
        "def method_missing(n, x = nil) = x.is_a?(Float) ? x * 2.0 : [n, x]",
        "def method_missing(n, *a) = [__method__, __callee__, caller_locations(1, 1)[0].label, a]",
        "define_method(:method_missing) { |n, *a| [n, a, :dm] }",
        "def orig(n, *a) = [:orig, __method__, n, a]; alias method_missing orig",
    ];
    let calls = [
        "o.foo",
        "o.foo(1)",
        "o.foo(i, x, 3)",
        "y = 7; [o.foo(8), y]",
        "f = i * 0.5; g = f + 1.0; [o.foo(f), o.foo(1), f, g]",
        "[[1, i], o.foo(3), [i]]",
        "a, b = [i, 2], o.foo([i], 5); [a, b]",
        "[(1..i), o.foo((i..3))]",
        "o.foo(o.bar(1), o.baz(2, x))",
        "o.foo(1) { |v| x += 1; [v, x] }",
        "o.foo(1, 2) { |v| break [v, :brk] }",
        "[1].each { |z| o.foo(z) { |v| return [:ret, v, i] } }; :no",
        "pr = proc { |v| [v, i] }; o.foo(1, &pr)",
        "o.foo(1, &:to_s)",
        "[(o.foo = 5), x]",
        "o[i, 2]",
        "o&.foo(1)",
        "o.foo(1, k: 2)",
        "j = 0; r = []; while j < 3; r << o.foo(j); j += 1; end; r",
    ];
    let mut prelude = String::from(
        "class Tgt; def foo(*a) = [:t, a]; def method_missing(n, *a) = [:tm, n, a]; end\nTGT = Tgt.new\n",
    );
    for (i, class) in classes.iter().enumerate() {
        prelude += &format!("class M{i}\n{class}\nend\n");
    }
    let mut body = String::from("[\n");
    for (c, call) in calls.iter().enumerate() {
        for i in 0..classes.len() {
            prelude += &format!("def c_{c}_{i}(o, i)\nx = 3\n{call}\nend\n");
            body += &format!("sig {{ |i| c_{c}_{i}(M{i}::I, i) }},\n");
        }
    }
    body += "]";
    for i in 0..classes.len() {
        prelude += &format!("M{i}::I = M{i}.new\n");
    }
    prelude += r##"
        def sig
          h = 0
          n = 0
          while n < 6
            s = begin
              yield(n & 3).inspect
            rescue ArgumentError, NoMethodError => e
              [e.class, e.message].inspect
            end
            h = (h * 31 + s.sum) % 1_000_003
            n += 1
          end
          h
        end
    "##;
    run_test_with_prelude(&body, &prelude);
}

/// What the compiled call assumed can change: `method_missing` itself is
/// redefined, removed or shadowed, the missing method arrives, the
/// receiver becomes another class.
#[test]
fn direct_call_follows_definitions() {
    run_test_once(
        r##"
        class Base
          def method_missing(n, *a) = [:base, n, a]
        end
        class Sub < Base
          def method_missing(n, *a) = [:sub, n, a]
        end
        class Other
          def method_missing(n, *a) = [:other, n, a]
        end
        def call(o, x) = o.foo(x)
        def many(o) = (1..150).map { |i| call(o, i % 2) }.uniq
        o = Sub.new
        seen = [many(o)]
        class Sub
          def method_missing(n, *a) = [:again, n, a]
        end
        seen << many(o)
        Sub.send(:remove_method, :method_missing)
        seen << many(o)
        def o.method_missing(n, *a) = [:single, n, a]
        seen << many(o) << many(Sub.new) << many(Other.new)
        class Base
          def foo(x) = [:defined, x]
        end
        seen << many(o) << many(Sub.new) << many(Other.new)
        class Base
          private :foo
        end
        seen << many(o) << many(Sub.new)
        seen
        "##,
    );
}

/// The default `method_missing`, reached from the program's own, words its
/// error by how the call was written: that has to be told to it by the
/// compiled call too, and not be what an earlier call left.
#[test]
fn direct_call_keeps_the_call_style() {
    run_test_with_prelude(
        r##"
        o = Style.new
        [o.bare, o.fcall, o.on_self, o.from_outside, o.answered, outside(o), o.by_name]
        "##,
        r##"
        class Style
          def method_missing(n, *a)
            return a.size if n.end_with?("!")
            return super if n.start_with?("s_")
            BasicObject.instance_method(:method_missing).bind_call(self, n, *a)
          end
          def report
            yield
          rescue NameError => e
            [e.class, e.message, e.name, (e.args if e.is_a?(NoMethodError)),
             (e.private_call? if e.is_a?(NoMethodError))]
          end
          def bare = [report { s_bare }, report { d_bare }]
          def fcall = [report { s_call(1) }, report { d_call(1) }]
          def on_self = [report { self.s_self }, report { self.d_self }]
          def from_outside = [report { Style.new.s_out }, report { Style.new.d_out(1, 2) }]
          # Each leaves its own style behind, unread.
          def answered = [ok!, report { Style.new.d_after }, ok!(1), report { Style.new.d_after }]
          def by_name = [report { d_name }, report { Style.new.s_name }]
        end
        def outside(o)
          [o.report { o.s_x }, o.report { o.d_x }, o.report { o&.s_y(1) }]
        end
        "##,
    );
}

/// `method_missing` goes on in the interpreter from the middle of its
/// inlined body (an unseen class, an exception, a captured frame), or
/// unwinds through it.
#[test]
fn direct_call_leaves_the_compiled_body() {
    run_test_with_prelude(
        r##"
        o = Leaves.new
        (0..11).map { |i| o.run(i) } + [o.nest(3), o.thrown]
        "##,
        r##"
        class Leaves
          def method_missing(n, *a)
            v = a[0]
            raise ArgumentError, "odd #{n}" if v == 7
            w = v + v
            v == 5 ? (@b = binding; w) : [n, w, a]
          end
          def run(i)
            x = i * 0.5
            v = case i % 4
                when 0 then i
                when 1 then x
                when 2 then "s"
                else i
                end
            r = begin
              foo(v)
            rescue ArgumentError => e
              e.message
            end
            i == 5 ? foo(5) : nil
            [r, x, @b && @b.local_variable_get(:a)]
          end
          def nest(i) = i == 0 ? [] : [bar(i), nest(i - 1), baz(i)]
          def thrown = [catch(:t) { each_foo(1, 2) { |v| throw :t, v } }, x_(1, 2)]
          def each_foo(*a) = a.each { |v| yield v }
        end
        "##,
    );
}
