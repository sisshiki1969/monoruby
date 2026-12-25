extern crate monoruby;
use monoruby::tests::*;

// `super` inside a `define_method` body searches for the super method
// under the name the body was *called* as, not the name it was first
// installed under (CRuby resolves ZSUPER with the entry's `called_id`).
// One proc installed under several names therefore has a frame-dependent
// super target — which the JIT already declines to resolve at compile
// time, and which the VM must not stamp into its inline cache either
// (issue #1346).
//
// The names are resolved per call, so every case below calls the same
// body under both names, and through the invoker boundaries (`send`,
// `Method#call`, `bind_call`) where the callsite PC is unavailable and
// the name comes from the dispatch itself.

const LOOP: usize = if cfg!(feature = "gc-stress") { 20 } else { 300 };

#[test]
fn one_proc_under_two_names_supers_under_the_called_name() {
    run_test(
        r#"
        class SupBase
          def a = "Base#a"
          def b = "Base#b"
        end
        class SupSub < SupBase
          body = -> () { "Sub(" + super() + ")" }
          define_method(:a, body)
          define_method(:b, body)
        end
        o = SupSub.new
        [o.a, o.b, o.b, o.a]
        "#,
    );
}

/// The registration order must not decide the answer.
#[test]
fn registration_order_does_not_pick_the_super_name() {
    run_test(
        r#"
        class SupBase2
          def a = "Base#a"
          def b = "Base#b"
        end
        class SupSub2 < SupBase2
          body = -> () { "Sub(" + super() + ")" }
          define_method(:b, body)
          define_method(:a, body)
        end
        o = SupSub2.new
        [o.a, o.b]
        "#,
    );
}

/// Through the invoker boundaries, where the callee frame carries no
/// callsite PC and the name comes from the dispatch.
#[test]
fn invoker_entry_supers_under_the_called_name() {
    run_test(
        r#"
        class SupBase3
          def a = "Base#a"
          def b = "Base#b"
        end
        class SupSub3 < SupBase3
          body = -> () { "Sub(" + super() + ")" }
          define_method(:a, body)
          define_method(:b, body)
        end
        o = SupSub3.new
        [
          o.send(:b), o.send(:a),
          o.public_send(:b),
          o.method(:b).call, o.method(:a).call,
          SupSub3.instance_method(:b).bind_call(o),
        ]
        "#,
    );
}

/// The same site called under both names in a hot loop: the VM must not
/// cache one answer, and the JIT must not compile one in.
#[test]
fn a_hot_site_does_not_cache_one_super_target() {
    run_test(&format!(
        r#"
        class SupBase4
          def a = "Base#a"
          def b = "Base#b"
        end
        class SupSub4 < SupBase4
          body = -> () {{ "Sub(" + super() + ")" }}
          define_method(:a, body)
          define_method(:b, body)
        end
        o = SupSub4.new
        r = []
        {LOOP}.times {{ r << o.a; r << o.b }}
        r.uniq.sort
        "#
    ));
}

/// The shapes that must keep their existing answers: a separate block
/// per name, an `alias_method` (super searches under the *original*
/// name), and one body occupying several ancestor-chain positions.
///
/// `run_test_once`: `Twice` includes a fresh anonymous module on every
/// execution of its body, so a repeated run in the same process would
/// keep growing the chain. The inner loop warms the JIT within the one
/// run instead.
#[test]
fn neighbouring_shapes_are_unchanged() {
    run_test_once(&format!(
        r#"
        class SupBase5
          def a = "Base#a"
          def b = "Base#b"
        end
        class SupSub5 < SupBase5
          [:a, :b].each {{ |n| define_method(n) {{ "Sub(" + super() + ")" }} }}
        end

        class Al1; def name = "Al1#name"; end
        class Al2 < Al1; def name = "Al2(" + super + ")"; end
        class Al3 < Al2; alias_method :name3, :name; end

        class TwiceBase
          def self.whatever
            mod = Module.new do
              def a(ary); ary << "anon"; super; end
            end
            include mod
          end
          def a(ary); ary << "non-anon"; end
        end
        class Twice < TwiceBase
          whatever
          whatever
        end

        o = SupSub5.new
        r = []
        {LOOP}.times {{ r << [o.a, o.b, Al3.new.name3, Twice.new.a([])] }}
        r.uniq
        "#
    ));
}

/// `super` with implicit arguments from a `define_method` body still
/// raises, and the message is CRuby's.
#[test]
fn zsuper_from_a_define_method_body_still_raises() {
    run_test(
        r#"
        class SupBase6
          def a = "Base#a"
        end
        class SupSub6 < SupBase6
          define_method(:a) { super }
        end
        begin
          SupSub6.new.a
        rescue => e
          [e.class, e.message]
        end
        "#,
    );
}

/// One block under many operator names. The class under it answers each
/// operator with its own name.
const OPERATORS: &str = r#"
    names = %i[z + - * / % ** & | ^ << >> == != < > <= >= <=> === =~ !~ +@ -@ ~ ! []
               coerce to_s to_str to_a to_ary to_proc to_hash call each]
    base = Class.new do
      def z(*) = :z
      (names - %i[coerce to_s to_str to_a to_ary to_proc to_hash each]).each do |n|
        class_eval("def #{n}(*a) = [:#{n}, *a]")
      end
      def []=(*a)
        $super_set = [:[]=, *a]
      end
      def coerce(o) = [o, 40]
      def to_s = "to_s"
      def to_str = "to_str"
      def to_a = [:to_a]
      def to_ary = [:to_ary, 1]
      def to_proc = ->(x) { [:to_proc, x] }
      def to_hash = { to_hash: 1 }
      def each = yield(:each)
    end
    names << :[]=
    sub = Class.new(base) do
      names.each { |n| define_method(n) { |*args, &b| super(*args, &b) } }
    end
    o = sub.new
    kw = ->(**k) { k }
"#;

/// Called by an operator, whose instruction is no send: compiled into a
/// call, or through a generic helper (#3094).
#[test]
fn an_operator_supers_under_its_own_name() {
    run_test_with_prelude(
        r##"
        y = 2
        o[1] = 2
        s = [$super_set]
        o[1, 2] = 3
        s << $super_set
        o[3] += [4]
        s << $super_set
        x = o
        x += 1
        s << x
        s << [o + 1, o - 1, o * 1, o / 1, o % 1, o ** 1, o & 1, o | 1, o ^ 1, o << 1, o >> 1]
        s << [o == 1, o != 1, o < 1, o > 1, o <= 1, o >= 1, o <=> 1, o === 1, o =~ 1, o !~ 1]
        s << [+o, -o, ~o, !o, o[1], o[1, 2], o.(5), o - y, o < y, o[y]]
        s << [(o < 1 ? 1 : 2), (case 1 when o then :w end)]
        s
        "##,
        OPERATORS,
    );
}

/// Called by the interpreter itself: conversions, `coerce`, `for`, a
/// Symbol block, natives that call back.
#[test]
fn an_implicit_call_supers_under_its_own_name() {
    run_test_with_prelude(
        r##"
        s = ["#{o}", 1 + o, 1.5 + o, 2**70 + o, "a" + o, [0] + o, [*o]]
        a, b = o
        s << a << b << [1].map(&o) << kw.(**o)
        for i in o do s << i end
        s << [o].map(&:-@) << [o].map(&:to_s) << [o, 1].inject(:+)
        s << String(o) << Array(o) << [o].join << format("%s", o)
        s << [1].sum(o) << (1 == o)
        s
        "##,
        OPERATORS,
    );
}

/// `Method#call` and its aliases, which JIT code turns into a call of the
/// method itself, and the operators called by name.
#[test]
fn an_operator_called_by_name_or_through_a_method_object() {
    run_test_with_prelude(
        r##"
        m = o.method(:-)
        n = :-
        [m.call(3), m[3], m === 3, m.(3), [3].map(&m), m.unbind.bind_call(o, 3),
         o.send(:-, 3), o.send(n, 3), o.public_send(:-, 3), o.__send__(:-@)]
        "##,
        OPERATORS,
    );
}

/// Entered by a `super` of another method: the name is the one that
/// `super` searched for.
#[test]
fn a_body_entered_by_super_goes_on_under_that_name() {
    run_test_with_prelude(
        r##"
        [low.new.a, low.new.b, low.new.c, -low.new, mid.new.c, mid.new.send(:c),
         low.new.method(:a).super_method.call, mid.instance_method(:a).bind_call(low.new),
         [low.new].map(&:b), two.a, two.b, -two, two.send(:b)]
        "##,
        r#"
        base = Class.new do
          def z = [:z]
          def a = [:a]
          def b = [:b]
          def -@ = [:-@]
        end
        names = %i[z a b -@]
        mid = Class.new(base) do
          names.each { |n| define_method(n) { [n] + super() } }
          alias c b
        end
        low = Class.new(mid) do
          def a = [:low] + super
          def b = [:low] + super
          def c = [:low] + super
          def -@ = [:low] + super
        end
        mod = -> { Module.new { names.each { |n| define_method(n) { [:m, n] + super() } } } }
        two = base.new.extend(mod.()).extend(mod.())
        "#,
    );
}

/// One body twice in a chain with another between: the upper one used to
/// be taken for the lower, and the two called each other until the stack
/// ran out.
#[test]
fn a_repeated_body_with_another_between() {
    run_test_with_prelude(
        r##"
        name = :a
        r = [defs, blocks, both].map { |o| [o.a, o.send(name), o.public_send("a"), [o].map(&:a)] }
        r << dd.d
        r
        "##,
        r#"
        base = Class.new { def a = [:base]; def d = [defined?(super)] }
        by_def = -> { Module.new { def a = [1] + super } }
        by_block = -> { Module.new { define_method(:a) { [2] + super() } } }
        between = Module.new { def a = [:between] + super }
        defs = base.new.extend(by_def.()).extend(between).extend(by_def.())
        blocks = base.new.extend(by_block.()).extend(between).extend(by_block.())
        k = Class.new(base) do
          include by_def.()
          prepend by_def.()
          def a = [:k] + super
        end
        both = k.new
        d = -> { Module.new { def d = [defined?(super)] + (defined?(super) ? super : []) } }
        dd = base.new.extend(d.()).extend(d.())
        "#,
    );
}
