extern crate monoruby;
use monoruby::tests::*;

// `Array#clone` / `#dup` and `Hash#clone` / `#dup` against `Kernel#clone`
// / `#dup` (#2673). Array keeps a `clone` and a `dup` of its own for
// speed; they have to answer as Kernel's do: `freeze:`, a singleton class
// of the copy's own, the instance variables. Hash has none of its own.

const HELPER: &str = r#"
  t = ->(&b) { begin; b.call; rescue Exception => e; [e.class.to_s, e.message]; end }
"#;

fn run(body: &str) {
    run_test(&format!("{HELPER}\n{body}"));
}

#[test]
fn array_clone_takes_freeze() {
    run(r#"
        res = []
        res << t.() { [1].clone(freeze: true).frozen? }
        res << t.() { [1].clone(freeze: false).frozen? }
        res << t.() { [1].clone(freeze: nil).frozen? }
        res << t.() { [1].freeze.clone(freeze: true).frozen? }
        res << t.() { [1].freeze.clone(freeze: false).frozen? }
        res << t.() { [1].freeze.clone(freeze: nil).frozen? }
        res << t.() { [1].freeze.clone.frozen? }
        res << t.() { [1].freeze.dup.frozen? }
        res << t.() { [1, [2]].clone(freeze: true) }
        res << t.() { a = [1]; b = a.clone(freeze: false); b << 2; [a, b] }
        res << t.() { [1].clone(freeze: 1) }
        res << t.() { [1].clone(freeze: "x") }
        res << t.() { [1].clone(1) }
        res << t.() { [1].clone(foo: 1) }
        res << t.() { [1].dup(1) }
        res << t.() { [1].dup(freeze: true) }
        res
    "#);
}

#[test]
fn array_clone_gets_a_singleton_class_of_its_own() {
    run(r#"
        res = []
        a = [1, 2]
        def a.foo = 1
        res << t.() { a.clone.foo }
        res << t.() { a.dup.foo }
        res << t.() { a.clone(freeze: true).foo }
        res << t.() { x = a.clone(freeze: true); [x.frozen?, x.singleton_methods.sort] }
        b = a.clone
        def b.bar = 2
        res << t.() { a.bar }.first
        res << b.bar << a.singleton_methods.sort << b.singleton_methods.sort << a.dup.singleton_methods.sort
        m = Module.new { def ext = :ext }
        c = [3].extend(m)
        res << t.() { c.clone.ext }
        res << t.() { c.clone(freeze: false).ext }
        res << t.() { c.dup.ext }
        res
    "#);
}

#[test]
fn array_copies_keep_the_instance_variables() {
    run(r#"
        res = []
        a = [1]
        a.instance_variable_set(:@x, 5)
        res << a.clone.instance_variable_get(:@x)
        res << a.dup.instance_variable_get(:@x)
        res << a.clone(freeze: true).instance_variable_get(:@x)
        f = [1]
        f.instance_variable_set(:@x, 6)
        f.freeze
        res << [f.clone.instance_variable_get(:@x), f.clone.frozen?]
        res << [f.dup.instance_variable_get(:@x), f.dup.frozen?]
        c = Class.new(Array)
        s = c.new([1])
        def s.foo = 1
        s.instance_variable_set(:@x, 7)
        s.instance_variable_set(:@y, 8)
        d = s.dup
        e = s.clone
        res << [d.class == c, d.instance_variables, d.instance_variable_get(:@y), d.singleton_methods.sort]
        res << [e.class == c, e.instance_variables, e.instance_variable_get(:@y), e.foo]
        d.instance_variable_set(:@z, 9)
        res << s.instance_variables << d.instance_variables
        res
    "#);
}

/// The copies made by compiled code: the inlined `clone` is not for a
/// receiver with a singleton class, and the class the compiler takes a
/// `dup` to be of is the real one.
#[test]
fn array_copies_in_compiled_code() {
    run_test_once(
        r#"
        t = ->(&b) { begin; b.call; rescue Exception => e; e.class.to_s; end }
        def dup_ext(c) = c.dup.ext
        def clone_ext(c) = c.clone.ext
        def dup_class(c) = c.dup.class
        def clone_methods(c) = c.clone.singleton_methods.sort
        def clone_frozen(c, f) = c.clone(freeze: f).frozen?
        def clone_ivar(c) = c.clone.instance_variable_get(:@x)
        def dup_ivar(c) = c.dup.instance_variable_get(:@x)
        m = Module.new { def ext = :ext }
        c = [3].extend(m)
        s = [1]
        def s.foo = 1
        iv = [1]
        iv.instance_variable_set(:@x, 7)
        res = []
        300.times do
          res << t.() { dup_ext(c) } << t.() { clone_ext(c) }
          res << dup_class(s) << dup_class(c) << clone_methods(s) << clone_methods(c) << clone_methods([1])
          b = s.clone
          def b.bar = 2
          res << s.singleton_methods.sort
          res << clone_frozen([1], true) << clone_frozen([1].freeze, false) << clone_frozen([1].freeze, nil)
          res << clone_ivar(iv) << dup_ivar(iv) << clone_ivar([1])
        end
        res.uniq
    "#,
    );
}

#[test]
fn array_copies_run_the_copy_hooks() {
    run(r#"
        $log = []
        class CopyHookArray < Array
          def initialize_copy(o); $log << [:copy, o.class, frozen?]; super; end
          def initialize_dup(o); $log << :dup; super; end
          def initialize_clone(o, freeze: nil); $log << [:clone, freeze]; super; end
        end
        class CopyHookStack < Array
          attr_reader :log
          def initialize(*) = (super; @log = [])
          def initialize_copy(o) = (super; @log = o.log.dup)
        end
        res = []
        a = CopyHookArray.new([1, 2])
        res << a.dup << a.clone << a.clone(freeze: true).frozen? << a.freeze.clone.frozen?
        res << $log
        s = CopyHookStack.new([1])
        s.log << :x
        d = s.dup
        c = s.clone
        d.log << :y
        c.log << :z
        res << [s.log, d.log, c.log, d, c]
        # only one of the three hooks
        class CopyHookDup < Array
          def initialize_dup(o); $log << :only_dup; super; end
        end
        class CopyHookClone < Array
          def initialize_clone(o, freeze: nil); $log << :only_clone; super; end
        end
        $log = []
        [CopyHookDup.new([1]), CopyHookClone.new([2])].each { |x| res << x.dup << x.clone }
        res << $log
        # a hook of an extending module, of the singleton class
        m = Module.new { def initialize_copy(o); $log << :module; super; end }
        e = [1].extend(m)
        $log = []
        res << e.clone << e.dup << $log
        o = [1]
        def o.initialize_copy(x); $log << :singleton; super; end
        $log = []
        res << o.clone << o.dup << $log
        res
    "#);
}

// The JIT inlines `Array#dup` / `#clone` as a plain copy only while the
// receiver's class has the default hooks; a hook defined later must reach
// the call sites compiled before it.
#[test]
fn array_copy_hooks_defined_after_compilation() {
    run_test_once(
        r#"
        $log = []
        class LateCopyHook < Array; end
        def late_dup(a) = a.dup
        def late_clone(a) = a.clone
        x = LateCopyHook.new([1])
        res = []
        300.times { late_dup(x); late_clone(x) }
        class LateCopyHook
          def initialize_copy(o); $log << :copy; super; end
        end
        res << late_dup(x) << late_clone(x)
        3.times { late_dup(x) }
        res << $log.size

        $n = 0
        class LateCopyHook2 < Array; end
        y = LateCopyHook2.new([1, 2])
        z = w = nil
        i = 0
        while i < 2000
          z = y.dup
          w = y.clone
          if i == 1500
            class LateCopyHook2
              def initialize_dup(o); $n += 1; super; end
              def initialize_clone(o, freeze: nil); $n += 100; super; end
            end
          end
          i += 1
        end
        res << $n << z << w

        # an unrelated `def` moves the class version: the copies stand
        class Unrelated; end
        def plain_dup(a) = a.dup
        def plain_clone(a) = a.clone
        300.times { plain_dup([1]); plain_clone([1]) }
        class Unrelated; def foo = 1; end
        res << plain_dup([1, 2]) << plain_clone([3].freeze).frozen?
        res
    "#,
    );
}

#[test]
fn hash_clone_is_kernel_clone() {
    run(r#"
        res = []
        res << t.() { {a: 1}.clone(freeze: true).frozen? }
        res << t.() { {a: 1}.clone(freeze: false).frozen? }
        res << t.() { {a: 1}.clone(freeze: nil).frozen? }
        res << t.() { {a: 1}.freeze.clone.frozen? }
        res << t.() { {a: 1}.freeze.clone(freeze: false).frozen? }
        res << t.() { {a: 1}.freeze.dup.frozen? }
        res << t.() { {a: 1}.clone(freeze: 1) }
        res << t.() { {a: 1}.clone(foo: 1) }
        res << t.() { {a: 1}.clone(1) }
        res << t.() { {a: 1}.dup(1) }
        res << t.() { {a: 1}.dup(freeze: true) }
        h = {a: 1}
        def h.foo = 1
        res << t.() { h.clone.foo }
        res << t.() { h.clone(freeze: true).foo }
        res << t.() { h.dup.foo }.first
        g = h.clone
        def g.bar = 2
        res << t.() { h.bar }.first
        res << g.bar << h.singleton_methods.sort << g.singleton_methods.sort
        m = Module.new { def ext = :ext }
        e = {b: 2}.extend(m)
        res << t.() { e.clone.ext }
        res << t.() { e.dup.ext }.first
        i = {a: 1}
        i.instance_variable_set(:@x, 5)
        res << i.clone.instance_variable_get(:@x) << i.dup.instance_variable_get(:@x)
        res
    "#);
}

/// What the copy of a Hash carries over besides the pairs, and what it
/// does not.
#[test]
fn hash_copies_keep_the_hash_state() {
    run(r#"
        res = []
        c = Class.new(Hash)
        s = c.new
        s[:a] = 1
        res << [s.clone.class == c, s.dup.class == c, s.clone(freeze: true).class == c, s.dup]
        d = Hash.new(5)
        d[:a] = 1
        res << d.clone[:zz] << d.dup[:zz]
        pr = Hash.new { |_, k| k.to_s }
        res << pr.clone[:zz] << pr.dup.default_proc.equal?(pr.default_proc)
        ci = {}.compare_by_identity
        ci["a"] = 1
        res << ci.clone.compare_by_identity? << ci.dup.compare_by_identity?
        big = (1..20).to_h { |i| [i, i.to_s] }
        res << (big.clone == big) << (big.dup == big)
        big.delete(3)
        x = big.dup
        x[100] = 1
        res << x.size << big.size << x.keys.last
        res << big.freeze.clone.frozen? << big.dup.frozen?
        it = {a: 1, b: 2}
        it.each { |_, _| y = it.dup; y[:new] = 1; res << y.size }
        def rk(*a) = a.last
        ruby2_keywords :rk
        fl = rk(k: 1)
        res << Hash.ruby2_keywords_hash?(fl.dup) << Hash.ruby2_keywords_hash?(fl.clone)
        res
    "#);
}

/// A Hash subclass's copy hooks run, as any class's do.
#[test]
fn hash_copies_run_the_copy_hooks() {
    run(r#"
        $log = []
        class HashCopyHook < Hash
          def initialize_copy(o); $log << [:copy, o.class.to_s, frozen?]; super; end
        end
        class HashCloneHook < Hash
          def initialize_clone(o, freeze: nil); $log << [:clone, freeze]; super; end
          def initialize_dup(o); $log << [:dup]; super; end
        end
        res = []
        a = HashCopyHook.new
        a[:k] = 1
        res << a.dup << a.clone << a.clone(freeze: true) << a.freeze.clone.frozen?
        b = HashCloneHook.new
        b[:k] = 1
        res << b.dup << b.clone << b.clone(freeze: true).frozen? << b.clone(freeze: false)
        res << $log
        res
    "#);
}

/// The copy handed to a subclass's hooks starts empty (#2778): CRuby
/// allocates it and `initialize_copy` — `replace` in String, Array, Hash
/// and Set — fills it. The instance variables are there from the start.
#[test]
fn copies_are_filled_by_initialize_copy() {
    run(r#"
        class FillString < String
          def initialize_copy(o); $s = [to_s.dup, encoding.to_s, frozen?, @x]; super; $s << to_s << encoding.to_s; end
        end
        class FillArray < Array
          def initialize_copy(o); $s = [to_a, frozen?, @x]; super; $s << to_a; end
        end
        class FillHash < Hash
          def initialize_copy(o)
            $s = [to_h, default, default_proc.class, compare_by_identity?, frozen?, @x]
            super
            $s << to_h << default << compare_by_identity?
          end
        end
        class FillSet < Set
          def initialize_copy(o); $s = [to_a, compare_by_identity?, @x]; super; $s << to_a << compare_by_identity?; end
        end
        s = FillString.new("abc".encode("EUC-JP"))
        a = FillArray.new([1, 2])
        h = FillHash.new(5); h[1] = 2; h.compare_by_identity
        e = FillSet[1, 2]; e.compare_by_identity
        res = []
        [s, a, h, e].each do |o|
          o.instance_variable_set(:@x, 1)
          # (a Set's `inspect` is not something the harness reads back)
          show = ->(c) { c.is_a?(Set) ? c.to_a : c }
          res << t.() { c = o.dup; [$s, show.(c), c.class.to_s, c.frozen?, c.instance_variables] }
          res << t.() { c = o.clone; [$s, show.(c), c.frozen?] }
          res << t.() { c = o.clone(freeze: true); [$s, show.(c), c.frozen?] }
          o.freeze
          res << t.() { c = o.dup; [$s, show.(c), c.frozen?] }
          res << t.() { c = o.clone; [$s, show.(c), c.frozen?] }
          res << t.() { c = o.clone(freeze: false); [$s, show.(c), c.frozen?] }
        end
        res
    "#);
}

/// A hook that does not reach the builtin `initialize_copy` leaves the
/// copy empty.
#[test]
fn copy_hooks_without_super_leave_the_copy_empty() {
    run(r#"
        class BareString < String; def initialize_copy(o); end; end
        class BareArray < Array; def initialize_copy(o); end; end
        class BareHash < Hash; def initialize_copy(o); end; end
        class BareSet < Set; def initialize_copy(o); end; end
        class BareDup < Array
          def initialize_dup(o); end
          def initialize_clone(o, freeze: nil); end
        end
        res = []
        s = BareString.new("abc".encode("EUC-JP"))
        res << [s.dup, s.dup.encoding.to_s, s.clone, s.dup.frozen?, s.clone(freeze: true).frozen?]
        s.freeze
        res << [s.dup, s.clone, s.clone.frozen?, s.dup.frozen?, s]
        a = BareArray.new([1])
        res << [a.dup, a.clone, a.clone.class, a.freeze.clone.frozen?, a]
        h = BareHash.new(5); h[1] = 2
        res << [h.dup, h.dup.default, h.clone, h.freeze.clone.frozen?, h]
        e = BareSet[1]
        res << [e.dup.to_a, e.clone.to_a, e.to_a]
        res << [BareDup.new([1]).dup, BareDup.new([1]).clone]
        # a hook of the singleton class, of an extending module
        x = [1, 2]
        def x.initialize_copy(o); end
        res << [x.clone, x.dup]
        m = Module.new { def initialize_copy(o); end }
        y = {a: 1}.extend(m)
        res << [y.clone, y.dup]
        res
    "#);
}

/// `String#initialize_copy` and `Hash#initialize_copy` are methods of
/// their classes, private, and `replace` when called directly.
#[test]
fn string_and_hash_have_an_initialize_copy() {
    run(r#"
        res = []
        res << [String, Hash, Array].map { |c| c.instance_method(:initialize_copy).owner.to_s }
        res << [String, Hash, Array].map { |c| c.private_instance_methods(false).include?(:initialize_copy) }
        res << t.() { x = "ab"; x.send(:initialize_copy, "cd".encode("EUC-JP")); [x, x.encoding.to_s] }
        res << t.() { x = {a: 1}; x.send(:initialize_copy, Hash.new(3).merge(b: 2)); [x, x.default] }
        res << t.() { x = "ab"; x.send(:initialize_copy, x).equal?(x) }
        res << t.() { "ab".freeze.send(:initialize_copy, "cd") }
        res << t.() { {}.freeze.send(:initialize_copy, {b: 2}) }
        res << t.() { "ab".send(:initialize_copy, 1) }
        res << t.() { {}.send(:initialize_copy, 1) }
        res << t.() { "ab".initialize_copy("cd") }.first
        # plain copies are what they were
        res << ["ab".dup, "ab".freeze.clone.frozen?, {a: 1}.dup, {a: 1}.clone(freeze: true).frozen?]
        res << [Set[1, 2].dup.to_a, Set[1].freeze.clone.frozen?, Set[1].compare_by_identity.dup.compare_by_identity?]
        res
    "#);
}

/// `Array#initialize_copy` reopened: its `super` is `Kernel`'s, which
/// copies nothing, in compiled code too. `dup` of a String of class
/// String with no instance variables is the exception: it never runs a
/// hook (CRuby's `rb_str_dup_m`).
#[test]
fn builtin_initialize_copy_redefined() {
    run_test_once(
        r#"
        def plain_dup(a) = a.dup
        def plain_clone(a) = a.clone
        res = []
        300.times { plain_dup([1]); plain_clone([1]); plain_dup("s"); plain_dup({a: 1}) }
        class Array
          def initialize_copy(o); $log = :array; super; end
        end
        class String
          def initialize_copy(o); $log = :string; super; end
        end
        class Hash
          def initialize_copy(o); $log = :hash; super; end
        end
        res << plain_dup([1, 2]) << $log << plain_clone([1, 2]) << [3].dup
        res << plain_dup("ab") << $log << "cd".clone << $log
        iv = "ef"
        iv.instance_variable_set(:@x, 1)
        res << iv.dup << Class.new(String).new("gh").dup
        res << plain_dup({a: 1}) << $log << {b: 2}.clone
        res
    "#,
    );
}

/// A method or block with keyword parameters, called with none: in the
/// interpreter this is bound without the keyword machinery (`clone` is
/// such a call). The parameters get their defaults, `**rest` is empty,
/// a trailing Hash stays positional and a required keyword is missed.
#[test]
fn keyword_parameters_given_no_keyword() {
    run_test_once(
        r#"
        t = ->(&b) { begin; b.call; rescue Exception => e; [e.class.to_s, e.message]; end }
        def kw_opt(a, b = 2, *r, k: 3, **kr) = [a, b, r, k, kr]
        def kw_req(a, k:) = [a, k]
        def kw_only(k: 1) = k
        def kw_rest(**kr) = kr
        def kw_block = yield(1, 2)
        def kw_block1 = yield([1, 2])
        res = []
        res << kw_opt(1) << kw_opt(1, 5) << kw_opt(1, 5, 6, 7) << kw_opt({x: 1}) << kw_opt(1, {x: 1})
        res << t.() { kw_opt }
        res << t.() { kw_req(1) }
        res << t.() { kw_req(1, 2) }
        res << t.() { kw_req({k: 1}) }
        res << kw_only << t.() { kw_only(1) } << kw_rest << t.() { kw_rest(1) }
        res << kw_block { |a, b, k: 3| [a, b, k] }
        res << kw_block { |a, k: 3, **kr| [a, k, kr] }
        res << kw_block1 { |a, b, k: 3| [a, b, k] }
        res << kw_block1 { |a, k: 3| [a, k] }
        res << [1].clone << {a: 1}.clone << "s".clone << Object.new.clone.class
        res
    "#,
    );
}
