extern crate monoruby;
use monoruby::tests::*;

// #2620: the builtin classes few programs use — `Enumerator::Lazy`,
// `Ractor`, `Monitor` / `MonitorMixin`, `Pathname` — are autoloads of
// their `builtins/*.rb` file, so a start reads none of them. Everything
// below is what a program can do with a class it has not named yet.

fn spawn(code: &str) -> String {
    let out = std::process::Command::new(env!("CARGO_BIN_EXE_monoruby"))
        .arg("--disable=gems")
        .arg("-e")
        .arg(code)
        .output()
        .unwrap();
    assert!(
        out.status.success(),
        "{}",
        String::from_utf8_lossy(&out.stderr)
    );
    String::from_utf8_lossy(&out.stdout).into_owned()
}

#[test]
fn lazy_builtins_are_not_read_at_start() {
    let got = spawn(
        r##"n = -> { $LOADED_FEATURES.count { |f| f =~ %r{/builtins/(lazy|ractor|monitor|pathname_builtins)\.rb\z} } }
        a = n.()
        defs = [defined?(Pathname), defined?(Monitor), defined?(MonitorMixin), defined?(Ractor),
                defined?(Enumerator::Lazy), Object.const_defined?(:Pathname),
                Enumerator.const_defined?(:Lazy), Object.constants.include?(:Ractor)]
        b = n.()
        [Pathname, Monitor, MonitorMixin, Ractor, Enumerator::Lazy]
        print [a, defs.uniq, b, n.(), Object.__core_autoload?(:Pathname), Enumerator.__core_autoload?(:Lazy)].inspect"##,
    );
    assert_eq!(got, r#"[0, ["constant", true], 0, 4, false, false]"#);
}

#[test]
fn lazy_enumerator_by_first_use() {
    run_test("(1..Float::INFINITY).lazy.map { |x| x * 2 }.select { |x| x % 3 == 0 }.first(3)");
    run_test("[1, 2, 3].each.lazy.map { |x| x + 1 }.to_a");
    run_test_once("[4, 5].lazy.class.name");
    run_test_once(
        r#"
        class Enumerator
          class Lazy
            def my_double = map { |x| x * 2 }
          end
        end
        [[1, 2].lazy.my_double.to_a, Enumerator::Lazy.method_defined?(:filter_map),
         Enumerator::Lazy.superclass]
        "#,
    );
}

#[test]
fn pathname_by_first_use() {
    // `Kernel#Pathname` is the first thing to name the class.
    run_test_once(r#"Pathname("a/b").basename.to_s"#);
    run_test_once(r#"Kernel.Pathname("a/b.rb").extname"#);
    run_test_once(r#"require "pathname"; Pathname.new("/usr/lib").parent.to_s"#);
    run_test_once(
        r#"
        class Pathname
          def my_depth = each_filename.count
        end
        [Pathname.new("a/b/c").my_depth, Pathname.new("a") + "b" == Pathname("a/b"),
         Pathname.instance_method(:join).owner]
        "#,
    );
    // Reopening with a superclass that is not the class's own is still
    // the error it is for a class already loaded.
    run_test_error("class Pathname < String; end");
}

// CRuby defines these in monitor.so, which rubygems requires at boot
// (the harness runs CRuby without it), so there is nothing to compare
// with: the answers are spelled out.
#[test]
fn monitor_by_first_use() {
    assert_eq!(
        spawn(
            r#"m = Monitor.new
            print [m.synchronize { m.synchronize { m.mon_locked? } }, m.mon_locked?].inspect"#
        ),
        "[true, false]"
    );
    assert_eq!(
        spawn(
            r#"class C
              include MonitorMixin
              def initialize = super()
              def f = synchronize { 42 }
            end
            print [C.new.f, C.ancestors.include?(MonitorMixin),
                   MonitorMixin.instance_methods.include?(:mon_enter)].inspect"#
        ),
        "[42, true, true]"
    );
    assert_eq!(
        spawn(
            r#"module MonitorMixin
              def my_sync = mon_synchronize { yield }
            end
            o = Object.new.extend(MonitorMixin)
            print [o.my_sync { 7 }, MonitorMixin::ConditionVariable.name].inspect"#
        ),
        r#"[7, "MonitorMixin::ConditionVariable"]"#
    );
    assert_eq!(
        spawn(r#"print Marshal.load("\x04\bm\x11MonitorMixin".b).name"#),
        "MonitorMixin"
    );
    run_test_once(r#"require "monitor"; Monitor.instance_methods(false).include?(:try_enter)"#);
}

#[test]
fn ractor_by_first_use() {
    run_test_once(
        r#"
        class Ractor
          def my_tag = :tagged
        end
        [Ractor.respond_to?(:new), Ractor.current.my_tag, Ractor.main?]
        "#,
    );
    run_test_once("Ractor.make_shareable([1, [2]]).frozen?");
}

// `rb_path_to_class` loads an autoload: a dump naming a class nothing
// has named yet in this process loads it.
#[test]
fn marshal_load_runs_autoloads() {
    run_test_once(r#"Marshal.load("\x04\bo:\rPathname\x06:\n@pathI\"\x06a\x06:\x06ET".b).to_s"#);
    run_test_once(r#"Marshal.load("\x04\bc\x0dPathname".b).name"#);
    let dir = std::env::temp_dir().join(format!("monoruby_marshal_al_{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let file = dir.join("marshal_al.rb");
    std::fs::write(
        &file,
        "module MarshalAl; class Inner; attr_reader :a; end; end\n",
    )
    .unwrap();
    let got = spawn(&format!(
        r##"autoload :MarshalAl, {:?}
        o = Marshal.load("\x04\bo:\x15MarshalAl::Inner\x06:\x07@ai\x06".b)
        e = (Marshal.load("\x04\bo:\x14MarshalAl::Nope\x00".b) rescue $!)
        print [o.class, o.a, e.class, e.message].inspect"##,
        file.to_str().unwrap()
    ));
    std::fs::remove_dir_all(&dir).unwrap();
    assert_eq!(
        got,
        r#"[MarshalAl::Inner, 1, ArgumentError, "undefined class/module MarshalAl::Nope"]"#
    );
}

// A builtin file loaded from a scope with a refinement active is still
// the core: its own call sites (`lz.__send__(...)` in lazy.rb) see no
// refinement, compiled or not. The class body is entered with the
// nearest user frame's set, and the JIT used to read it back.
#[test]
fn lazy_builtin_loaded_under_using_sees_no_refinement() {
    run_test_once(
        r#"
        module Poison2620
          refine Kernel do
            def __send__(*a, **k, &b) = :poison
          end
        end
        module G2620
          using Poison2620
          $r2620 = (1..300).map { [2, 1].lazy.drop_while { |e| nil }.to_a }.uniq
        end
        $r2620
        "#,
    );
}

// #3257: a program that registers its own autoload for one of these
// constants (Bundler up to 2.7 does, for `Pathname`) finds it defined, as
// on CRuby: nothing is registered, and `autoload?` says so.
#[test]
fn a_programs_autoload_leaves_the_core_alone() {
    let code = r##"
class << Object
  def const_added(name) = (puts "added #{name}"; super)
end
names = %i[Pathname Ractor TracePoint Monitor MonitorMixin RbConfig CROSS_COMPILING
           Gem ErrorHighlight DidYouMean SyntaxSuggest]
p names.map { |c| autoload?(c) }, Enumerator.autoload?(:Lazy)
names.each { |c| autoload c, "no_such_feature_3257" }
autoload :Pathname, "pathname"
autoload :Zork3257, "no_such_feature_3257"
Enumerator.autoload :Lazy, "no_such_feature_3257"
p names.map { |c| autoload?(c) }, Enumerator.autoload?(:Lazy), autoload?(:Zork3257)
Object.singleton_class.remove_method :const_added
p Pathname.new("a") + "b", Ractor.current.class, TracePoint.name, Monitor.new.synchronize { 1 }
p MonitorMixin.class, RbConfig::CONFIG["ruby_version"], CROSS_COMPILING, Gem::VERSION.class
p DidYouMean.class, SyntaxSuggest.class, ErrorHighlight.class, [1].lazy.map { _1 + 1 }.to_a
# The name is free in another module, though.
class Scope3257; autoload :Pathname, "scoped_3257"; end
p Scope3257.autoload?(:Pathname), String.autoload?(:Pathname)
# A constant that is there is no business of a frozen module either, and
# stays located where it was assigned.
m = Module.new
m.const_set(:X, 1); line = __LINE__
m.autoload :X, "no_such_feature_3257"
p m.const_source_location(:X)[1] == line, m.freeze.autoload(:X, "no_such_feature_3257")
p((m.autoload(:Y, "no_such_feature_3257") rescue $!.class), (m.autoload(:X, "") rescue $!.class))
"##;
    compare(code);
}

// `remove_const` answers what it removes, loaded or not, and the name is
// then free for a program's own.
#[test]
fn a_core_constant_removed_before_its_first_use() {
    compare(
        r##"
p %i[Pathname Ractor TracePoint Monitor].map { |c| Object.send(:remove_const, c).name }
p defined?(Pathname), Enumerator.send(:remove_const, :Lazy).name
autoload :Pathname, "no_such_feature_3257"
p autoload?(:Pathname)
begin; Pathname; rescue LoadError; p $!.message; end
"##,
    );
}

/// Run *code* as a program of its own, on monoruby and on CRuby.
fn compare(code: &str) {
    let run = |ruby: &std::ffi::OsStr| {
        let out = std::process::Command::new(ruby)
            .env_remove("RUBYOPT")
            .args(["-W0", "-e", code])
            .output()
            .unwrap();
        String::from_utf8_lossy(&out.stdout).into_owned() + &String::from_utf8_lossy(&out.stderr)
    };
    let expected = run(ruby_path().as_ref());
    assert!(!expected.is_empty());
    assert_eq!(run(env!("CARGO_BIN_EXE_monoruby").as_ref()), expected);
}
