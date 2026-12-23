extern crate monoruby;
#[cfg(target_os = "linux")]
use monoruby::tests::*;

// A function the platform lacks (CRuby's `rb_f_notimplement`) is a method
// that exists and raises NotImplementedError when called, but that
// `respond_to?` and `method_defined?` answer false for, and that reports
// no parameters (#2929). On Linux these are `Process::Sys.setruid`,
// `setrgid` and `issetugid`; elsewhere the set differs, so the tests
// compare with CRuby on Linux only.

#[cfg(target_os = "linux")]
#[test]
fn respond_to_is_false() {
    run_test(
        r#"
        s = Process::Sys
        [:setruid, :setrgid, :issetugid, :getuid, :setuid, :nothing].map do |m|
          [s.respond_to?(m), s.respond_to?(m, true), s.respond_to?(m.to_s)]
        end
        "#,
    );
}

#[cfg(target_os = "linux")]
#[test]
fn respond_to_is_false_in_compiled_code() {
    run_test(
        r#"
        def ni_probe(s)
          n = 0
          300.times do
            n += 1 if s.respond_to?(:setruid)
            n += 10 if s.respond_to?(:issetugid, true)
            n += 100 if s.respond_to?(:getuid)
          end
          n
        end
        ni_probe(Process::Sys)
        "#,
    );
}

#[cfg(target_os = "linux")]
#[test]
fn respond_to_missing_is_not_asked() {
    run_test_once(
        r#"
        s = Process::Sys
        seen = []
        s.define_singleton_method(:respond_to_missing?) { |m, priv = false| seen << m; true }
        r = [s.respond_to?(:setruid), s.respond_to?(:nothing_at_all), seen]
        s.singleton_class.send(:remove_method, :respond_to_missing?)
        r
        "#,
    );
}

#[cfg(target_os = "linux")]
#[test]
fn listed_but_not_defined() {
    run_test(
        r#"
        s = Process::Sys
        c = s.singleton_class
        [:setruid, :setrgid, :issetugid, :getuid].map do |m|
          [s.singleton_methods.include?(m), s.methods.include?(m), s.public_methods.include?(m),
           s.private_instance_methods(false).include?(m),
           c.method_defined?(m), c.public_method_defined?(m), c.method_defined?(m, false),
           s.private_method_defined?(m), s.method_defined?(m),
           defined?(s.setruid), defined?(s.getuid)]
        end
        "#,
    );
}

#[cfg(target_os = "linux")]
#[test]
fn arity_and_parameters() {
    run_test(
        r#"
        s = Process::Sys
        [:setruid, :setrgid, :issetugid, :setuid, :getuid].map do |m|
          [s.method(m).arity, s.method(m).parameters, s.method(m).to_proc.arity,
           s.instance_method(m).arity, s.singleton_class.instance_method(m).parameters,
           s.method(m).owner.inspect, s.method(m).source_location]
        end
        "#,
    );
}

#[cfg(target_os = "linux")]
#[test]
fn the_call_raises() {
    run_test(
        r#"
        s = Process::Sys
        e = ->(&b) { begin; b.call; rescue NotImplementedError => x; [x.class, x.message]; end }
        o = Object.new
        o.extend(s)
        [e.() { s.setruid(0) }, e.() { s.setrgid }, e.() { s.issetugid(1, 2) },
         e.() { s.public_send(:setruid, 0) }, e.() { s.method(:setrgid).call(1, 2) },
         e.() { s.method(:issetugid).unbind.bind_call(s) }, e.() { o.send(:setruid) },
         o.respond_to?(:setruid, true)]
        "#,
    );
}

#[cfg(target_os = "linux")]
#[test]
fn an_alias_is_not_implemented_either() {
    run_test(
        r#"
        s = Process::Sys
        class << s
          alias ni_alias setruid
        end
        r = [s.respond_to?(:ni_alias), s.method(:ni_alias).arity, s.singleton_class.method_defined?(:ni_alias),
             s.singleton_methods.include?(:ni_alias)]
        class << s
          remove_method :ni_alias
        end
        r
        "#,
    );
}
