//! "given block not used" warnings of Ruby-written builtins carry the
//! caller's location (#2415), and `inject` / `reduce` report CRuby's
//! block-dependent arity (#2416).
use monoruby::tests::*;

#[test]
fn unused_block_warnings_have_the_callers_location() {
    run_test_once(
        r##"
        $w = []
        def Warning.warn(msg, **)
          m = msg.match(/\A(.*?):(\d+): (.*)\z/m)
          $w << (m ? [m[2].to_i - $base, m[3]] : [nil, msg])
        end
        e = (1..2).each_entry
        $base = __LINE__
        [1].none?(1) {}
        [1].one?(1) {}
        {a: 1}.any?(1) {}
        {a: 1}.all?(1) {}
        e.any?(1) {}
        e.none?(1) {}
        e.one?(1) {}
        e.all?(1) {}
        e.count(1) {}
        [1].each_entry.find_index(1) {}
        [1].rindex(1) {}
        [1].any?(1) {}
        [1].all?(1) {}
        [1].count(1) {}
        [1].inject(1, :+) {}
        (1..2).inject(1, :+) {}
        {a: 1}.inject(1, :itself.to_proc) rescue nil
        $VERBOSE = true
        [1].inject(1, :+) {}
        (1..2).inject(1, :+) {}
        $VERBOSE = false
        $w
        "##,
    );
}

#[test]
fn inject_arity_depends_on_the_block() {
    run_test_once(
        r##"
        r = []
        s = Struct.new(:a).new(1)
        [[1], {a: 1}, (1..2), (1..2).each_entry, s].each do |o|
          r << (begin; o.inject; rescue ArgumentError => e; e.message; end)
          r << (begin; o.reduce; rescue ArgumentError => e; e.message; end)
          r << (begin; o.inject(1, :+, 3) {}; rescue ArgumentError => e; e.message; end)
          r << (begin; o.inject {}; rescue ArgumentError => e; e.class; end)
        end
        [(1..2), {a: 1}, s].each do |o|
          r << (begin; o.inject(1, :+, 3); rescue ArgumentError => e; e.message; end)
        end
        r
        "##,
    );
}

#[test]
fn rb_warn_propagates_an_exception_from_warning_warn() {
    run_test_once(
        r##"
        def Warning.warn(msg, **) = raise(RuntimeError, "from #{msg.sub(/\A.*?: /, "").chomp}")
        r = []
        r << (begin; Array.new(2, 1) {}; rescue => e; e.message; end)
        r << (begin; [1].none?(1) {}; rescue => e; e.message; end)
        r << (begin; [1].any?(1) {}; rescue => e; e.message; end)
        r << (begin; {a: 1}.any?(1) {}; rescue => e; e.message; end)
        r
        "##,
    );
}

/// Before `builtins/kernel.rb` has defined `Kernel#__rb_warn`, a runtime
/// warning goes straight to `$stderr` (monoruby only: CRuby has no such
/// window to test).
#[test]
fn rb_warn_before_the_ruby_helper_exists_writes_to_stderr() {
    let v = run_test_no_result_check(
        r##"
        module Kernel
          alias_method :__rb_warn_saved, :__rb_warn
          remove_method :__rb_warn
        end
        def Warning.warn(*) = raise("Warning.warn must not be called")
        out = Object.new
        def out.write(s) = ($got = s)
        $stderr = out
        [1].none?(1) {}
        $stderr = STDERR
        $got.match?(/\A.*:\d+: warning: given block not used\n\z/)
        "##,
    );
    assert!(v.as_bool());
}
